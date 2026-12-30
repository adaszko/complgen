use hashbrown::{HashMap, HashSet};
use indexmap::{IndexMap, IndexSet};
use std::cell::RefCell;
use std::collections::BTreeMap;
use std::{cmp::Ordering, collections::BTreeSet, hash::Hash, io::Write, rc::Rc};

use roaring::{MultiOps, RoaringBitmap};

use crate::intern::{Interner, StrId};
use crate::regex::{Position, Regex, RegexId, RegexInput, RegexInternPool};
use crate::{CommandId, Error, LiteralId, Result, StateId};

// Missing transitions implicitly lead to a special, designated "dead" state.
pub const DEAD_STATE_ID: StateId = 0;
pub const FIRST_STATE_ID: StateId = 1;

#[derive(Clone)]
pub struct DFA {
    pub starting_state: StateId,

    // IndexMap is used to keep complgen deterministic
    // https://github.com/adaszko/complgen/issues/60
    pub transitions: IndexMap<StateId, IndexMap<InpId, StateId>>,
    pub accepting_states: RoaringBitmap,

    pub inputs: InpInternPool,
    pub subdfas: DFAInternPool,

    pub interner: Rc<RefCell<Interner>>,
}

impl std::fmt::Debug for DFA {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("DFA")
            .field("starting_state", &self.starting_state)
            .field("transitions", &self.transitions)
            .field("accepting_states", &self.accepting_states)
            .field("inputs", &self.inputs)
            .field("subdfas", &self.subdfas)
            .finish_non_exhaustive()
    }
}

impl DFA {
    pub(crate) fn get_input(&self, id: InpId) -> &Inp {
        self.inputs.lookup(id)
    }
}

// Ignore `subdfas` and `interner`
impl PartialEq for DFA {
    fn eq(&self, other: &Self) -> bool {
        let Self {
            starting_state: self_starting_state,
            transitions: self_transitions,
            accepting_states: self_accepting_states,
            inputs: self_inputs,
            subdfas: _,
            interner: _,
        } = self;
        let Self {
            starting_state: other_starting_state,
            transitions: other_transitions,
            accepting_states: other_accepting_states,
            inputs: other_inputs,
            subdfas: _,
            interner: _,
        } = other;
        self_starting_state == other_starting_state
            && self_transitions == other_transitions
            && self_accepting_states == other_accepting_states
            && self_inputs == other_inputs
    }
}

impl Eq for DFA {}

// Ignore `subdfas` and `interner`
impl std::hash::Hash for DFA {
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        self.starting_state.hash(state);
        for (from, tos) in &self.transitions {
            from.hash(state);
            for to in tos {
                to.hash(state);
            }
        }
        for elem in &self.accepting_states {
            elem.hash(state);
        }
        self.inputs.hash(state);
    }
}

#[derive(Debug, Copy, Clone, PartialEq, Eq, Hash)]
pub struct InpId(u32);

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum Inp {
    Literal {
        literal: StrId,
        description: Option<StrId>,
        fallback_level: usize,
    },
    Subword {
        subdfa: DFAId,
        fallback_level: usize,
    },
    Command {
        cmd: StrId,
        fallback_level: usize,
    },
    Compadd {
        cmd: StrId,
        fallback_level: usize,
    },
    Star,
}

impl Inp {
    pub(crate) fn from_input(
        input: &RegexInput,
        subword_regexes: &RegexInternPool,
        subdfas: &mut DFAInternPool,
        subwords_cache: &mut HashMap<RegexId, DFAId>,
    ) -> Result<Self> {
        let result = match input.clone() {
            RegexInput::Literal {
                literal,
                description,
                fallback_level,
                span: _,
            } => Self::Literal {
                literal,
                description,
                fallback_level,
            },
            RegexInput::Subword {
                subword_regex_id,
                fallback_level,
                span: _,
            } => {
                let subdfaid = if let Some(subdfaid) = subwords_cache.get(&subword_regex_id) {
                    *subdfaid
                } else {
                    let regex = subword_regexes.lookup(subword_regex_id);
                    let subdfa = DFA::from_regex(regex.clone(), subword_regexes)?;
                    let subdfa = subdfa.minimize();
                    subdfa.check_ambiguity_best_effort()?;
                    let subdfaid = subdfas.intern(subdfa);
                    subwords_cache.insert(subword_regex_id, subdfaid);
                    subdfaid
                };

                Self::Subword {
                    subdfa: subdfaid,
                    fallback_level,
                }
            }
            RegexInput::Nonterminal { .. } => Self::Star,
            RegexInput::Command {
                cmd,
                fallback_level,
                zsh_compadd,
                span: _,
            } => {
                if zsh_compadd {
                    Self::Compadd {
                        cmd,
                        fallback_level,
                    }
                } else {
                    Self::Command {
                        cmd,
                        fallback_level,
                    }
                }
            }
        };
        Ok(result)
    }

    pub fn is_star(&self) -> bool {
        match self {
            Self::Star => true,
            Self::Literal { .. }
            | Self::Subword { .. }
            | Self::Command { .. }
            | Self::Compadd { .. } => false,
        }
    }

    pub(crate) fn get_fallback_level(&self) -> Option<usize> {
        match self {
            Self::Literal {
                fallback_level: level,
                ..
            } => Some(*level),
            Self::Subword {
                fallback_level: level,
                ..
            } => Some(*level),
            Self::Star => None,
            Self::Command {
                fallback_level: level,
                ..
            } => Some(*level),
            Self::Compadd {
                fallback_level: level,
                ..
            } => Some(*level),
        }
    }
}

#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct InpInternPool {
    store: IndexSet<Inp>,
}

impl std::hash::Hash for InpInternPool {
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        for elem in &self.store {
            elem.hash(state);
        }
    }
}

impl InpInternPool {
    #[allow(dead_code)]
    fn intern(&mut self, value: Inp) -> InpId {
        let (id, _) = self.store.insert_full(value);
        InpId(id as _)
    }

    fn lookup(&self, id: InpId) -> &Inp {
        self.store.get_index(id.0 as _).unwrap()
    }

    #[allow(dead_code)]
    fn find(&self, inp: &Inp) -> Option<InpId> {
        self.store.get_index_of(inp).map(|i| InpId(i as _))
    }

    fn ids(&self) -> impl Iterator<Item = InpId> {
        (0..self.store.len()).map(|i| InpId(i as _))
    }

    fn elems(&self) -> impl Iterator<Item = &Inp> {
        self.store.iter()
    }

    fn pairs(&self) -> impl Iterator<Item = (InpId, &Inp)> {
        self.store
            .iter()
            .enumerate()
            .map(|(i, inp)| (InpId(i as _), inp))
    }
}

impl FromIterator<Inp> for InpInternPool {
    fn from_iter<T: IntoIterator<Item = Inp>>(iter: T) -> Self {
        Self {
            store: IndexSet::from_iter(iter),
        }
    }
}

#[derive(Debug, Copy, Clone, PartialEq, Eq, Hash)]
pub struct DFAId(usize);

#[derive(Debug, Clone, Default)]
pub struct DFAInternPool {
    store: IndexSet<DFA>,
}

impl DFAInternPool {
    fn intern(&mut self, value: DFA) -> DFAId {
        let (id, _) = self.store.insert_full(value);
        DFAId(id)
    }

    pub(crate) fn lookup(&self, id: DFAId) -> &DFA {
        self.store.get_index(id.0).unwrap()
    }
}

// Reference:
//  * The Dragon Book: 3.9.5 Converting a Regular Expression Directly to a DFA
fn dfa_from_regex(
    regex: Regex,
    subword_regexes: &RegexInternPool,
    mut subdfas: DFAInternPool,
) -> Result<DFA> {
    let mut unallocated_state_id = FIRST_STATE_ID;
    let combined_starting_state: BTreeSet<Position> = BTreeSet::from_iter(regex.firstpos());
    let combined_starting_state_id = unallocated_state_id;
    unallocated_state_id += 1;

    let mut state_id_from_set_of_positions: IndexMap<BTreeSet<Position>, StateId> =
        IndexMap::from_iter([(combined_starting_state.clone(), combined_starting_state_id)]);

    let mut subwords_cache: HashMap<RegexId, DFAId> = Default::default();

    let followpos = regex.followpos();
    let inputs = {
        let mut inputs = InpInternPool::default();
        for input in &regex.input_from_position {
            let inp = Inp::from_input(input, subword_regexes, &mut subdfas, &mut subwords_cache)?;
            inputs.intern(inp);
        }
        inputs
    };

    let mut transitions: IndexMap<StateId, IndexMap<InpId, StateId>> = Default::default();
    let mut unmarked_states: HashSet<BTreeSet<Position>> = Default::default();
    unmarked_states.insert(combined_starting_state.clone());
    while let Some(state) = unmarked_states.iter().next() {
        let combined_state = state.clone();
        unmarked_states.remove(&combined_state);
        let from_combined_state_id = *state_id_from_set_of_positions.get(&combined_state).unwrap();
        let state_transitions = transitions.entry(from_combined_state_id).or_default();
        for (inp_id, inp) in inputs.pairs() {
            let mut set_of_positions = RoaringBitmap::new();
            for pos in &combined_state {
                if let Some(input) = regex.input_from_position.get(*pos as usize)
                    && Inp::from_input(input, subword_regexes, &mut subdfas, &mut subwords_cache)?
                        == *inp
                    && let Some(positions) = followpos.get(pos)
                {
                    set_of_positions |= positions;
                }
            }
            if !set_of_positions.is_empty() {
                let set_of_positions = BTreeSet::from_iter(set_of_positions);
                if !state_id_from_set_of_positions.contains_key(&set_of_positions) {
                    state_id_from_set_of_positions
                        .insert(set_of_positions.clone(), unallocated_state_id);
                    unallocated_state_id += 1;
                    unmarked_states.insert(set_of_positions.clone());
                }
                let to_combined_state_id = state_id_from_set_of_positions
                    .get(&set_of_positions)
                    .unwrap();
                state_transitions.insert(inp_id, *to_combined_state_id);
            }
        }
    }

    // The accepting states are those containing the position for the endmarker symbol #.
    let accepting_states: RoaringBitmap = {
        let mut accepting_states = RoaringBitmap::default();
        for (combined_state, state_id) in &state_id_from_set_of_positions {
            if combined_state.contains(&regex.endmarker_position) {
                accepting_states.insert(*state_id);
            }
        }
        accepting_states
    };

    let result = DFA {
        starting_state: *state_id_from_set_of_positions
            .get(&combined_starting_state)
            .unwrap(),
        transitions,
        accepting_states,
        inputs,
        subdfas,
        interner: regex.interner,
    };

    Ok(result)
}

struct HashableRoaringBitmap(Rc<RoaringBitmap>);

impl PartialEq for HashableRoaringBitmap {
    fn eq(&self, other: &Self) -> bool {
        if self.0.len() != other.0.len() {
            return false;
        }
        self.0
            .iter()
            .zip(other.0.iter())
            .all(|(left, right)| left == right)
    }
}

impl Eq for HashableRoaringBitmap {}

impl std::hash::Hash for HashableRoaringBitmap {
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        for elem in self.0.iter() {
            elem.hash(state);
        }
    }
}

#[derive(Debug, PartialEq, Eq, Clone, Copy, Hash)]
struct SetId(usize);

#[derive(Default)]
struct SetInternPool {
    pool: Vec<Rc<RoaringBitmap>>,
    id_from_set: HashMap<HashableRoaringBitmap, usize>,
}

impl SetInternPool {
    fn intern(&mut self, set: RoaringBitmap) -> SetId {
        let rc = Rc::new(set);
        let id = *self
            .id_from_set
            .entry(HashableRoaringBitmap(Rc::clone(&rc)))
            .or_insert_with(|| {
                let id = self.pool.len();
                self.pool.push(rc);
                id
            });
        SetId(id)
    }

    fn lookup(&self, id: SetId) -> Option<Rc<RoaringBitmap>> {
        self.pool.get(id.0).cloned()
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
struct Transition {
    from: StateId,
    to: StateId,
    input: InpId,
}

fn keep_only_states_with_input_transitions(
    starting_state: StateId,
    transitions: &[Transition],
    accepting_states: &RoaringBitmap,
) -> (Vec<Transition>, RoaringBitmap) {
    let states_with_input_transition =
        RoaringBitmap::from_iter(transitions.iter().map(|transition| transition.to));

    let alive_accepting_states =
        RoaringBitmap::from_sorted_iter(accepting_states.iter().filter(|state| {
            *state == starting_state || states_with_input_transition.contains(*state)
        }))
        .unwrap();

    let alive_transitions: Vec<Transition> = transitions
        .iter()
        .filter(|transition| {
            if transition.from == starting_state {
                return true;
            }
            if !states_with_input_transition.contains(transition.from)
                || !states_with_input_transition.contains(transition.to)
            {
                return false;
            }
            true
        })
        .cloned()
        .collect();

    (alive_transitions, alive_accepting_states)
}

fn eliminate_nonaccepting_states_without_output_transitions(
    transitions: &[Transition],
    accepting_states: &RoaringBitmap,
) -> Vec<Transition> {
    let states_with_output_transition =
        RoaringBitmap::from_iter(transitions.iter().map(|transition| transition.from));
    let alive_transitions: Vec<Transition> = transitions
        .iter()
        .filter(|transition| {
            accepting_states.contains(transition.to)
                || states_with_output_transition.contains(transition.to)
        })
        .cloned()
        .collect();
    alive_transitions
}

fn renumber_states(
    starting_state: StateId,
    transitions: &[Transition],
    accepting_states: &RoaringBitmap,
) -> (StateId, Vec<Transition>, RoaringBitmap) {
    let new_from_old_state_id = {
        let mut new_from_old_state_id: HashMap<StateId, StateId> = Default::default();
        let mut unallocated_state_id = 0;

        new_from_old_state_id
            .entry(starting_state)
            .or_insert_with(|| {
                let result = unallocated_state_id;
                unallocated_state_id += 1;
                result
            });

        for transition in transitions {
            new_from_old_state_id
                .entry(transition.from)
                .or_insert_with(|| {
                    let result = unallocated_state_id;
                    unallocated_state_id += 1;
                    result
                });
            new_from_old_state_id
                .entry(transition.to)
                .or_insert_with(|| {
                    let result = unallocated_state_id;
                    unallocated_state_id += 1;
                    result
                });
        }
        new_from_old_state_id
    };

    let new_starting_state = *new_from_old_state_id.get(&starting_state).unwrap();

    let new_transitions: Vec<Transition> = transitions
        .iter()
        .map(|Transition { from, to, input }| Transition {
            from: *new_from_old_state_id.get(from).unwrap(),
            to: *new_from_old_state_id.get(to).unwrap(),
            input: *input,
        })
        .collect();

    let new_accepting_states: RoaringBitmap = RoaringBitmap::from_iter(
        accepting_states
            .iter()
            .map(|old| *new_from_old_state_id.get(&old).unwrap()),
    );

    (new_starting_state, new_transitions, new_accepting_states)
}

fn hashmap_transitions_from_vec(
    transitions: &[Transition],
) -> IndexMap<StateId, IndexMap<InpId, StateId>> {
    let mut result: IndexMap<StateId, IndexMap<InpId, StateId>> = Default::default();

    for transition in transitions {
        result
            .entry(transition.from)
            .or_default()
            .insert(transition.input, transition.to);
    }

    result
}

fn find_bounds(
    transitions: &[Transition],
    group_min: u32,
    group_max: u32,
) -> Option<&[Transition]> {
    let inbetween_index = match transitions.binary_search_by(|transition| {
        if transition.to < group_min {
            return Ordering::Less;
        }
        if transition.to > group_max {
            return Ordering::Greater;
        }
        Ordering::Equal
    }) {
        Ok(index) => index,
        Err(_) => return None,
    };
    let lower_bound = {
        let mut lower_bound = inbetween_index;
        while lower_bound > 0 && transitions[lower_bound - 1].to >= group_min {
            lower_bound -= 1;
        }
        lower_bound
    };
    let upper_bound = {
        let mut upper_bound = inbetween_index;
        while upper_bound < transitions.len() - 1 && transitions[upper_bound + 1].to <= group_max {
            upper_bound += 1;
        }
        upper_bound
    };
    Some(&transitions[lower_bound..=upper_bound])
}

// Hopcroft's DFA minimization algorithm.
// References:
//  * The Dragon Book: Minimizing the Number of states of a DFA
//  * Engineering a Compiler, 3rd ed, 2.4.4 DFA to Minimal DFA
//  * https://github.com/BurntSushi/regex-automata/blob/c61a6d0f19b013dc832755375709023dfb9d5a8f/src/dfa/minimize.rs#L87
fn do_minimize(dfa: DFA) -> DFA {
    let mut pool = SetInternPool::default();
    let mut partitions: HashSet<SetId> = {
        let dead_state_group = RoaringBitmap::from_iter([DEAD_STATE_ID]);
        let all_states = dfa.get_all_states();
        let nonaccepting_states =
            [&all_states, &dfa.accepting_states, &dead_state_group].difference();
        if nonaccepting_states.is_empty() {
            // Nothing to minimize
            return dfa;
        }
        let nonaccepting_states_intern_id = pool.intern(nonaccepting_states);
        let accepting_states_intern_id = pool.intern(dfa.accepting_states.clone());
        let dead_state_intern_id = pool.intern(dead_state_group);
        HashSet::from_iter([
            dead_state_intern_id,
            accepting_states_intern_id,
            nonaccepting_states_intern_id,
        ])
    };
    let mut worklist = partitions.clone();
    let transitions_image = dfa.make_transitions_image();
    while let Some(group_id) = worklist.iter().next() {
        let group_id = *group_id;
        worklist.remove(&group_id);
        let group = pool.lookup(group_id).unwrap();
        let group_min = group.min().unwrap();
        let group_max = group.max().unwrap();

        let Some(transitions) = find_bounds(&transitions_image, group_min, group_max) else {
            continue;
        };

        let transitions_to_group: HashMap<InpId, RoaringBitmap> = {
            let mut group_transitions: HashMap<InpId, RoaringBitmap> = Default::default();
            for transition in transitions {
                if group.contains(transition.to) {
                    group_transitions
                        .entry(transition.input)
                        .or_default()
                        .insert(transition.from);
                }
            }
            group_transitions
        };
        for from_states in transitions_to_group.values() {
            let overlapping_sets: Vec<SetId> = partitions
                .iter()
                .filter(|set_id| !pool.lookup(**set_id).unwrap().is_disjoint(from_states))
                .copied()
                .collect();
            for intern_id in overlapping_sets {
                let states = pool.lookup(intern_id).unwrap();
                let states_to_remove = [&states, from_states].intersection();
                let remaining_states = [&states, &states_to_remove].difference();
                if remaining_states.is_empty() {
                    continue;
                }

                let num_states_to_remove = states_to_remove.len();
                let num_remaining_states = remaining_states.len();

                partitions.remove(&intern_id);
                let states_to_remove_intern_id = pool.intern(states_to_remove);
                let remaining_states_intern_id = pool.intern(remaining_states);
                partitions.insert(states_to_remove_intern_id);
                partitions.insert(remaining_states_intern_id);

                if worklist.contains(&intern_id) {
                    worklist.remove(&intern_id);
                    worklist.insert(states_to_remove_intern_id);
                    worklist.insert(remaining_states_intern_id);
                } else if num_states_to_remove <= num_remaining_states {
                    worklist.insert(states_to_remove_intern_id);
                } else {
                    worklist.insert(remaining_states_intern_id);
                }
            }
        }
    }

    let representative_id_from_state_id = {
        let mut representative_id_from_state_id: HashMap<StateId, StateId> = Default::default();
        for intern_id in &partitions {
            let partition_element = pool.lookup(*intern_id).unwrap();
            let representative_state_id = partition_element.min().unwrap();
            for state_id in partition_element.iter() {
                representative_id_from_state_id.insert(
                    StateId::try_from(state_id).unwrap(),
                    StateId::try_from(representative_state_id).unwrap(),
                );
            }
        }
        representative_id_from_state_id
    };

    let starting_state = *representative_id_from_state_id
        .get(&dfa.starting_state)
        .unwrap();

    let accepting_states = {
        let mut accepting_states: RoaringBitmap = Default::default();
        for state_id in &dfa.accepting_states {
            accepting_states.insert(*representative_id_from_state_id.get(&state_id).unwrap());
        }
        accepting_states
    };

    let transitions = {
        let mut transitions: Vec<Transition> = Default::default();
        for (from, tos) in &dfa.transitions {
            for (input, to) in tos {
                let representative = representative_id_from_state_id.get(to).unwrap();
                transitions.push(Transition {
                    from: *from,
                    to: *representative,
                    input: *input,
                });
            }
        }
        transitions
    };

    let (transitions, accepting_states) =
        keep_only_states_with_input_transitions(starting_state, &transitions, &accepting_states);
    let transitions =
        eliminate_nonaccepting_states_without_output_transitions(&transitions, &accepting_states);
    let (starting_state, transitions, accepting_states) =
        renumber_states(starting_state, &transitions, &accepting_states);
    let transitions = hashmap_transitions_from_vec(&transitions);
    DFA {
        starting_state,
        transitions,
        accepting_states,
        inputs: dfa.inputs,
        subdfas: dfa.subdfas,
        interner: dfa.interner,
    }
}

pub fn diagnostic_display_input<W: std::fmt::Write>(
    w: &mut W,
    input: &Inp,
    interner: Rc<RefCell<Interner>>,
) -> Result<()> {
    let interner = interner.borrow();
    match input {
        Inp::Literal {
            literal,
            description: None,
            fallback_level,
        } => write!(w, r#"{} ({fallback_level})"#, interner.lookup(*literal))?,
        Inp::Literal {
            literal,
            description: Some(descr),
            fallback_level,
        } => write!(
            w,
            r#"{} {:?} ({fallback_level})"#,
            interner.lookup(*literal),
            interner.lookup(*descr)
        )?,
        Inp::Star => write!(w, r#"*"#)?,
        Inp::Command { cmd, .. } => write!(w, r#"{{{{{{ {} }}}}}}"#, interner.lookup(*cmd))?,
        Inp::Compadd { cmd, .. } => write!(w, r#"{{{{{{ {} }}}}}}compadd"#, interner.lookup(*cmd))?,
        Inp::Subword { .. } => unreachable!(),
    }
    Ok(())
}

fn do_to_dot<W: Write>(
    output: &mut W,
    array_start: u32,
    dfa: &DFA,
    identifiers_prefix: &str,
    recursion_level: usize,
) -> Result<()> {
    let indentation = format!("\t{}", str::repeat("\t", recursion_level));

    let id_from_dfa = dfa.get_subwords(array_start as usize);

    if dfa.accepting_states.contains(dfa.starting_state) {
        writeln!(output, "{indentation}node [shape=doubleoctagon];")?;
    } else {
        writeln!(output, "{indentation}node [shape=octagon];")?;
    }
    writeln!(
        output,
        "{indentation}_{identifiers_prefix}{}[label=\"{identifiers_prefix}{}\"];",
        dfa.starting_state + array_start,
        dfa.starting_state + array_start
    )?;

    let regular_states = {
        let mut states = [&dfa.get_all_states(), &dfa.accepting_states].difference();
        states.remove(dfa.starting_state);
        states
    };

    writeln!(output, "{indentation}node [shape=circle];")?;
    for state in regular_states {
        writeln!(
            output,
            "{indentation}_{identifiers_prefix}{}[label=\"{identifiers_prefix}{}\"];",
            state + array_start,
            state + array_start
        )?;
    }

    writeln!(output)?;

    writeln!(output, "{indentation}node [shape=doublecircle];")?;
    for state in &dfa.accepting_states {
        writeln!(
            output,
            "{indentation}_{identifiers_prefix}{}[label=\"{identifiers_prefix}{}\"];",
            state + array_start,
            state + array_start
        )?;
    }

    writeln!(output)?;

    for (subdfaid, subdfa_id) in &id_from_dfa {
        writeln!(
            output,
            "{indentation}subgraph cluster_{identifiers_prefix}{subdfa_id} {{"
        )?;
        writeln!(output, "{indentation}\tlabel=\"subword {subdfa_id}\";")?;
        writeln!(output, "{indentation}\tcolor=grey91;")?;
        writeln!(output, "{indentation}\tstyle=filled;")?;
        let subdfa_identifiers_prefix = &format!("{subdfa_id}_");
        let subdfa = dfa.subdfas.lookup(*subdfaid);
        do_to_dot(
            output,
            array_start,
            subdfa,
            subdfa_identifiers_prefix,
            recursion_level + 1,
        )?;
        writeln!(output, "{indentation}}}")?;
    }

    for (from, tos) in &dfa.transitions {
        for (input_id, to) in tos {
            let input = dfa.get_input(*input_id);
            match input {
                Inp::Literal { .. } | Inp::Star | Inp::Command { .. } | Inp::Compadd { .. } => {
                    let label = {
                        let mut buffer = String::new();
                        diagnostic_display_input(&mut buffer, input, Rc::clone(&dfa.interner))?;
                        buffer.replace('\"', "\\\"")
                    };
                    writeln!(
                        output,
                        "{indentation}_{identifiers_prefix}{} -> _{identifiers_prefix}{} [label=\"{}\"];",
                        from + array_start,
                        to + array_start,
                        label
                    )?;
                }
                Inp::Subword {
                    subdfa: subdfaid, ..
                } => {
                    let subdfa = dfa.subdfas.lookup(*subdfaid);
                    let subdfa_id = *id_from_dfa.get(subdfaid).unwrap();
                    let subdfa_identifiers_prefix = &format!("{subdfa_id}_");
                    writeln!(
                        output,
                        r#"{indentation}_{identifiers_prefix}{} -> _{subdfa_identifiers_prefix}{} [style="dashed"];"#,
                        from + array_start,
                        subdfa.starting_state + array_start
                    )?;
                    for subdfa_accepting_state in &subdfa.accepting_states {
                        writeln!(
                            output,
                            r#"{indentation}_{subdfa_identifiers_prefix}{} -> _{identifiers_prefix}{} [style="dashed"];"#,
                            subdfa_accepting_state,
                            to + array_start
                        )?;
                    }
                }
            }
        }
    }

    Ok(())
}

impl DFA {
    pub fn from_regex(regex: Regex, subword_regexes: &RegexInternPool) -> Result<Self> {
        let subdfas = DFAInternPool::default();
        let dfa = dfa_from_regex(regex, subword_regexes, subdfas)?;
        dfa.check_ambiguity_best_effort()?;
        Ok(dfa)
    }

    // "I'll perform the ambiguity check myself" version.
    pub fn from_regex_raw(regex: Regex, subword_regexes: &RegexInternPool) -> Result<Self> {
        let subdfas = DFAInternPool::default();
        let dfa = dfa_from_regex(regex, subword_regexes, subdfas)?;
        Ok(dfa)
    }

    fn make_transitions_image(&self) -> Vec<Transition> {
        let mut result: Vec<Transition> = Default::default();
        for (from, tos) in &self.transitions {
            let meaningful_inputs: IndexSet<InpId> = tos.keys().cloned().collect();
            for (input, to) in tos {
                result.push(Transition {
                    from: *from,
                    to: *to,
                    input: *input,
                });
            }
            for inp_id in self.inputs.ids() {
                if meaningful_inputs.contains(&inp_id) {
                    continue;
                }
                result.push(Transition {
                    from: *from,
                    to: DEAD_STATE_ID,
                    input: inp_id,
                });
            }
        }

        result.sort_unstable_by_key(|transition| transition.to);
        result.dedup(); // should be redundant
        result
    }

    pub fn minimize(self) -> Self {
        do_minimize(self)
    }

    fn do_check_ambiguity_best_effort(
        &self,
        state: StateId,
        visited: &mut RoaringBitmap,
        path: &mut Vec<Inp>,
    ) -> Result<()> {
        let star_inputs: Vec<(Inp, StateId)> = self
            .iter_transitions_from(state)
            .map(|(input_id, to)| (self.get_input(input_id), to))
            .filter_map(|(input, to)| match input {
                Inp::Star => Some((input.clone(), to)),

                Inp::Command { .. } | Inp::Compadd { .. } => None,

                // Literals are always unambiguous.
                Inp::Literal { .. } => None,

                // It is assummed subword ambiguity checks happened already at this stage, while
                // their regexes were compiled into (sub-)DFAs.
                Inp::Subword { .. } => None,
            })
            .collect();

        if star_inputs.len() >= 2
            && star_inputs
                .iter()
                .any(|(_, to)| !self.accepting_states.contains(*to))
        {
            return Err(Error::AmbiguousDFA(
                path.to_owned().into_boxed_slice(),
                star_inputs.into_iter().map(|(input, _)| input).collect(),
            ));
        }

        let mut conflicting_description_inputs: Vec<(StrId, Option<StrId>)> = self
            .iter_transitions_from(state)
            .map(|(input_id, _)| self.get_input(input_id))
            .filter_map(|inp| match inp {
                Inp::Literal {
                    literal,
                    description,
                    ..
                } => Some((*literal, *description)),
                _ => None,
            })
            .collect();

        {
            let interner = self.interner.borrow();
            conflicting_description_inputs.sort_by(|(left, _), (right, _)| {
                interner.lookup(*left).cmp(interner.lookup(*right))
            });
        }
        conflicting_description_inputs
            .dedup_by_key(|(literal, description)| (*literal, *description));

        for slice in conflicting_description_inputs.windows(2) {
            let [
                (left_literal, left_description),
                (right_literal, right_description),
            ] = slice
            else {
                unreachable!()
            };

            if left_literal != right_literal {
                continue;
            }

            if left_description == right_description {
                continue;
            }

            return Err(Error::ConflictingDescriptions(
                path.to_owned().into_boxed_slice(),
                *left_literal,
                left_description.unwrap_or(StrId::EMPTY),
                right_description.unwrap_or(StrId::EMPTY),
            ));
        }

        for (input_id, to) in self.iter_transitions_from(state) {
            if !visited.contains(to) {
                visited.insert(to);
                let input = self.get_input(input_id);
                path.push(input.clone());
                self.do_check_ambiguity_best_effort(to, visited, path)?;
                path.pop();
            }
        }
        Ok(())
    }

    pub fn check_ambiguity_best_effort(&self) -> Result<()> {
        let mut visited: RoaringBitmap = Default::default();
        let mut path: Vec<Inp> = Default::default();
        self.do_check_ambiguity_best_effort(self.starting_state, &mut visited, &mut path)?;
        Ok(())
    }

    pub(crate) fn iter_inputs(&self) -> impl Iterator<Item = &Inp> + '_ {
        self.iter_transitions()
            .map(|(_, input_id, _)| self.get_input(input_id))
    }

    fn iter_transitions_from(&self, from: StateId) -> impl Iterator<Item = (InpId, StateId)> {
        match self.transitions.get(&from) {
            Some(transitions) => transitions.clone().into_iter(),
            None => IndexMap::<InpId, StateId>::default().into_iter(),
        }
    }

    pub(crate) fn iter_transitions(&self) -> impl Iterator<Item = (StateId, InpId, StateId)> + '_ {
        self.transitions
            .iter()
            .flat_map(|(from, tos)| tos.iter().map(|(input, to)| (*from, *input, *to)))
    }

    pub(crate) fn get_top_level_literals_decreasing_length(
        &self,
    ) -> IndexSet<(StrId, Option<StrId>)> {
        let mut result: IndexSet<(StrId, Option<StrId>)> = self
            .inputs
            .elems()
            .filter_map(|input| match input {
                Inp::Literal {
                    literal,
                    description,
                    ..
                } => Some((*literal, *description)),
                Inp::Subword { .. } => None,
                Inp::Star => None,
                Inp::Command { .. } | Inp::Compadd { .. } => None,
            })
            .collect();
        {
            let interner = self.interner.borrow();
            result.sort_unstable_by(|(left, _), (right, _)| {
                let left = interner.lookup(*left);
                let right = interner.lookup(*right);
                (left.len(), left).cmp(&(right.len(), right))
            });
        }
        result.reverse();
        result
    }

    pub(crate) fn get_literal_transitions_from(
        &self,
        from: StateId,
    ) -> Vec<(StrId, StrId, StateId)> {
        let map = match self.transitions.get(&from) {
            Some(map) => map,
            None => return vec![],
        };
        let transitions: Vec<(StrId, StrId, StateId)> = map
            .iter()
            .filter_map(|(input_id, to)| {
                let input = self.get_input(*input_id);
                match input {
                    Inp::Literal {
                        literal: input,
                        description,
                        ..
                    } => Some((*input, description.unwrap_or(StrId::EMPTY), *to)),
                    Inp::Subword { .. } | Inp::Star | Inp::Command { .. } | Inp::Compadd { .. } => {
                        None
                    }
                }
            })
            .collect();
        transitions
    }

    pub(crate) fn get_command_transitions_from(&self, from: StateId) -> Vec<(StrId, StateId)> {
        let map = match self.transitions.get(&from) {
            Some(map) => map,
            None => return vec![],
        };
        let transitions: Vec<(StrId, StateId)> = map
            .iter()
            .filter_map(|(input_id, to)| {
                let input = self.get_input(*input_id);
                match input {
                    Inp::Command { cmd, .. } => Some((*cmd, *to)),
                    Inp::Compadd { .. } | Inp::Literal { .. } | Inp::Subword { .. } | Inp::Star => {
                        None
                    }
                }
            })
            .collect();
        transitions
    }

    pub(crate) fn get_compadd_transitions_from(&self, from: StateId) -> Vec<(StrId, StateId)> {
        let map = match self.transitions.get(&from) {
            Some(map) => map,
            None => return vec![],
        };
        let transitions: Vec<(StrId, StateId)> = map
            .iter()
            .filter_map(|(input_id, to)| {
                let input = self.get_input(*input_id);
                match input {
                    Inp::Compadd { cmd, .. } => Some((*cmd, *to)),
                    Inp::Command { .. } | Inp::Literal { .. } | Inp::Subword { .. } | Inp::Star => {
                        None
                    }
                }
            })
            .collect();
        transitions
    }

    pub(crate) fn get_subword_transitions_from(&self, from: StateId) -> Vec<(DFAId, StateId)> {
        let map = match self.transitions.get(&from) {
            Some(map) => map,
            None => return vec![],
        };
        let transitions: Vec<(DFAId, StateId)> = map
            .iter()
            .filter_map(|(input_id, to)| match self.get_input(*input_id) {
                Inp::Subword { subdfa: dfa, .. } => Some((*dfa, *to)),
                Inp::Literal { .. } | Inp::Star | Inp::Command { .. } | Inp::Compadd { .. } => None,
            })
            .collect();
        transitions
    }

    pub(crate) fn get_all_states(&self) -> RoaringBitmap {
        let mut states: RoaringBitmap = Default::default();
        self.iter_transitions().for_each(|(from, _, to)| {
            states.insert(from);
            states.insert(to);
        });
        states.insert(DEAD_STATE_ID);
        states
    }

    pub(crate) fn iter_top_level_star_transitions(
        &self,
    ) -> impl Iterator<Item = (StateId, StateId)> + '_ {
        self.iter_transitions()
            .filter_map(move |(from, input_id, to)| {
                if self.get_input(input_id).is_star() {
                    Some((from, to))
                } else {
                    None
                }
            })
    }

    pub(crate) fn get_commands(&self) -> IndexSet<StrId> {
        let mut id_from_cmd: IndexSet<StrId> = Default::default();

        for input in self.iter_inputs() {
            match input {
                Inp::Literal { .. } | Inp::Star => {}
                Inp::Command {
                    cmd,
                    fallback_level: _,
                }
                | Inp::Compadd {
                    cmd,
                    fallback_level: _,
                } => {
                    id_from_cmd.insert(*cmd);
                }
                Inp::Subword {
                    subdfa: subdfaid, ..
                } => {
                    let subdfa = self.subdfas.lookup(*subdfaid);
                    for input in subdfa.iter_inputs() {
                        match input {
                            Inp::Literal { .. } | Inp::Subword { .. } | Inp::Star => {}
                            Inp::Command {
                                cmd,
                                fallback_level: _,
                            }
                            | Inp::Compadd {
                                cmd,
                                fallback_level: _,
                            } => {
                                id_from_cmd.insert(*cmd);
                            }
                        }
                    }
                }
            }
        }

        id_from_cmd
    }

    pub(crate) fn get_subwords(&self, first_id: usize) -> IndexMap<DFAId, usize> {
        let mut unallocated_id = first_id;
        let mut result: IndexMap<DFAId, usize> = Default::default();
        for (_, tos) in &self.transitions {
            for (input_id, _) in tos {
                let dfa = match self.get_input(*input_id) {
                    Inp::Subword { subdfa, .. } => subdfa,
                    Inp::Star | Inp::Command { .. } | Inp::Compadd { .. } | Inp::Literal { .. } => {
                        continue;
                    }
                };
                result.entry(*dfa).or_insert_with(|| {
                    let save = unallocated_id;
                    unallocated_id += 1;
                    save
                });
            }
        }
        result
    }

    pub(crate) fn get_max_fallback_level(&self) -> Option<usize> {
        self.iter_inputs()
            .filter_map(|input| input.get_fallback_level())
            .max()
    }

    pub(crate) fn iter_subwords(&self) -> impl Iterator<Item = &DFA> + '_ {
        self.iter_inputs().filter_map(|input| match input {
            Inp::Subword { subdfa, .. } => Some(self.subdfas.lookup(*subdfa)),
            Inp::Command { .. } | Inp::Literal { .. } | Inp::Star | Inp::Compadd { .. } => None,
        })
    }

    pub(crate) fn needs_subwords_code(&self) -> bool {
        self.iter_subwords().next().is_some()
    }

    pub(crate) fn needs_top_level_commands_code(&self) -> bool {
        self.iter_inputs().any(|input| match input {
            Inp::Command { .. } => true,
            Inp::Literal { .. } | Inp::Star | Inp::Compadd { .. } | Inp::Subword { .. } => false,
        })
    }

    pub(crate) fn needs_subword_commands_code(&self) -> bool {
        self.iter_subwords()
            .any(|subdfa| subdfa.needs_top_level_commands_code())
    }

    pub(crate) fn needs_top_level_compadds_code(&self) -> bool {
        self.iter_inputs().any(|input| match input {
            Inp::Compadd { .. } => true,
            Inp::Literal { .. } | Inp::Star | Inp::Command { .. } | Inp::Subword { .. } => false,
        })
    }

    pub(crate) fn needs_subword_compadds_code(&self) -> bool {
        self.iter_subwords()
            .any(|subdfa| subdfa.needs_top_level_compadds_code())
    }

    pub(crate) fn needs_top_level_star_code(&self) -> bool {
        self.iter_inputs().any(|input| match input {
            Inp::Star => true,
            Inp::Literal { .. }
            | Inp::Command { .. }
            | Inp::Compadd { .. }
            | Inp::Subword { .. } => false,
        })
    }

    pub(crate) fn needs_subword_star_code(&self) -> bool {
        self.iter_subwords()
            .any(|subdfa| subdfa.needs_top_level_star_code())
    }

    pub(crate) fn get_all_literals(&self, array_start: usize) -> Vec<(LiteralId, StrId, StrId)> {
        self.get_top_level_literals_decreasing_length()
            .into_iter()
            .enumerate()
            .map(|(id, (literal, description))| {
                (
                    (id + array_start) as LiteralId,
                    literal,
                    description.unwrap_or(StrId::EMPTY),
                )
            })
            .collect()
    }

    pub(crate) fn get_literal_transitions(
        &self,
        all_states: &RoaringBitmap,
        id_from_literal_description: &HashMap<(StrId, StrId), LiteralId>,
    ) -> BTreeMap<StateId, BTreeMap<LiteralId, StateId>> {
        let mut literal_transitions: BTreeMap<StateId, BTreeMap<LiteralId, StateId>> =
            Default::default();

        for state in all_states {
            let state_literal_transitions: BTreeMap<LiteralId, StateId> = self
                .get_literal_transitions_from(state)
                .iter()
                .map(|(literal, description, to)| {
                    (
                        *id_from_literal_description
                            .get(&(*literal, *description))
                            .unwrap() as LiteralId,
                        *to,
                    )
                })
                .collect();
            if !state_literal_transitions.is_empty() {
                literal_transitions.insert(state, state_literal_transitions);
            }
        }

        literal_transitions
    }

    pub(crate) fn get_command_transitions(
        &self,
        all_states: &RoaringBitmap,
        id_from_cmd: &IndexSet<StrId>,
    ) -> BTreeMap<StateId, BTreeMap<CommandId, StateId>> {
        let mut command_transitions: BTreeMap<StateId, BTreeMap<CommandId, StateId>> =
            Default::default();

        for state in all_states {
            let state_command_transitions: BTreeMap<CommandId, StateId> = self
                .get_command_transitions_from(state)
                .iter()
                .map(|(cmd, to)| (id_from_cmd.get_index_of(cmd).unwrap() as CommandId, *to))
                .collect();
            if !state_command_transitions.is_empty() {
                command_transitions.insert(state, state_command_transitions);
            }
        }

        command_transitions
    }

    pub(crate) fn get_compadd_transitions(
        &self,
        all_states: &RoaringBitmap,
        id_from_cmd: &IndexSet<StrId>,
    ) -> BTreeMap<StateId, BTreeMap<CommandId, StateId>> {
        let mut compadd_transitions: BTreeMap<StateId, BTreeMap<CommandId, StateId>> =
            Default::default();

        for state in all_states {
            let state_compadd_transitions: BTreeMap<CommandId, StateId> = self
                .get_compadd_transitions_from(state)
                .iter()
                .map(|(cmd, to)| (id_from_cmd.get_index_of(cmd).unwrap() as CommandId, *to))
                .collect();
            if !state_compadd_transitions.is_empty() {
                compadd_transitions.insert(state, state_compadd_transitions);
            }
        }

        compadd_transitions
    }

    pub(crate) fn get_literal_completions(
        &self,
        id_from_literal_description: &HashMap<(StrId, StrId), LiteralId>,
        max_fallback_level: usize,
    ) -> Vec<BTreeMap<StateId, RoaringBitmap>> {
        let mut completion_literals: Vec<BTreeMap<StateId, RoaringBitmap>> =
            vec![Default::default(); max_fallback_level + 1];

        for (from, input_id, _) in self.iter_transitions() {
            match self.get_input(input_id).clone() {
                Inp::Literal {
                    literal,
                    description,
                    fallback_level,
                } => {
                    let literal_id = *id_from_literal_description
                        .get(&(literal, description.unwrap_or(StrId::EMPTY)))
                        .unwrap();
                    completion_literals[fallback_level]
                        .entry(from)
                        .or_default()
                        .insert(literal_id);
                }
                Inp::Subword { .. } | Inp::Command { .. } | Inp::Compadd { .. } | Inp::Star => {}
            }
        }

        completion_literals
    }

    pub(crate) fn get_completion_subwords(
        &self,
        id_from_dfa: IndexMap<DFAId, usize>,
        max_fallback_level: usize,
    ) -> Vec<BTreeMap<StateId, Vec<usize>>> {
        let mut completion_subwords: Vec<BTreeMap<StateId, Vec<usize>>> =
            vec![Default::default(); max_fallback_level + 1];
        for (from, input_id, _) in self.iter_transitions() {
            match self.get_input(input_id).clone() {
                Inp::Subword {
                    subdfa,
                    fallback_level,
                } => {
                    let subword_id = *id_from_dfa.get(&subdfa).unwrap();
                    completion_subwords[fallback_level]
                        .entry(from)
                        .or_default()
                        .push(subword_id);
                }
                Inp::Literal { .. } | Inp::Command { .. } | Inp::Compadd { .. } | Inp::Star => {}
            }
        }
        completion_subwords
    }

    pub(crate) fn get_command_completions(
        &self,
        id_from_cmd: &IndexSet<StrId>,
        max_fallback_level: usize,
    ) -> Vec<BTreeMap<StateId, RoaringBitmap>> {
        let mut completion_commands: Vec<BTreeMap<StateId, RoaringBitmap>> =
            vec![Default::default(); max_fallback_level + 1];

        for (from, input_id, _) in self.iter_transitions() {
            match self.get_input(input_id).clone() {
                Inp::Command {
                    cmd,
                    fallback_level,
                } => {
                    let command_id = id_from_cmd.get_index_of(&cmd).unwrap();
                    completion_commands[fallback_level]
                        .entry(from)
                        .or_default()
                        .insert(command_id as CommandId);
                }
                Inp::Literal { .. } | Inp::Compadd { .. } | Inp::Subword { .. } | Inp::Star => {}
            }
        }
        completion_commands
    }

    pub(crate) fn get_completion_compadds(
        &self,
        id_from_cmd: &IndexSet<StrId>,
        max_fallback_level: usize,
    ) -> Vec<BTreeMap<StateId, Vec<usize>>> {
        let mut completion_compadds: Vec<BTreeMap<StateId, Vec<usize>>> =
            vec![Default::default(); max_fallback_level + 1];

        for (from, input_id, _) in self.iter_transitions() {
            match self.get_input(input_id).clone() {
                Inp::Compadd {
                    cmd,
                    fallback_level,
                } => {
                    let command_id = id_from_cmd.get_index_of(&cmd).unwrap();
                    completion_compadds[fallback_level]
                        .entry(from)
                        .or_default()
                        .push(command_id);
                }
                Inp::Literal { .. } | Inp::Command { .. } | Inp::Subword { .. } | Inp::Star => {}
            }
        }
        completion_compadds
    }

    pub fn to_dot<W: Write>(&self, output: &mut W, array_start: u32) -> Result<()> {
        writeln!(output, "digraph dfa {{")?;
        writeln!(output, "\trankdir=LR;")?;
        do_to_dot(output, array_start, self, "", 0)?;
        writeln!(output, "}}")?;
        Ok(())
    }

    #[allow(dead_code)]
    pub fn to_dot_file<P: AsRef<std::path::Path>>(&self, path: P, array_start: u32) -> Result<()> {
        let mut file = std::fs::File::create(path)?;
        self.to_dot(&mut file, array_start)?;
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use std::cell::RefCell;
    use std::ops::Rem;
    use std::rc::Rc;

    use crate::check::ValidGrammar;
    use crate::intern::Interner;
    use crate::parse::{Expr, ExprId, Grammar, HumanSpan, Shell, alloc};
    use crate::regex::{Regex, RegexInternPool};
    use Expr::*;
    use proptest::bits::{u64, usize};
    use proptest::test_runner::TestRng;

    use super::*;

    use proptest::prelude::*;

    impl Inp {
        fn literal(s: &str, interner: Rc<RefCell<Interner>>) -> Self {
            Inp::Literal {
                literal: interner.borrow_mut().intern(s),
                description: None,
                fallback_level: 0,
            }
        }
    }

    impl DFA {
        fn from_regex_lenient(
            regex: Regex,
            subword_regexes: &RegexInternPool,
            subdfas: DFAInternPool,
        ) -> Result<Self> {
            dfa_from_regex(regex, subword_regexes, subdfas)
        }

        fn accepts_str(&self, mut input: &str) -> bool {
            let interner = self.interner.borrow();
            let mut current_state = self.starting_state;
            'outer: while !input.is_empty() {
                for (transition_input_id, to) in self.iter_transitions_from(current_state) {
                    let transition_input = self.get_input(transition_input_id);
                    if let Inp::Literal { literal, .. } = transition_input {
                        let s = interner.lookup(*literal);
                        if input.starts_with(s) {
                            input = &input[s.len()..];
                            current_state = to;
                            continue 'outer;
                        }
                    }
                }

                for (transition_input_id, to) in self.iter_transitions_from(current_state) {
                    let transition_input = self.get_input(transition_input_id);
                    if transition_input.is_star() {
                        current_state = to;
                        break 'outer;
                    }
                }

                break;
            }
            self.accepting_states.contains(current_state)
        }

        fn accepts(&self, inputs: &[&str]) -> std::result::Result<bool, TestCaseError> {
            let interner = self.interner.borrow();
            let mut input_index = 0;
            let mut current_state = self.starting_state;
            'outer: loop {
                if input_index == inputs.len() {
                    break;
                }

                for (transition_input_id, to) in self.iter_transitions_from(current_state) {
                    let transition_input = self.get_input(transition_input_id);
                    if let Inp::Literal { literal, .. } = transition_input {
                        if inputs[input_index] == interner.lookup(*literal) {
                            input_index += 1;
                            current_state = to;
                            continue 'outer;
                        }
                    }
                }

                for (transition_input_id, to) in self.iter_transitions_from(current_state) {
                    let transition_input = self.get_input(transition_input_id);
                    if let Inp::Subword { subdfa, .. } = transition_input {
                        let dfa = self.subdfas.lookup(*subdfa);
                        if dfa.accepts_str(inputs[input_index]) {
                            input_index += 1;
                            current_state = to;
                            continue 'outer;
                        }
                    }
                }

                let anys: Vec<(InpId, StateId)> = self
                    .iter_transitions_from(current_state)
                    .filter(|(input_id, _)| self.get_input(*input_id).is_star())
                    .map(|(k, v)| (k.clone(), v))
                    .collect();
                // It's ambiguous which transition to take if there are two transitions
                // representing a nonterminal.
                assert!(anys.len() <= 1);

                for (transition_input_id, to) in anys {
                    let transition_input = self.get_input(transition_input_id);
                    if transition_input.is_star() {
                        input_index += 1;
                        current_state = to;
                        continue 'outer;
                    }
                }

                break;
            }
            Ok(self.accepting_states.contains(current_state.into()))
        }

        fn has_transition(&self, from: StateId, input: InpId, to: StateId) -> bool {
            *self.transitions.get(&from).unwrap().get(&input).unwrap() == to
        }
    }

    #[test]
    fn minimal_example() {
        let mut arena: Vec<Expr> = Default::default();
        let interner = Rc::new(RefCell::new(Interner::default()));
        let expr = alloc(&mut arena, Expr::term("foo", Rc::clone(&interner)));
        let mut subword_regexes = RegexInternPool::default();
        let regex = Regex::from_expr(expr, &arena, interner, &mut subword_regexes).unwrap();
        assert!(regex.check_ambiguities(&subword_regexes).is_ok());
        let dfa = DFA::from_regex(regex, &subword_regexes).unwrap();
        let foo = Inp::literal("foo", Rc::clone(&dfa.interner));
        let foo_id = dfa.inputs.find(&foo).unwrap();
        assert_eq!(dfa.transitions.len(), 2);
        let tos: IndexMap<InpId, StateId> = IndexMap::from_iter([(foo_id, 2)]);
        assert_eq!(*dfa.transitions.get(&1).unwrap(), tos);
        assert_eq!(dfa.accepting_states, RoaringBitmap::from_iter([2]));
        assert_eq!(dfa.starting_state, 1);
    }

    const TERMINALS: &[&str] = &["foo", "bar", "--baz", "--quux"];
    const NONTERMINALS: &[&str] = &["FILE", "DIRECTORY", "PATH"];

    #[derive(Debug, Clone)]
    enum TestExpr {
        Literal(&'static str),
        Nonterm(&'static str),
        Opt(Box<TestExpr>),
        Many1(Box<TestExpr>),
        Seq(Vec<TestExpr>),
        Alt(Vec<TestExpr>),
    }

    impl TestExpr {
        fn build(&self, arena: &mut Vec<Expr>, interner: Rc<RefCell<Interner>>) -> ExprId {
            match self {
                Self::Literal(s) => alloc(arena, Expr::term(s, interner)),
                Self::Nonterm(s) => alloc(arena, Expr::nontermref(s, interner)),
                Self::Opt(child) => {
                    let child = child.build(arena, interner);
                    alloc(
                        arena,
                        Optional {
                            child,
                            span: Default::default(),
                        },
                    )
                }
                Self::Many1(child) => {
                    let child = child.build(arena, interner);
                    alloc(
                        arena,
                        Many1 {
                            child,
                            span: Default::default(),
                        },
                    )
                }
                Self::Seq(children) => {
                    let children = children
                        .iter()
                        .map(|c| c.build(arena, Rc::clone(&interner)))
                        .collect();
                    alloc(
                        arena,
                        Sequence {
                            children,
                            span: HumanSpan::default(),
                        },
                    )
                }
                Self::Alt(children) => {
                    let children = children
                        .iter()
                        .map(|c| c.build(arena, Rc::clone(&interner)))
                        .collect();
                    alloc(
                        arena,
                        Alternative {
                            children,
                            span: HumanSpan::default(),
                        },
                    )
                }
            }
        }
    }

    fn arb_literal(inputs: &'static [&'static str]) -> BoxedStrategy<TestExpr> {
        (0..inputs.len())
            .prop_map(move |index| TestExpr::Literal(inputs[index]))
            .boxed()
    }

    fn arb_nonterminal(nonterminals: &'static [&'static str]) -> BoxedStrategy<TestExpr> {
        (0..nonterminals.len())
            .prop_map(move |index| TestExpr::Nonterm(nonterminals[index]))
            .boxed()
    }

    fn arb_optional(
        inputs: &'static [&'static str],
        nonterminals: &'static [&'static str],
        remaining_depth: usize,
        max_width: usize,
    ) -> BoxedStrategy<TestExpr> {
        arb_expr(inputs, nonterminals, remaining_depth - 1, max_width)
            .prop_map(|child| TestExpr::Opt(Box::new(child)))
            .boxed()
    }

    fn arb_many1(
        inputs: &'static [&'static str],
        nonterminals: &'static [&'static str],
        remaining_depth: usize,
        max_width: usize,
    ) -> BoxedStrategy<TestExpr> {
        arb_expr(inputs, nonterminals, remaining_depth - 1, max_width)
            .prop_map(|child| TestExpr::Many1(Box::new(child)))
            .boxed()
    }

    fn arb_sequence(
        inputs: &'static [&'static str],
        nonterminals: &'static [&'static str],
        remaining_depth: usize,
        max_width: usize,
    ) -> BoxedStrategy<TestExpr> {
        (2..max_width)
            .prop_flat_map(move |width| {
                let e = arb_expr(inputs, nonterminals, remaining_depth - 1, max_width);
                prop::collection::vec(e, width).prop_map(TestExpr::Seq)
            })
            .boxed()
    }

    fn arb_alternative(
        inputs: &'static [&'static str],
        nonterminals: &'static [&'static str],
        remaining_depth: usize,
        max_width: usize,
    ) -> BoxedStrategy<TestExpr> {
        (2..max_width)
            .prop_flat_map(move |width| {
                let e = arb_expr(inputs, nonterminals, remaining_depth - 1, max_width);
                prop::collection::vec(e, width).prop_map(TestExpr::Alt)
            })
            .boxed()
    }

    fn arb_expr(
        inputs: &'static [&'static str],
        nonterminals: &'static [&'static str],
        remaining_depth: usize,
        max_width: usize,
    ) -> BoxedStrategy<TestExpr> {
        if remaining_depth <= 1 {
            prop_oneof![arb_literal(inputs), arb_nonterminal(nonterminals)].boxed()
        } else {
            prop_oneof![
                arb_literal(inputs),
                arb_nonterminal(nonterminals),
                arb_optional(inputs, nonterminals, remaining_depth, max_width),
                arb_many1(inputs, nonterminals, remaining_depth, max_width),
                arb_sequence(inputs, nonterminals, remaining_depth, max_width),
                arb_alternative(inputs, nonterminals, remaining_depth, max_width),
            ]
            .boxed()
        }
    }

    fn do_arb_match(
        expr: &TestExpr,
        rng: &mut TestRng,
        max_width: usize,
        output: &mut Vec<String>,
    ) {
        match expr {
            TestExpr::Literal(term) => output.push((*term).to_owned()),
            TestExpr::Nonterm(_) => output.push("anything".to_owned()),
            TestExpr::Seq(children) => {
                for subexpr in children {
                    do_arb_match(subexpr, rng, max_width, output);
                }
            }
            TestExpr::Alt(children) => {
                let chosen_branch = rng.next_u64().rem(children.len() as u64) as usize;
                do_arb_match(&children[chosen_branch], rng, max_width, output);
            }
            TestExpr::Opt(subexpr) => {
                if rng.next_u64() % 2 == 0 {
                    do_arb_match(subexpr, rng, max_width, output);
                }
            }
            TestExpr::Many1(subexpr) => {
                let n = rng.next_u64();
                let chosen_len = n % (max_width as u64) + 1;
                for _ in 0..chosen_len {
                    do_arb_match(subexpr, rng, max_width, output);
                }
            }
        }
    }

    fn arb_match(e: TestExpr, mut rng: TestRng, max_width: usize) -> (TestExpr, Vec<String>) {
        let mut output: Vec<String> = Default::default();
        do_arb_match(&e, &mut rng, max_width, &mut output);
        (e, output)
    }

    // Produce an arbitrary sequence matching `e`.
    fn arb_expr_match(
        remaining_depth: usize,
        max_width: usize,
        inputs: &'static [&'static str],
        nonterminals: &'static [&'static str],
    ) -> BoxedStrategy<(TestExpr, Vec<String>)> {
        arb_expr(inputs, nonterminals, remaining_depth, max_width)
            .prop_perturb(move |e, rng| arb_match(e, rng, max_width))
            .boxed()
    }

    proptest! {
        #[test]
        fn accepts_arb_expr_input_from_regex((test_expr, input) in arb_expr_match(3, 3, TERMINALS, NONTERMINALS)) {
            let mut arena: Vec<Expr> = Default::default();
            let interner = Rc::new(RefCell::new(Interner::default()));
            let expr = test_expr.build(&mut arena, Rc::clone(&interner));
            let mut subword_regexes = RegexInternPool::default();
            let regex = Regex::from_expr(expr, &arena, interner, &mut subword_regexes).unwrap();
            prop_assume!(regex.check_ambiguities(&subword_regexes).is_ok());
            let dfa = DFA::from_regex_lenient(regex, &subword_regexes, DFAInternPool::default()).unwrap();
            prop_assume!(dfa.check_ambiguity_best_effort().is_ok());
            let input: Vec<&str> = input.iter().map(|s| s.as_str()).collect();
            prop_assert!(dfa.accepts(&input)?);
        }

        #[test]
        fn minimized_dfa_equivalent_to_input_one((test_expr, input) in arb_expr_match(10, 3, TERMINALS, NONTERMINALS)) {
            println!("{:?}", test_expr);
            println!("{:?}", input);
            let mut arena: Vec<Expr> = Default::default();
            let interner = Rc::new(RefCell::new(Interner::default()));
            let expr = test_expr.build(&mut arena, Rc::clone(&interner));
            let mut subword_regexes = RegexInternPool::default();
            let regex = Regex::from_expr(expr, &arena, interner, &mut subword_regexes).unwrap();
            prop_assume!(regex.check_ambiguities(&subword_regexes).is_ok());
            let dfa = DFA::from_regex_lenient(regex, &subword_regexes, DFAInternPool::default()).unwrap();
            prop_assume!(dfa.check_ambiguity_best_effort().is_ok());
            let input: Vec<&str> = input.iter().map(|s| s.as_str()).collect();
            prop_assert!(dfa.accepts(&input)?);
            let minimal_dfa = dfa.minimize();
            prop_assert!(minimal_dfa.accepts(&input)?);
        }
    }

    #[test]
    fn minimization_bug() {
        const INPUT: &str = "cmd (a a a [b] [a])...;";
        let g = Grammar::parse(INPUT).map_err(|e| e.to_string()).unwrap();
        let vg = ValidGrammar::from_grammar(g, Shell::Bash).unwrap();
        let mut subword_regexes = RegexInternPool::default();
        let regex = Regex::from_valid_grammar(&vg, &mut subword_regexes).unwrap();
        let dfa =
            DFA::from_regex_lenient(regex, &subword_regexes, DFAInternPool::default()).unwrap();
        let minimized = dfa.clone().minimize();

        let words = ["a", "a", "a", "a", "a", "a", "a", "a"];
        assert!(dfa.accepts(&words).unwrap());
        assert!(minimized.accepts(&words).unwrap());
    }

    #[test]
    fn engineering_a_compiler_book_dfa_minimization_example() {
        let interner = Rc::new(RefCell::new(Interner::default()));
        let mut inputs: InpInternPool = Default::default();
        let f_id = inputs.intern(Inp::literal("f", Rc::clone(&interner)));
        let e_id = inputs.intern(Inp::literal("e", Rc::clone(&interner)));
        let i_id = inputs.intern(Inp::literal("i", Rc::clone(&interner)));
        let dfa = {
            let starting_state = 0;
            let mut transitions: IndexMap<StateId, IndexMap<InpId, StateId>> = Default::default();
            transitions.entry(0).or_default().insert(f_id, 1);
            transitions.entry(1).or_default().insert(e_id, 2);
            transitions.entry(1).or_default().insert(i_id, 4);
            transitions.entry(2).or_default().insert(e_id, 3);
            transitions.entry(4).or_default().insert(e_id, 5);
            let accepting_states = RoaringBitmap::from_iter([3, 5]);
            DFA {
                starting_state,
                transitions,
                accepting_states,
                inputs,
                subdfas: DFAInternPool::default(),
                interner,
            }
        };
        let minimized = dfa.minimize();
        assert_eq!(minimized.starting_state, 0);
        assert_eq!(minimized.accepting_states, RoaringBitmap::from_iter([3]));
        assert!(minimized.has_transition(0, f_id, 1));
        assert!(minimized.has_transition(1, e_id, 2));
        assert!(minimized.has_transition(1, i_id, 2));
        assert!(minimized.has_transition(2, e_id, 3));
    }

    #[test]
    fn grammar_terms_get_deduped() {
        const INPUT: &str = r#"
foo DUPLICATED_TERM;
foo DUPLICATED_TERM;
"#;
        let g = Grammar::parse(INPUT).map_err(|e| e.to_string()).unwrap();
        let vg = ValidGrammar::from_grammar(g, Shell::Bash).unwrap();
        let mut subword_regexes = RegexInternPool::default();
        let regex = Regex::from_valid_grammar(&vg, &mut subword_regexes).unwrap();
        let dfa = DFA::from_regex(regex, &subword_regexes).unwrap();

        // There should be only one tansition on input Term("DUPLICATED_TERM")
        let transitions = dfa.get_literal_transitions_from(dfa.starting_state);
        assert_eq!(transitions.len(), 1);
        assert_eq!(
            dfa.interner.borrow().lookup(transitions[0].0),
            "DUPLICATED_TERM"
        );
    }

    // Makes a DFA out of `(from, input, to)` triples.
    fn make_dfa(
        starting_state: StateId,
        transitions: &[(StateId, usize, StateId)],
        accepting_states: &[StateId],
    ) -> DFA {
        let interner = Rc::new(RefCell::new(Interner::default()));
        let mut inputs: InpInternPool = Default::default();
        let mut result: IndexMap<StateId, IndexMap<InpId, StateId>> = Default::default();
        for (from, input, to) in transitions {
            let input_id = inputs.intern(Inp::literal(&input.to_string(), Rc::clone(&interner)));
            result.entry(*from).or_default().insert(input_id, *to);
        }
        DFA {
            starting_state,
            transitions: result,
            accepting_states: RoaringBitmap::from_iter(accepting_states),
            inputs,
            subdfas: DFAInternPool::default(),
            interner,
        }
    }

    // Produces DFAs that consist solely of states that are both
    // reachable from the starting state and able to reach an accepting state.
    fn arb_dfa(max_states: StateId, max_inputs: usize) -> impl Strategy<Value = DFA> {
        (2..=max_states, 1..=max_inputs)
            .prop_flat_map(|(num_states, num_inputs)| {
                let target = proptest::option::weighted(0.7, 1..=num_states);
                (
                    proptest::collection::vec(
                        proptest::collection::vec(target, num_inputs),
                        num_states as usize,
                    ),
                    proptest::collection::vec(proptest::bool::weighted(0.3), num_states as usize),
                )
            })
            .prop_filter_map("empty language", |(targets, accepting)| {
                let mut transitions: Vec<(StateId, usize, StateId)> = Default::default();
                for (from, tos) in (1..).zip(&targets) {
                    for (input, to) in tos.iter().enumerate() {
                        transitions.extend(to.map(|to| (from, input, to)));
                    }
                }
                let accepting: Vec<StateId> = (1..)
                    .zip(accepting)
                    .filter_map(|(state, is_accepting)| is_accepting.then_some(state))
                    .collect();

                let mut reachable = BTreeSet::from([1]);
                let mut productive = BTreeSet::from_iter(accepting.iter().copied());
                for _ in 0..targets.len() {
                    for (from, _, to) in &transitions {
                        if reachable.contains(from) {
                            reachable.insert(*to);
                        }
                        if productive.contains(to) {
                            productive.insert(*from);
                        }
                    }
                }
                let is_useful =
                    |state: &StateId| reachable.contains(state) && productive.contains(state);
                if !is_useful(&1) {
                    return None;
                }

                transitions.retain(|(from, _, to)| is_useful(from) && is_useful(to));
                let accepting: Vec<StateId> = accepting.into_iter().filter(is_useful).collect();
                Some(make_dfa(1, &transitions, &accepting))
            })
    }

    // Walks both DFAs in lockstep, checking they agree on every input sequence.
    fn accept_same_language(left: &DFA, right: &DFA) -> bool {
        let step = |dfa: &DFA, state: Option<StateId>, input: InpId| -> Option<StateId> {
            dfa.transitions.get(&state?)?.get(&input).copied()
        };
        let is_accepting = |dfa: &DFA, state: Option<StateId>| {
            state.is_some_and(|state| dfa.accepting_states.contains(state))
        };

        let start = (Some(left.starting_state), Some(right.starting_state));
        let mut visited = BTreeSet::from([start]);
        let mut unvisited = vec![start];
        while let Some((left_state, right_state)) = unvisited.pop() {
            if is_accepting(left, left_state) != is_accepting(right, right_state) {
                return false;
            }
            for input in left.inputs.ids() {
                let next = (
                    step(left, left_state, input),
                    step(right, right_state, input),
                );
                if visited.insert(next) {
                    unvisited.push(next);
                }
            }
        }
        true
    }

    proptest! {
        #[test]
        fn minimization_preserves_language(dfa in arb_dfa(10, 3)) {
            prop_assert!(accept_same_language(&dfa, &dfa.clone().minimize()));
        }
    }
}
