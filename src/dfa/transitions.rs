use super::InpId;
use crate::StateId;

// Outgoing transitions of every state, stored flat.  State `s` owns
// `pairs[offsets[s]..offsets[s + 1]]`, in the order the transitions were added.  State ids may
// have gaps; states without transitions own empty ranges.
#[derive(Debug, Clone, Default, PartialEq, Eq, Hash)]
pub(crate) struct Transitions {
    // Either empty or of length `max_state_with_transitions + 2`
    offsets: Vec<u32>,
    pairs: Vec<(InpId, StateId)>,
}

impl Transitions {
    // Groups `(from, input, to)` triples by `from`, keeping the order of transitions of each state.
    // Counting sort, hence linear and stable.
    pub(crate) fn from_unsorted(
        transitions: impl IntoIterator<Item = (StateId, InpId, StateId)>,
    ) -> Self {
        let transitions: Vec<(StateId, InpId, StateId)> = transitions.into_iter().collect();
        let Some(max_from) = transitions.iter().map(|(from, _, _)| *from).max() else {
            return Self::default();
        };
        u32::try_from(transitions.len()).expect("too many transitions");

        let mut offsets: Vec<u32> = vec![0; max_from as usize + 2];
        for (from, _, _) in &transitions {
            offsets[*from as usize + 1] += 1;
        }
        for state in 1..offsets.len() {
            offsets[state] += offsets[state - 1];
        }

        let mut unfilled = offsets.clone();
        let mut pairs = vec![(InpId(0), 0); transitions.len()];
        for (from, input, to) in transitions {
            let index = &mut unfilled[from as usize];
            pairs[*index as usize] = (input, to);
            *index += 1;
        }

        Self { offsets, pairs }
    }

    // True if no state has two transitions on the same input, as in a deterministic automaton
    pub(crate) fn has_distinct_inputs(&self) -> bool {
        self.offsets.windows(2).all(|range| {
            let pairs = &self.pairs[range[0] as usize..range[1] as usize];
            pairs
                .iter()
                .enumerate()
                .all(|(i, (input, _))| pairs[..i].iter().all(|(other, _)| other != input))
        })
    }

    pub(crate) fn outgoing(&self, state: StateId) -> &[(InpId, StateId)] {
        let state = state as usize;
        if state + 1 >= self.offsets.len() {
            return &[];
        }
        &self.pairs[self.offsets[state] as usize..self.offsets[state + 1] as usize]
    }

    // In the increasing order of `from`
    pub(crate) fn iter(&self) -> impl Iterator<Item = (StateId, InpId, StateId)> + '_ {
        self.offsets
            .windows(2)
            .enumerate()
            .flat_map(move |(from, range)| {
                self.pairs[range[0] as usize..range[1] as usize]
                    .iter()
                    .map(move |(input, to)| (from as StateId, *input, *to))
            })
    }
}

// Builds `Transitions` from transitions added in the non-decreasing order of `from`.
#[derive(Default)]
pub(crate) struct TransitionsBuilder {
    // `offsets[s]` is where transitions of state `s` start.  The last entry belongs to the state
    // being added to.
    offsets: Vec<u32>,
    pairs: Vec<(InpId, StateId)>,
}

impl TransitionsBuilder {
    pub(crate) fn push(&mut self, from: StateId, input: InpId, to: StateId) {
        let from = from as usize;
        assert!(
            from + 1 >= self.offsets.len(),
            "transitions must be added in the non-decreasing order of their source state"
        );
        while self.offsets.len() <= from {
            self.offsets.push(self.num_pairs());
        }
        self.pairs.push((input, to));
    }

    pub(crate) fn build(mut self) -> Transitions {
        if !self.offsets.is_empty() {
            self.offsets.push(self.num_pairs());
        }
        Transitions {
            offsets: self.offsets,
            pairs: self.pairs,
        }
    }

    fn num_pairs(&self) -> u32 {
        u32::try_from(self.pairs.len()).expect("too many transitions")
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    const A: InpId = InpId(0);
    const B: InpId = InpId(1);

    #[test]
    fn empty() {
        let transitions = Transitions::from_unsorted([]);
        assert_eq!(transitions, Transitions::default());
        assert_eq!(transitions.outgoing(0), &[]);
        assert_eq!(transitions.iter().count(), 0);
    }

    #[test]
    fn gaps_in_state_ids() {
        let transitions = Transitions::from_unsorted([(1, A, 2), (1, B, 4), (4, A, 5)]);
        assert_eq!(transitions.outgoing(0), &[]);
        assert_eq!(transitions.outgoing(1), &[(A, 2), (B, 4)]);
        assert_eq!(transitions.outgoing(2), &[]);
        assert_eq!(transitions.outgoing(3), &[]);
        assert_eq!(transitions.outgoing(4), &[(A, 5)]);
    }

    #[test]
    fn past_the_end() {
        let transitions = Transitions::from_unsorted([(1, A, 2)]);
        assert_eq!(transitions.outgoing(2), &[]);
        assert_eq!(transitions.outgoing(100), &[]);
    }

    #[test]
    fn keeps_order_of_each_states_transitions() {
        let transitions = Transitions::from_unsorted([(3, B, 1), (0, A, 3), (3, A, 2), (0, B, 3)]);
        assert_eq!(transitions.outgoing(0), &[(A, 3), (B, 3)]);
        assert_eq!(transitions.outgoing(3), &[(B, 1), (A, 2)]);
    }

    #[test]
    fn iterates_in_increasing_order_of_source_state() {
        let transitions = Transitions::from_unsorted([(3, B, 1), (0, A, 3), (3, A, 2), (0, B, 3)]);
        assert_eq!(
            Vec::from_iter(transitions.iter()),
            vec![(0, A, 3), (0, B, 3), (3, B, 1), (3, A, 2)]
        );
    }

    #[test]
    fn builder_matches_from_unsorted() {
        let mut builder = TransitionsBuilder::default();
        builder.push(1, A, 2);
        builder.push(1, B, 3);
        builder.push(3, A, 1);
        assert_eq!(
            builder.build(),
            Transitions::from_unsorted([(3, A, 1), (1, A, 2), (1, B, 3)])
        );
    }

    #[test]
    fn distinct_inputs() {
        assert!(
            Transitions::from_unsorted([(1, A, 2), (1, B, 2), (2, A, 1)]).has_distinct_inputs()
        );
        assert!(
            !Transitions::from_unsorted([(1, A, 2), (2, A, 1), (1, A, 3)]).has_distinct_inputs()
        );
    }

    #[test]
    #[should_panic(expected = "non-decreasing")]
    fn builder_rejects_decreasing_source_states() {
        let mut builder = TransitionsBuilder::default();
        builder.push(2, A, 1);
        builder.push(1, A, 1);
    }
}
