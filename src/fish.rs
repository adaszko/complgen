use std::cell::RefCell;
use std::io::Write;
use std::rc::Rc;

use crate::dfa::DFA;
use crate::intern::{Interner, StrId};
use crate::tables::{CompletionTransitions, LookupTables, MatchTransitions, get_lookup_tables};
use crate::{Result, signature};
use hashbrown::HashMap;
use indexmap::{IndexMap, IndexSet};
use itertools::Itertools;

// * array indices start at 1 in fish, not 0 (!)
// * --local limits the scope of a varible to the innermost block (!), not the function (!).  That
//   includes things like an if block.  Therefore the prevalent use of --local in this module is
//   not warranted and can be changed.
// * Unlike in other shells, scoping *is not* dynamic in fish!  It's lexical-ish!
// * Metaprogramming:
//   1) $$var_name (https://fishshell.com/docs/current/language.html#dereferencing-variables)
//   2) $$var_name[1][$index]: deref $index-th elem of the list whose name is held in $var_name
//   3) printf [...] | source
// * echo foo:$bar prints nothing if $bar expands to an empty string (!)
// * The completion script is responsible for filtering candidates (!)
// * Avoid `for i in (seq ...)` loops because they shell out and are thus very slow; Prefer while
//   loops with manually incremented counter instead

pub const ARRAY_START: u32 = 1;

fn make_string_constant(s: &str) -> String {
    format!(
        r#""{}""#,
        s.replace('\\', "\\\\")
            .replace('\"', "\\\"")
            .replace('$', "\\$")
    )
}

pub const MATCH_FN_NAME: &str = "__complgen_match";

fn write_match_fn<W: Write>(output: &mut W) -> Result<()> {
    // Unzip candidates from stdin into two arrays -- candidates and descriptions
    writeln!(
        output,
        r#"function {MATCH_FN_NAME}
    set prefix $argv[1]

    set candidates
    set descriptions
    while read c
        set a (string split --max 1 -- "	" $c)
        set --append candidates $a[1]
        if set --query a[2]
            set --append descriptions $a[2]
        else
            set --append descriptions ""
        end
    end

    if test -z "$candidates"
        return 1
    end

    set escaped_prefix (string escape --style=regex -- $prefix)
    set regex "^$escaped_prefix.*"

    set matches_case_sensitive
    set descriptions_case_sensitive
    set i 1
    while test $i -le (count $candidates)
        if string match --regex --quiet --entire -- $regex $candidates[$i]
            set --append matches_case_sensitive $candidates[$i]
            set --append descriptions_case_sensitive $descriptions[$i]
        end
        set i (math $i + 1)
    end

    if set --query matches_case_sensitive[1]
        set i 1
        while test $i -le (count $matches_case_sensitive)
            printf '%s	%s\n' $matches_case_sensitive[$i] $descriptions_case_sensitive[$i]
            set i (math $i + 1)
        end
        return 0
    end

    set matches_case_insensitive
    set descriptions_case_insensitive
    set i 1
    while test $i -le (count $candidates)
        if string match --regex --quiet --ignore-case --entire -- $regex $candidates[$i]
            set --append matches_case_insensitive $candidates[$i]
            set --append descriptions_case_insensitive $descriptions[$i]
        end
        set i (math $i + 1)
    end

    if set --query matches_case_insensitive[1]
        set i 1
        while test $i -le (count $matches_case_insensitive)
            printf '%s	%s\n' $matches_case_insensitive[$i] $descriptions_case_insensitive[$i]
            set i (math $i + 1)
        end
        return 0
    end

    return 1
end
"#
    )?;

    Ok(())
}

fn write_subword_fn<W: Write>(
    buffer: &mut W,
    command: &str,
    needs_commands_code: bool,
    needs_star_code: bool,
) -> Result<()> {
    write!(
        buffer,
        r#"function _{command}_subword
    set mode $argv[1]
    set word $argv[2]
"#
    )?;

    write!(
        buffer,
        r#"
    set subword_state 1
    set char_index 1
    set matched 0
    while true
        if test $char_index -gt (string length -- "$word")
            set matched 1
            break
        end

        set subword (string sub --start=$char_index -- "$word")

        if set --query subword_literal_transitions_inputs[$subword_state] && test -n $subword_literal_transitions_inputs[$subword_state]
            set inputs (string split ' ' $subword_literal_transitions_inputs[$subword_state])
            set tos (string split ' ' $subword_literal_transitions_tos[$subword_state])

            set stop_matching 0
            set literal_matched 0
            set literal_id 1
            while test $literal_id -le (count $subword_literals)
                set literal $subword_literals[$literal_id]
                if test $subword = $literal
                    set index (contains --index -- "$literal_id" $inputs)
                    set subword_state $tos[$index]
                    set literal_len (string length -- "$literal")
                    set char_index (math $char_index + $literal_len)
                    set literal_matched 1
                    break
                end
                if string match --quiet -- "$subword*" $literal
                    set stop_matching 1
                    break
                end
                if string match --quiet -- "$literal*" $subword
                    set index (contains --index -- "$literal_id" $inputs)
                    set subword_state $tos[$index]
                    set literal_len (string length -- "$literal")
                    set char_index (math $char_index + $literal_len)
                    set literal_matched 1
                    break
                end
                set literal_id (math $literal_id + 1)
            end
            if test $stop_matching -ne 0
                break
            end
            if test $literal_matched -ne 0
                continue
            end
        end"#
    )?;

    if needs_commands_code {
        write!(
            buffer,
            r#"
        if set --query subword_command_transitions[$subword_state] && test -n $subword_command_transitions[$subword_state]
            set state_transitions (string split ' ' $subword_command_transitions[$subword_state])
            set command_matched 0
            set matched 0
            for cmd_to in $state_transitions
                set fields (string split ',' $cmd_to)
                set cmd_id $fields[1]
                set to $fields[2]
                set function_name _{command}_cmd_$cmd_id
                set candidates ($function_name "" "")
                set i 1
                while test $i -le (count $candidates)
                    set candidate_description (string split --max 1 -- "	" $candidates[$i])
                    set candidates[$i] $candidate_description[1]
                    set i (math $i + 1)
                end
                set indexes (
                    set i 1
                    while test $i -le (count $candidates)
                        printf '%s %s %s\n' $i (string length -- $candidates[$i]) $candidates[$i]
                        set i (math $i + 1)
                    end | sort -nrk2,2 -rk3 | string split -f1 ' '
                )
                set decreasing_length (for i in $indexes; echo $candidates[$i]; end)

                for candidate in $decreasing_length
                    if test $candidate = $subword
                        set subword_state $to
                        set match_len (string length -- $candidate)
                        set char_index (math $char_index + $match_len)
                        set command_matched 1
                        break
                    end

                    if string match --quiet -- "$subword*" $candidate
                        set command_matched 1
                        set matched 1
                        break
                    end

                    if string match --quiet -- "$candidate*" $subword
                        set subword_state $to
                        set match_len (string length -- $candidate)
                        set char_index (math $char_index + $match_len)
                        set command_matched 1
                        break
                    end
                end
                if test $command_matched -ne 0
                    break
                end
            end
            if test $matched -ne 0
                break
            end
            if test $command_matched -ne 0
                continue
            end
        end
"#
        )?;
    }

    if needs_star_code {
        write!(
            buffer,
            r#"
        set index (contains --index -- "$subword_state" $subword_star_transitions_from)
        if test -n "$index"
            set matched 1
            break
        end
"#
        )?;
    }

    write!(
        buffer,
        r#"
        break
    end

    if test $mode = matches
        return (math 1 - $matched)
    end
"#
    )?;

    // /////////////// Completion /////////////////////////

    write!(
        buffer,
        r#"
    set completed_prefix (string sub --start=$char_index -- $word)

    set matched_prefix
    if test $char_index -eq 1
        set matched_prefix ""
    else
        set matched_prefix (string sub --end=(math $char_index - 1) -- "$word")
    end

    set fallback_level 0
    while test $fallback_level -le $subword_max_fallback_level
        set candidates
        set froms_name subword_literal_froms_level_$fallback_level
        set froms (string split ' ' $$froms_name)
        if contains $subword_state $froms
            set index (contains --index -- "$subword_state" $froms)
            set transitions_name subword_literal_inputs_level_$fallback_level
            set transitions (string split ' ' $$transitions_name[1][$index])
            for literal_id in $transitions
                set completed_prefix_len (string length -- $completed_prefix)
                if test $completed_prefix_len -gt 0
                    set literal $subword_literals[$literal_id]
                    set slice (string sub --end=$completed_prefix_len -- $literal)
                    if test "$slice" != "$completed_prefix"
                        continue
                    end
                end
                set subword_descr_index (contains --index -- "$literal_id" $subword_descr_literal_ids)
                if test -n "$subword_descr_index"
                    set --append candidates (printf '%s%s\t%s\n' $matched_prefix $subword_literals[$literal_id] $subword_descrs[$subword_descr_ids[$subword_descr_index]])
                else
                    set --append candidates (printf '%s%s\n' $matched_prefix $subword_literals[$literal_id])
                end
            end
        end"#
    )?;

    if needs_commands_code {
        write!(
            buffer,
            r#"
        set froms_name subword_command_froms_level_$fallback_level
        set froms (string split ' ' $$froms_name)
        set index (contains --index -- "$subword_state" $froms)
        if test -n "$index"
            set subword_commands_level_name subword_commands_level_$fallback_level
            set function_id $$subword_commands_level_name[1][$index]
            set function_name _{command}_cmd_$function_id
            $function_name "$completed_prefix" "$matched_prefix" | while read line
                set --append candidates (printf '%s%s\n' $matched_prefix $line)
            end
        end"#
        )?;
    }

    write!(
        buffer,
        r#"
        printf '%s\n' $candidates | {MATCH_FN_NAME} && break
        set fallback_level (math $fallback_level + 1)
    end
end

"#
    )?;

    Ok(())
}

fn write_literals<W: Write>(
    buffer: &mut W,
    all_literals: &[(crate::LiteralId, StrId, StrId)],
    prefix: Option<&str>,
    interner: Rc<RefCell<Interner>>,
) -> Result<()> {
    let interner = interner.borrow();
    let scope_patch = if let Some(prefix) = prefix {
        &format!("--global {}", prefix)
    } else {
        ""
    };

    let literals: String = all_literals
        .iter()
        .map(|(_, literal, _)| make_string_constant(interner.lookup(*literal)))
        .join(" ");
    writeln!(buffer, r#"    set {scope_patch}literals {literals}"#)?;

    // Use dummy value as 0th element due to fish arrays starting at 1
    let descrs: IndexSet<StrId> = std::iter::once(StrId::EMPTY)
        .chain(
            all_literals
                .iter()
                .map(|(_, _, descr)| *descr)
                .filter(|d| *d != StrId::EMPTY),
        )
        .collect();
    for descr in &descrs {
        if *descr == StrId::EMPTY {
            continue;
        }
        let id = descrs.get_index_of(descr).unwrap();
        writeln!(
            buffer,
            r#"    set {scope_patch}descrs[{id}] {}"#,
            make_string_constant(interner.lookup(*descr))
        )?;
    }

    let descr_id_from_literal_id: IndexMap<u32, usize> = all_literals
        .iter()
        .filter_map(|(id, _, description)| descrs.get_index_of(description).map(|d| (*id, d)))
        .filter(|(_, d)| *d > 0)
        .collect();
    let descr_literal_ids = descr_id_from_literal_id
        .iter()
        .map(|(literal_id, _)| format!("{literal_id}"))
        .join(" ");

    if !descr_id_from_literal_id.is_empty() {
        writeln!(
            buffer,
            r#"    set {scope_patch}descr_literal_ids {descr_literal_ids}"#
        )?;
    }

    if !descr_id_from_literal_id.is_empty() {
        let descr_ids = descr_id_from_literal_id
            .iter()
            .map(|(_, descr_id)| format!("{descr_id}"))
            .join(" ");
        writeln!(buffer, r#"    set {scope_patch}descr_ids {descr_ids}"#)?;
    }

    Ok(())
}

fn write_matching_tables<W: Write>(
    buffer: &mut W,
    lookups: &MatchTransitions,
    prefix: Option<&str>,
) -> Result<()> {
    let scope_patch = if let Some(prefix) = prefix {
        &format!("--global {}", prefix)
    } else {
        ""
    };

    if let Some(max_state_id) = lookups.literal.keys().max() {
        let mut literal_transitions_inputs_initializer: Vec<String> = Default::default();
        let mut literal_transitions_tos_initializer: Vec<String> = Default::default();
        for state in 0..=*max_state_id {
            let Some(state_transitions) = lookups.literal.get(&state) else {
                literal_transitions_inputs_initializer.push(make_string_constant(""));
                literal_transitions_tos_initializer.push(make_string_constant(""));
                continue;
            };
            let state_inputs = state_transitions
                .keys()
                .map(|literal_id| format!("{}", literal_id))
                .join(" ");
            literal_transitions_inputs_initializer.push(make_string_constant(&state_inputs));

            let state_tos: String = state_transitions
                .values()
                .map(|to| format!("{}", to + ARRAY_START))
                .join(" ");
            literal_transitions_tos_initializer.push(make_string_constant(&state_tos));
        }

        writeln!(
            buffer,
            r#"    set {scope_patch}literal_transitions_inputs {}"#,
            literal_transitions_inputs_initializer.join(" "),
        )?;
        writeln!(
            buffer,
            r#"    set {scope_patch}literal_transitions_tos {}"#,
            literal_transitions_tos_initializer.join(" "),
        )?;
    }

    if let Some(command_transitions) = &lookups.command {
        for (state, state_transitions) in command_transitions {
            let transitions = state_transitions
                .iter()
                .map(|(cmd, to)| (*cmd, to + ARRAY_START))
                .map(|(cmd, to)| format!("{cmd},{to}"))
                .join(" ");

            writeln!(
                buffer,
                r#"    set {scope_patch}command_transitions[{}] {}"#,
                state + ARRAY_START,
                make_string_constant(&transitions),
            )?;
        }
    }

    if let Some(star_transitions) = &lookups.star {
        if !star_transitions.is_empty() {
            let star_transitions_from = star_transitions
                .iter()
                .map(|(from, _)| format!("{}", from + ARRAY_START))
                .join(" ");
            writeln!(
                buffer,
                r#"    set {scope_patch}star_transitions_from {star_transitions_from}"#
            )?;
            let star_transitions_to = star_transitions
                .iter()
                .map(|(_, to)| format!("{}", to + ARRAY_START))
                .join(" ");
            writeln!(
                buffer,
                r#"    set {scope_patch}star_transitions_to {star_transitions_to}"#
            )?;
        }
    }

    Ok(())
}

fn write_completion_tables<W: Write>(
    buffer: &mut W,
    lookups: &CompletionTransitions,
    prefix: Option<&str>,
) -> Result<()> {
    let scope_patch = if let Some(prefix) = prefix {
        &format!("--global {}", prefix)
    } else {
        ""
    };

    for (level, transitions) in lookups.literal.iter().enumerate() {
        let froms_initializer = transitions
            .keys()
            .map(|from_state| format!("{}", from_state + ARRAY_START))
            .join(" ");
        writeln!(
            buffer,
            r#"    set {scope_patch}literal_froms_level_{level} {froms_initializer}"#
        )?;

        let literals_initializer = transitions
            .values()
            .map(|literal_ids| {
                make_string_constant(&literal_ids.iter().map(|id| format!("{}", id)).join(" "))
            })
            .join(" ");
        writeln!(
            buffer,
            r#"    set {scope_patch}literal_inputs_level_{level} {}"#,
            literals_initializer,
        )?;
    }

    if let Some(command_completions) = &lookups.command {
        for (level, transitions) in command_completions.iter().enumerate() {
            let from_initializer = transitions
                .keys()
                .map(|from_state| from_state + ARRAY_START)
                .join(" ");
            writeln!(
                buffer,
                r#"    set {scope_patch}command_froms_level_{level} {from_initializer}"#
            )?;

            let commands_initializer = transitions
                .values()
                .map(|state_commands| {
                    let cell = state_commands
                        .iter()
                        .map(|literal_id| format!("{}", literal_id))
                        .join(" ");
                    format!(r#""{}""#, cell)
                })
                .join(" ");
            writeln!(
                buffer,
                r#"    set {scope_patch}commands_level_{level} {commands_initializer}"#
            )?;
        }
    }

    writeln!(
        buffer,
        r#"    set --global subword_max_fallback_level {}"#,
        lookups.max_fallback_level
    )?;

    Ok(())
}

fn write_subword_wrapper_fn<W: Write>(
    buffer: &mut W,
    command: &str,
    id: usize,
    lookups: &LookupTables,
    interner: Rc<RefCell<Interner>>,
) -> Result<()> {
    writeln!(buffer, r#"function _{command}_subword_{id}"#)?;
    write_literals(buffer, &lookups.all_literals, Some("subword_"), interner)?;
    write_matching_tables(buffer, &lookups.match_transitions, Some("subword_"))?;
    write_completion_tables(buffer, &lookups.completion_transitions, Some("subword_"))?;
    writeln!(buffer, r#"    _{command}_subword "$argv[1]" "$argv[2]""#)?;
    writeln!(buffer, r#"end"#)?;
    Ok(())
}

fn write_subword_shape_fn<W: Write>(
    buffer: &mut W,
    command: &str,
    shape_id: usize,
    lookups: &LookupTables,
) -> Result<()> {
    writeln!(buffer, r#"function _{command}_subword_shape_{shape_id}"#)?;
    write_matching_tables(buffer, &lookups.match_transitions, Some("subword_"))?;
    write_completion_tables(buffer, &lookups.completion_transitions, Some("subword_"))?;
    writeln!(buffer, r#"    _{command}_subword "$argv[1]" "$argv[2]""#)?;
    writeln!(buffer, r#"end"#)?;
    Ok(())
}

fn write_subword_shape_wrapper_fn<W: Write>(
    buffer: &mut W,
    command: &str,
    id: usize,
    shape_id: usize,
    lookups: &LookupTables,
    interner: Rc<RefCell<Interner>>,
) -> Result<()> {
    writeln!(buffer, r#"function _{command}_subword_{id}"#)?;
    write_literals(buffer, &lookups.all_literals, Some("subword_"), interner)?;
    writeln!(
        buffer,
        r#"    _{command}_subword_shape_{shape_id} "$argv[1]" "$argv[2]""#
    )?;
    writeln!(buffer, r#"end"#)?;
    Ok(())
}

pub fn write_completion_script<W: Write>(buffer: &mut W, command: &str, dfa: &DFA) -> Result<()> {
    let needs_subwords_code = dfa.needs_subwords_code();
    let needs_top_level_commands_code = dfa.needs_top_level_commands_code();
    let needs_subword_commands_code = dfa.needs_subword_commands_code();
    let needs_top_level_star_code = dfa.needs_top_level_star_code();
    let needs_subword_star_code = dfa.needs_subword_star_code();

    writeln!(buffer, "# {}", signature(command))?;
    writeln!(buffer)?;

    let id_from_cmd = dfa.get_commands();
    {
        let interner = dfa.interner.borrow();
        for cmd in &id_from_cmd {
            let id = id_from_cmd.get_index_of(cmd).unwrap();
            let cmd = interner.lookup(*cmd);
            write!(
                buffer,
                r#"function _{command}_cmd_{id}
    {cmd}
end

"#
            )?;
        }
    }

    let id_from_dfa = dfa.get_subwords(ARRAY_START as usize);
    if needs_subwords_code {
        let tables_from_id = {
            let mut lookup_tables: HashMap<usize, LookupTables> = Default::default();
            for (dfaid, id) in &id_from_dfa {
                let subdfa = dfa.subdfas.lookup(*dfaid);
                let tables = get_lookup_tables(
                    subdfa,
                    &id_from_cmd,
                    ARRAY_START as usize,
                    needs_subword_commands_code,
                    false,
                    needs_subword_star_code,
                );
                lookup_tables.insert(*id, tables);
            }
            lookup_tables
        };

        let mut hashes: Vec<(usize, u64)> = Default::default();
        for (id, table) in &tables_from_id {
            hashes.push((*id, table.shape_hash()));
        }
        hashes.sort_by_key(|(_, hash)| *hash);

        let isomorphic_subwords =
            hashes.chunk_by(|(left_id, left_hash), (right_id, right_hash)| {
                if left_hash != right_hash {
                    return false;
                }

                let left = tables_from_id.get(left_id).unwrap();
                let right = tables_from_id.get(right_id).unwrap();

                left.isomorphic_to(right)
            });

        for (shape_id, chunk) in isomorphic_subwords.enumerate() {
            if chunk.len() > 1 {
                let (chunk_leader_id, _) = chunk[0];
                let chunk_leader_tables = tables_from_id.get(&chunk_leader_id).unwrap();
                write_subword_shape_fn(buffer, command, shape_id, chunk_leader_tables)?;
                writeln!(buffer)?;
                for (id, _) in chunk {
                    let tables = tables_from_id.get(id).unwrap();
                    write_subword_shape_wrapper_fn(
                        buffer,
                        command,
                        *id,
                        shape_id,
                        tables,
                        Rc::clone(&dfa.interner),
                    )?;
                    writeln!(buffer)?;
                }
            } else {
                let [(id, _)] = chunk else { unreachable!() };
                let tables = tables_from_id.get(id).unwrap();
                write_subword_wrapper_fn(buffer, command, *id, tables, Rc::clone(&dfa.interner))?;
                writeln!(buffer)?;
            }
        }
    }

    write_match_fn(buffer)?;

    if needs_subwords_code {
        write_subword_fn(
            buffer,
            command,
            needs_subword_commands_code,
            needs_subword_star_code,
        )?;
    }

    writeln!(buffer)?;

    write!(buffer, r#"function _{command}"#)?;

    write!(
        buffer,
        r#"
    set COMP_LINE (commandline --cut-at-cursor)
"#
    )?;

    write!(
        buffer,
        r#"
    set COMP_WORDS
    echo $COMP_LINE | read --tokenize --array COMP_WORDS
    if string match --quiet --regex '.*\s$' $COMP_LINE
        set COMP_CWORD (math (count $COMP_WORDS) + 1)
    else
        set COMP_CWORD (count $COMP_WORDS)
    end

"#
    )?;

    let lookups = get_lookup_tables(
        dfa,
        &id_from_cmd,
        ARRAY_START as usize,
        needs_top_level_commands_code,
        false,
        needs_top_level_star_code,
    );
    writeln!(buffer, r#"    set descrs"#)?;
    writeln!(buffer, r#"    set descr_literal_ids"#)?;
    write_literals(
        buffer,
        &lookups.all_literals,
        None,
        Rc::clone(&dfa.interner),
    )?;
    writeln!(buffer, r#"    set literal_transitions_inputs"#)?;
    writeln!(buffer, r#"    set command_transitions"#,)?;
    writeln!(buffer, r#"    set star_transitions_from"#,)?;
    writeln!(buffer, r#"    set star_transitions_to"#,)?;
    write_matching_tables(buffer, &lookups.match_transitions, None)?;

    if needs_subwords_code {
        for state in dfa.get_all_states() {
            let subword_transitions = dfa.get_subword_transitions_from(state);
            if subword_transitions.is_empty() {
                continue;
            }

            let subword_ids: String = subword_transitions
                .iter()
                .map(|(dfa, _)| format!("{}", id_from_dfa.get(dfa).unwrap()))
                .join(" ");
            let tos: String = subword_transitions
                .iter()
                .map(|(_, to)| format!("{}", to + ARRAY_START))
                .join(" ");
            writeln!(
                buffer,
                r#"    set subword_transitions_ids[{}] {}"#,
                state + ARRAY_START,
                make_string_constant(&subword_ids),
            )?;
            writeln!(
                buffer,
                r#"    set subword_transitions_tos[{}] {}"#,
                state + ARRAY_START,
                make_string_constant(&tos),
            )?;
        }
    }

    write!(
        buffer,
        r#"
    set state {starting_state}
    set word_index 2
    while test $word_index -lt $COMP_CWORD
        set -- word $COMP_WORDS[$word_index]

        if set --query literal_transitions_inputs[$state] && test -n $literal_transitions_inputs[$state]
            set inputs (string split ' ' $literal_transitions_inputs[$state])
            set tos (string split ' ' $literal_transitions_tos[$state])

            set literal_id (contains --index -- "$word" $literals)
            if test -n "$literal_id"
                set index (contains --index -- "$literal_id" $inputs)
                set state $tos[$index]
                set word_index (math $word_index + 1)
                continue
            end
        end
"#,
        starting_state = dfa.starting_state + ARRAY_START
    )?;

    if needs_subwords_code {
        write!(
            buffer,
            r#"
        if set --query subword_transitions_ids[$state] && test -n $subword_transitions_ids[$state]
            set subword_ids (string split ' ' $subword_transitions_ids[$state])
            set tos (string split ' ' $subword_transitions_tos[$state])

            set subword_matched 0
            for subword_id in $subword_ids
                set --global subword_descrs
                set --global subword_descr_literal_ids
                set --global subword_descr_ids
                set --global subword_literal_transitions_inputs
                set --global subword_command_transitions
                set --global subword_star_transitions_from
                set --global subword_star_transitions_to
                if _{command}_subword_$subword_id matches "$word"
                    set subword_matched 1
                    set state $tos[$subword_id]
                    set word_index (math $word_index + 1)
                    break
                end
            end
            if test $subword_matched -ne 0
                continue
            end
        end
"#
        )?;
    }

    if needs_top_level_commands_code {
        write!(
            buffer,
            r#"
        if set --query command_transitions[$state] && test -n $command_transitions[$state]
            set state_transitions (string split ' ' $command_transitions[$state])
            set command_matched 0
            set matched 0
            for cmd_to in $state_transitions
                set fields (string split ',' $cmd_to)
                set cmd_id $fields[1]
                set to $fields[2]
                set function_name _{command}_cmd_$cmd_id
                set candidates ($function_name "" "")
                set i 1
                while test $i -le (count $candidates)
                    set candidate_description (string split --max 1 -- "	" $candidates[$i])
                    set candidates[$i] $candidate_description[1]
                    set i (math $i + 1)
                end
                set indexes (
                    set i 1
                    while test $i -le (count $candidates)
                        printf '%s %s %s\n' $i (string length -- $candidates[$i]) $candidates[$i]
                        set i (math $i + 1)
                    end | sort -nrk2,2 -rk3 | string split -f1 ' '
                )
                set decreasing_length (for i in $indexes; echo $candidates[$i]; end)

                for candidate in $decreasing_length
                    if test $candidate = $word
                        set state $to
                        set word_index (math $word_index + 1)
                        set command_matched 1
                        break
                    end
                end
                if test $command_matched -ne 0
                    break
                end

                if test (math $word_index + 1) = $COMP_CWORD
                    set command_matched 1
                    set matched 1
                    break
                end
            end
            if test $matched -ne 0
                break
            end
            if test $command_matched -ne 0
                continue
            end
        end
"#
        )?;
    }

    if needs_top_level_star_code {
        write!(
            buffer,
            r#"
        set index (contains --index -- "$state" $star_transitions_from)
        if test -n "$index"
            set state $star_transitions_to[$index]
            set word_index (math $word_index + 1)
            continue
        end
"#
        )?;
    }

    write!(
        buffer,
        r#"
        return 1
    end
"#
    )?;

    writeln!(buffer)?;

    // ///////////////////////////// Completion ///////////////////////////////////

    let max_fallback_level = lookups.completion_transitions.max_fallback_level;

    write_completion_tables(buffer, &lookups.completion_transitions, None)?;

    if needs_subwords_code {
        for (level, transitions) in dfa
            .get_completion_subwords(id_from_dfa, max_fallback_level)
            .iter()
            .enumerate()
        {
            let froms_initializer = transitions
                .keys()
                .map(|from_state| format!("{}", from_state + ARRAY_START))
                .join(" ");
            writeln!(
                buffer,
                r#"    set subword_froms_level_{level} {froms_initializer}"#
            )?;

            let subwords_initializer = transitions
                .values()
                .map(|state_subwords| {
                    let cell = state_subwords
                        .iter()
                        .map(|literal_id| format!("{}", literal_id))
                        .join(" ");
                    format!(r#""{}""#, cell)
                })
                .join(" ");
            writeln!(
                buffer,
                r#"    set subwords_level_{level} {subwords_initializer}"#
            )?;
        }
    }

    write!(
        buffer,
        r#"
    set fallback_level 0
    while test $fallback_level -le {max_fallback_level}
        set candidates
        set froms_name literal_froms_level_$fallback_level
        set froms $$froms_name
        set index (contains --index -- "$state" $froms)
        if test -n "$index"
            set level_inputs_name literal_inputs_level_$fallback_level
            set state_inputs (string split ' ' $$level_inputs_name[1][$index])
            for literal_id in $state_inputs
                set descr_index (contains --index -- "$literal_id" $descr_literal_ids)
                if test -n "$descr_index"
                    set --append candidates (printf '%s\t%s\n' $literals[$literal_id] $descrs[$descr_ids[$descr_index]])
                else
                    set --append candidates (printf '%s\n' $literals[$literal_id])
                end
            end
        end
"#
    )?;

    if needs_subwords_code {
        write!(
            buffer,
            r#"
        set subwords_name subword_froms_level_$fallback_level
        set subwords $$subwords_name
        set index (contains --index -- "$state" $subwords)
        if test -n "$index"
            set subwords_name subwords_level_$fallback_level
            set state_subwords $$subwords_name[1][$index]
            set subwords (string split ' ' $state_subwords)
            for id in $subwords
                set --global subword_descrs
                set --global subword_descr_literal_ids
                set --global subword_descr_ids
                set --global subword_literal_transitions_inputs
                set --global subword_command_transitions
                set --global subword_star_transitions_from
                set --global subword_star_transitions_to
                set function_name _{command}_subword_$id
                set --append candidates ($function_name complete "$COMP_WORDS[$COMP_CWORD]")
            end
        end
"#
        )?;
    }

    if needs_top_level_commands_code {
        write!(
            buffer,
            r#"
        set commands_name command_froms_level_$fallback_level
        set commands $$commands_name
        set index (contains --index -- "$state" $commands)
        if test -n "$index"
            set commands_name commands_level_$fallback_level
            set commands (string split ' ' $$commands_name)
            set function_id $commands[$index]
            set function_name _{command}_cmd_$function_id
            set --append candidates ($function_name "$COMP_WORDS[$COMP_CWORD]" "")
        end
"#
        )?;
    }

    writeln!(
        buffer,
        r#"
        printf '%s\n' $candidates | {MATCH_FN_NAME} $COMP_WORDS[$word_index] && return 0
        set fallback_level (math $fallback_level + 1)
    end
end
"#
    )?;

    writeln!(buffer, r#"complete --erase {command}"#)?;
    writeln!(
        buffer,
        r#"complete --command {command} --no-files --arguments "(_{command})""#
    )?;
    Ok(())
}
