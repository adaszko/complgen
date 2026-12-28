use std::cell::RefCell;
use std::collections::BTreeMap;
use std::io::Write;
use std::rc::Rc;

use crate::LiteralId;
use crate::Result;
use crate::dfa::DFA;
use crate::intern::{Interner, StrId};
use crate::signature;
use crate::tables::CompletionTransitions;
use crate::tables::{LookupTables, MatchTransitions, get_lookup_tables};
use hashbrown::HashMap;
use indexmap::IndexSet;
use itertools::Itertools;

// Array indexes in ZSH start from 1 (!)
// `for i in {{1..$#array}}; do ...; done` loops do not behave well if array is empty!  Prefer i++ loops instead.
// Zsh uses *dynamic* scoping for local variables, even if declared with 'local', hence 'declare' is used as slightly less misleading (!)
// Under Zsh, by default, candidates filtering is performed implicitly by compadd (!)

pub const ARRAY_START: u32 = 1;

fn make_string_constant(s: &str) -> String {
    format!(
        r#""{}""#,
        s.replace('\\', "\\\\")
            .replace('\"', "\\\"")
            .replace('`', "\\`")
            .replace('$', "\\$")
    )
}

fn write_compadd_hook_fn<W: Write>(buffer: &mut W) -> Result<()> {
    writeln!(
        buffer,
        r#"compadd_hook () {{
    declare is_filter_array=false
    declare output_array=""
    while getopts "12aACDdEefFiIJ:klM:nO:o:p:P:QqrRs:S:UW:Xx" opt; do
        case "$opt" in
            D) is_filter_array=true;;
            O) output_array=$OPTARG;;
        esac
    done
    if [[ "$is_filter_array" == true || "$output_array" != "" ]]; then
        compadd_original "$@"
        return $?
    fi
    declare -a matches=()
    builtin compadd -U -O matches "$@"
    compadd_hook_matches+=("${{matches[@]}}")
    if [[ $compadd_hook_swallow == true ]]; then
        return 0
    fi
    compadd_original "$@"
}}
"#
    )?;
    Ok(())
}

fn write_subword_fn<W: Write>(
    buffer: &mut W,
    command: &str,
    needs_commands_code: bool,
    needs_compadds_code: bool,
    needs_star_code: bool,
) -> Result<()> {
    write!(
        buffer,
        r#"_{command}_subword () {{
    declare mode=$1
    declare word=$2
"#
    )?;

    write!(
        buffer,
        r#"
    declare subword_state=1
    declare char_index=0
    declare matched=0
    while true; do
        if [[ $char_index -ge ${{#word}} ]]; then
            matched=1
            break
        fi

        declare subword=${{word:$char_index}}

        if [[ -v "subword_literal_transitions[$subword_state]" ]]; then
            eval "declare -A state_transitions=${{subword_literal_transitions[$subword_state]}}"

            for ((literal_id = 1; literal_id <= $#subword_literals; literal_id++)); do
                declare literal=${{subword_literals[$literal_id]}}
                if [[ $subword == $literal && -v "state_transitions[$literal_id]" ]]; then
                    subword_state=${{state_transitions[$literal_id]}}
                    char_index=$((char_index + ${{#literal}}))
                    continue 2
                fi
                if [[ $literal == $subword* ]]; then
                    break 2
                fi
                if [[ $subword == $literal* && -v "state_transitions[$literal_id]" ]]; then
                    subword_state=${{state_transitions[$literal_id]}}
                    char_index=$((char_index + ${{#literal}}))
                    continue 2
                fi
            done
        fi"#
    )?;

    if needs_compadds_code {
        write!(
            buffer,
            r#"
        if [[ -v "subword_compadd_transitions[$subword_state]" ]]; then
            eval "local -A state_commands=${{subword_compadd_transitions[$subword_state]}}"
            for cmd_id in "${{(k)state_commands}}"; do
                declare -a compadd_hook_matches=()
                declare compadd_original_type=${{${{(z)$(type -w compadd)}}[2]}}
                if [[ "$compadd_original_type" == builtin ]]; then
                    function compadd_original () {{
                        builtin compadd "$@"
                    }}
                else
                    functions -c compadd compadd_original
                fi
                functions -c compadd_hook compadd
                local matched_prefix="${{word:0:$char_index}}"
                IPREFIX="$matched_prefix" PREFIX="$subword" compadd_hook_swallow=true _{command}_cmd_${{cmd_id}}
                if [[ "$compadd_original_type" == builtin ]]; then
                    unfunction compadd
                else
                    functions -c compadd_original compadd
                    unfunction compadd_original
                fi

                if [[ ${{#compadd_hook_matches[@]}} -gt 0 ]]; then
                    indexes=($(
                        for ((i = 1; i <= $#compadd_hook_matches; i++)); do
                            printf '%s %s %s\n' $i "${{#compadd_hook_matches[i]}}" "${{compadd_hook_matches[i]}}"
                        done | sort -nrk2,2 -rk3 | cut -f1 -d' '
                    ))
                    decreasing_length=()
                    for i in "${{indexes[@]}}"; do
                        decreasing_length+=("${{compadd_hook_matches[i]}}")
                    done

                    for candidate in "${{decreasing_length[@]}}"; do
                        if [[ $candidate == $subword ]]; then
                            match_len=${{#candidate}}
                            char_index=$((char_index + match_len))
                            subword_state=${{state_commands[$cmd_id]}}
                            continue 3
                        fi

                        if [[ $candidate == $subword* ]]; then
                            break 3
                        fi

                        if [[ $subword == $candidate* ]]; then
                            match_len=${{#candidate}}
                            char_index=$((char_index + match_len))
                            subword_state=${{state_commands[$cmd_id]}}
                            continue 3
                        fi
                    done
                fi
            done
        fi
"#
        )?;
    }

    if needs_commands_code {
        write!(
            buffer,
            r#"
        if [[ -v "subword_command_transitions[$subword_state]" ]]; then
            eval "local -A state_commands=${{subword_command_transitions[$subword_state]}}"
            for cmd_id in "${{(k)state_commands}}"; do
                local matched_prefix="${{word:0:$char_index}}"
                declare output=$(IPREFIX="$matched_prefix" PREFIX="$completed_prefix" _{command}_cmd_${{cmd_id}})
                declare -a candidates=("${{(@f)output}}")
                for ((i = 1; i <= ${{#candidates[@]}}; i++)); do
                    line=${{candidates[$i]}}
                    declare parts=(${{(@s:	:)line}})
                    candidates[$i]=${{parts[1]}}
                done

                if [[ ${{#candidates[@]}} -gt 0 ]]; then
                    indexes=($(
                        for ((i = 1; i <= $#candidates; i++)); do
                            printf '%s %s %s\n' $i "${{#candidates[i]}}" "${{candidates[i]}}"
                        done | sort -nrk2,2 -rk3 | cut -f1 -d' '
                    ))
                    decreasing_length=()
                    for i in "${{indexes[@]}}"; do
                        decreasing_length+=("${{candidates[i]}}")
                    done

                    for candidate in "${{decreasing_length[@]}}"; do
                        if [[ $candidate == $subword ]]; then
                            match_len=${{#candidate}}
                            char_index=$((char_index + match_len))
                            subword_state=${{state_commands[$cmd_id]}}
                            continue 3
                        fi

                        if [[ $candidate == $subword* ]]; then
                            break 3
                        fi

                        if [[ $subword == $candidate* ]]; then
                            match_len=${{#candidate}}
                            char_index=$((char_index + match_len))
                            subword_state=${{state_commands[$cmd_id]}}
                            continue 3
                        fi
                    done
                fi
            done
        fi
"#
        )?;
    }

    if needs_star_code {
        write!(
            buffer,
            r#"
        if [[ -v "subword_star_transitions[$subword_state]" ]]; then
            matched=1
            break
        fi
"#
        )?;
    }

    write!(
        buffer,
        r#"
        break
    done

    if [[ $mode = matches ]]; then
        return $((1 - matched))
    fi
"#
    )?;

    // /////////////// Completion /////////////////////////

    write!(
        buffer,
        r#"
    declare matched_prefix="${{word:0:$char_index}}"
    declare completed_prefix="${{word:$char_index}}"

    subword_completions_no_description_trailing_space=()
    subword_completions_trailing_space=()
    subword_completions_no_trailing_space=()
    subword_suffixes_trailing_space=()
    subword_suffixes_no_trailing_space=()
    subword_descriptions_trailing_space=()
    subword_descriptions_no_trailing_space=()"#
    )?;

    if needs_compadds_code {
        write!(
            buffer,
            r#"
    compadd_matches_count=0"#
        )?;
    }

    write!(
        buffer,
        r#"
    for (( subword_fallback_level=0; subword_fallback_level <= subword_max_fallback_level; subword_fallback_level++ )); do
        declare literal_transitions_name=subword_literal_transitions_level_${{subword_fallback_level}}
        eval "declare initializer=\${{${{literal_transitions_name}}[$subword_state]}}"
        eval "declare -a transitions=($initializer)"
        for literal_id in "${{transitions[@]}}"; do
            declare literal=${{subword_literals[$literal_id]}}
            if [[ $literal = "${{completed_prefix}}"* ]]; then
                declare completion="$matched_prefix$literal"
                if [[ -v "subword_descr_id_from_literal_id[$literal_id]" ]]; then
                    declare descr_id=$subword_descr_id_from_literal_id[$literal_id]
                    subword_completions_no_trailing_space+=("${{completion}}")
                    subword_suffixes_no_trailing_space+=("${{completion}}")
                    subword_descriptions_no_trailing_space+=("${{subword_descriptions[$descr_id]}}")
                else
                    subword_completions_no_trailing_space+=("${{completion}}")
                    subword_suffixes_no_trailing_space+=("${{literal}}")
                    subword_descriptions_no_trailing_space+=('')
                fi
            fi
        done"#
    )?;

    if needs_commands_code {
        write!(
            buffer,
            r#"
        declare commands_name=subword_commands_level_${{subword_fallback_level}}
        eval "declare initializer=\${{${{commands_name}}[$subword_state]}}"
        eval "declare -a transitions=($initializer)"
        for cmd_id in "${{transitions[@]}}"; do
            declare candidates=()
            declare output=$(IPREFIX="$matched_prefix" PREFIX="$completed_prefix" _{command}_cmd_${{cmd_id}})
            declare -a command_completions=("${{(@f)output}}")
            for line in ${{command_completions[@]}}; do
                if [[ $line = "${{completed_prefix}}"* ]]; then
                    declare parts=(${{(@s:	:)line}})
                    if [[ -v "parts[2]" ]]; then
                        declare completion=$matched_prefix${{parts[1]}}
                        subword_completions_trailing_space+=("${{completion}}")
                        subword_suffixes_trailing_space+=("${{parts[1]}}")
                        subword_descriptions_trailing_space+=("${{parts[2]}}")
                    else
                        line="$matched_prefix$line"
                        subword_completions_no_description_trailing_space+=("$line")
                    fi
                fi
            done
        done"#
        )?;
    }

    if needs_compadds_code {
        write!(
            buffer,
            r#"
        declare compadd_commands_name=subword_compadd_commands_level_${{subword_fallback_level}}
        eval "declare initializer=\${{${{compadd_commands_name}}[$subword_state]}}"
        eval "declare -a transitions=($initializer)"
        declare compadd_original_type=${{${{(z)$(type -w compadd)}}[2]}}
        if [[ "$compadd_original_type" == builtin ]]; then
            function compadd_original () {{
                builtin compadd "$@"
            }}
        else
            functions -c compadd compadd_original
        fi
        functions -c compadd_hook compadd
        for cmd_id in "${{transitions[@]}}"; do
            declare -a compadd_hook_matches=()
            IPREFIX="$matched_prefix" PREFIX="$completed_prefix" _{command}_cmd_${{cmd_id}}
            (( compadd_matches_count += ${{#compadd_hook_matches}} ))
        done
        if [[ "$compadd_original_type" == builtin ]]; then
            unfunction compadd
        else
            functions -c compadd_original compadd
            unfunction compadd_original
        fi
"#
        )?;

        write!(
            buffer,
            r#"
        if [[ $compadd_matches_count -gt 0 ]]; then
            break
        fi"#
        )?;
    }

    write!(
        buffer,
        r#"
        if [[ ${{#subword_completions_no_description_trailing_space}} -gt 0 || ${{#subword_completions_trailing_space}} -gt 0 || ${{#subword_completions_no_trailing_space}} -gt 0 ]]; then
            break
        fi
    done
    return 0
}}
"#
    )?;

    writeln!(buffer)?;

    Ok(())
}

fn write_match_transitions<W: Write>(
    buffer: &mut W,
    tables: &MatchTransitions,
    prefix: &str,
) -> Result<()> {
    writeln!(buffer, r#"    declare -A {prefix}literal_transitions=()"#)?;
    for (state, state_transitions) in &tables.literal {
        let transitions = state_transitions
            .iter()
            .map(|(input, to)| format!("[{input}]={}", to + ARRAY_START))
            .join(" ");
        writeln!(
            buffer,
            r#"    {prefix}literal_transitions[{}]="({transitions})""#,
            state + ARRAY_START
        )?;
    }

    if let Some(command_transitions) = &tables.command {
        writeln!(buffer, r#"    declare -A {prefix}command_transitions=()"#)?;
        for (state, state_transitions) in command_transitions {
            let transitions = state_transitions
                .iter()
                .map(|(cmd_id, to)| format!("[{cmd_id}]={}", to + ARRAY_START))
                .join(" ");
            writeln!(
                buffer,
                r#"    {prefix}command_transitions[{}]="({transitions})""#,
                state + ARRAY_START
            )?;
        }
    }

    if let Some(compadd_transitions) = &tables.compadd {
        writeln!(buffer, r#"    declare -A {prefix}compadd_transitions=()"#)?;
        for (state, state_transitions) in compadd_transitions {
            let transitions = state_transitions
                .iter()
                .map(|(cmd_id, to)| format!("[{cmd_id}]={}", to + ARRAY_START))
                .join(" ");
            writeln!(
                buffer,
                r#"    {prefix}compadd_transitions[{}]="({transitions})""#,
                state + ARRAY_START
            )?;
        }
    }

    if let Some(star_transitions) = &tables.star {
        let transitions = star_transitions
            .iter()
            .map(|(from, to)| format!("[{}]={}", from + ARRAY_START, to + ARRAY_START))
            .join(" ");
        writeln!(
            buffer,
            r#"    declare -A {prefix}star_transitions=({transitions})"#
        )?;
    }

    Ok(())
}

fn write_literals<W: Write>(
    buffer: &mut W,
    all_literals: &[(LiteralId, StrId, StrId)],
    prefix: &str,
    interner: Rc<RefCell<Interner>>,
) -> Result<()> {
    let interner = interner.borrow();
    let literals = all_literals
        .iter()
        .map(|(_, literal, _)| make_string_constant(interner.lookup(*literal)))
        .join(" ");
    writeln!(buffer, r#"    declare -a {prefix}literals=({literals})"#)?;

    let descriptions: IndexSet<StrId> = all_literals
        .iter()
        .map(|(_, _, descr)| *descr)
        .filter(|d| *d != StrId::EMPTY)
        .collect();
    writeln!(buffer, r#"    declare -A {prefix}descriptions=()"#)?;
    for descr in &descriptions {
        if *descr == StrId::EMPTY {
            continue;
        }
        let id = descriptions.get_index_of(descr).unwrap();
        writeln!(
            buffer,
            r#"    {prefix}descriptions[{id}]={}"#,
            make_string_constant(interner.lookup(*descr))
        )?;
    }

    let descr_id_from_literal_id: BTreeMap<usize, usize> = all_literals
        .iter()
        .filter_map(|(id, _, description)| {
            descriptions
                .get_index_of(description)
                .map(|d| (*id as usize, d))
        })
        .collect();
    let initializer = descr_id_from_literal_id
        .iter()
        .map(|(literal_id, descr_id)| format!("[{literal_id}]={descr_id}"))
        .join(" ");
    writeln!(
        buffer,
        r#"    declare -A {prefix}descr_id_from_literal_id=({initializer})"#
    )?;

    Ok(())
}

fn write_completion_tables<W: Write>(
    buffer: &mut W,
    lookups: &CompletionTransitions,
    prefix: &str,
) -> Result<()> {
    for (level, transitions) in lookups.literal.iter().enumerate() {
        let initializer = transitions
            .iter()
            .map(|(from_state, literal_ids)| {
                format!(
                    r#"[{from_state_zsh}]="{}""#,
                    literal_ids.iter().join(" "),
                    from_state_zsh = from_state + ARRAY_START,
                )
            })
            .join(" ");
        writeln!(
            buffer,
            r#"    declare -A {prefix}literal_transitions_level_{level}=({initializer})"#
        )?;
    }

    if let Some(command_transitions) = &lookups.command {
        for (level, transitions) in command_transitions.iter().enumerate() {
            let initializer = transitions
                .iter()
                .map(|(from_state, command_ids)| {
                    format!(
                        r#"[{from_state_zsh}]="{}""#,
                        command_ids.iter().join(" "),
                        from_state_zsh = from_state + ARRAY_START
                    )
                })
                .join(" ");
            writeln!(
                buffer,
                r#"    declare -A {prefix}commands_level_{level}=({initializer})"#
            )?;
        }
    }

    if let Some(compadd_transitions) = &lookups.compadd {
        for (level, transitions) in compadd_transitions.iter().enumerate() {
            let initializer = transitions
                .iter()
                .map(|(from_state, command_ids)| {
                    format!(
                        r#"[{from_state_zsh}]="{}""#,
                        command_ids.iter().join(" "),
                        from_state_zsh = from_state + ARRAY_START
                    )
                })
                .join(" ");
            writeln!(
                buffer,
                r#"    declare -A {prefix}compadd_commands_level_{level}=({initializer})"#
            )?;
        }
    }

    writeln!(
        buffer,
        r#"    declare {prefix}max_fallback_level={}"#,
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
    writeln!(buffer, r#"_{command}_subword_{id} () {{"#)?;
    write_literals(buffer, &lookups.all_literals, "subword_", interner)?;
    write_match_transitions(buffer, &lookups.match_transitions, "subword_")?;
    write_completion_tables(buffer, &lookups.completion_transitions, "subword_")?;
    writeln!(buffer, r#"    _{command}_subword "$@""#)?;
    writeln!(buffer, r#"}}"#)?;
    Ok(())
}

fn write_subword_shape_fn<W: Write>(
    buffer: &mut W,
    command: &str,
    shape_id: usize,
    lookups: &LookupTables,
) -> Result<()> {
    writeln!(buffer, r#"_{command}_subword_shape_{shape_id} () {{"#)?;
    write_match_transitions(buffer, &lookups.match_transitions, "subword_")?;
    write_completion_tables(buffer, &lookups.completion_transitions, "subword_")?;
    writeln!(buffer, r#"    _{command}_subword "$@""#)?;
    writeln!(buffer, r#"}}"#)?;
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
    writeln!(buffer, r#"_{command}_subword_{id} () {{"#)?;
    write_literals(buffer, &lookups.all_literals, "subword_", interner)?;
    writeln!(buffer, r#"    _{command}_subword_shape_{shape_id} "$@""#)?;
    writeln!(buffer, r#"}}"#)?;
    Ok(())
}

pub fn write_completion_script<W: Write>(buffer: &mut W, command: &str, dfa: &DFA) -> Result<()> {
    let needs_subwords_code = dfa.needs_subwords_code();
    let needs_top_level_commands_code = dfa.needs_top_level_commands_code();
    let needs_subword_commands_code = dfa.needs_subword_commands_code();
    let needs_top_level_compadds_code = dfa.needs_top_level_compadds_code();
    let needs_subword_compadds_code = dfa.needs_subword_compadds_code();
    let needs_top_level_star_code = dfa.needs_top_level_star_code();
    let needs_subword_star_code = dfa.needs_subword_star_code();

    writeln!(
        buffer,
        r#"#compdef {command}
"#
    )?;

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
                r#"_{command}_cmd_{id} () {{
    {cmd}
}}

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
                    needs_subword_compadds_code,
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

    if needs_top_level_compadds_code || needs_subword_compadds_code {
        write_compadd_hook_fn(buffer)?;
    }

    if needs_subwords_code {
        write_subword_fn(
            buffer,
            command,
            needs_subword_commands_code,
            needs_subword_compadds_code,
            needs_subword_star_code,
        )?;
    }

    writeln!(buffer, r#"_{command} () {{"#)?;

    let lookups = get_lookup_tables(
        dfa,
        &id_from_cmd,
        ARRAY_START as usize,
        needs_top_level_commands_code,
        needs_top_level_compadds_code,
        needs_top_level_star_code,
    );
    write_literals(buffer, &lookups.all_literals, "", Rc::clone(&dfa.interner))?;
    write_match_transitions(buffer, &lookups.match_transitions, "")?;

    if needs_subwords_code {
        writeln!(buffer, r#"    declare -A subword_transitions=()"#)?;
        for state in dfa.get_all_states() {
            let subword_transitions = dfa.get_subword_transitions_from(state);
            if subword_transitions.is_empty() {
                continue;
            }
            let state_transitions = subword_transitions
                .into_iter()
                .map(|(dfa, to)| {
                    format!("[{}]={}", id_from_dfa.get(&dfa).unwrap(), to + ARRAY_START)
                })
                .join(" ");
            writeln!(
                buffer,
                r#"    subword_transitions[{}]="({state_transitions})""#,
                state + ARRAY_START
            )?;
        }
    }

    write!(
        buffer,
        r#"
    declare state={starting_state}
    declare word_index=2
    while [[ $word_index -lt $CURRENT ]]; do
        declare word=${{words[$word_index]}}

        if [[ -v "literal_transitions[$state]" ]]; then
            eval "declare -A state_transitions=${{literal_transitions[$state]}}"

            for ((literal_id = 1; literal_id <= $#literals; literal_id++)); do
                if [[ ${{literals[$literal_id]}} = "$word" ]]; then
                    if [[ -v "state_transitions[$literal_id]" ]]; then
                        state=${{state_transitions[$literal_id]}}
                        word_index=$((word_index + 1))
                        continue 2
                    fi
                fi
            done
        fi
"#,
        starting_state = dfa.starting_state + ARRAY_START
    )?;

    if needs_subwords_code {
        write!(
            buffer,
            r#"
        if [[ -v "subword_transitions[$state]" ]]; then
            eval "declare -A state_transitions=${{subword_transitions[$state]}}"

            for subword_id in ${{(k)state_transitions}}; do
                if _{command}_subword_"${{subword_id}}" matches "$word"; then
                    state=${{state_transitions[$subword_id]}}
                    word_index=$((word_index + 1))
                    continue 2
                fi
            done
        fi
"#
        )?;
    }

    if needs_top_level_commands_code {
        write!(
            buffer,
            r#"
        if [[ -v "command_transitions[$state]" ]]; then
            eval "local -A state_commands=${{command_transitions[$state]}}"
            for cmd_id in "${{(k)state_commands}}"; do
                declare output=$(CURRENT=$word_index PREFIX="$word" _{command}_cmd_${{cmd_id}})
                declare -a candidates=("${{(@f)output}}")
                for ((i = 1; i <= ${{#candidates[@]}}; i++)); do
                    line=${{candidates[$i]}}
                    declare parts=(${{(@s:	:)line}})
                    candidates[$i]=${{parts[1]}}
                done

                if [[ ${{#candidates[@]}} -gt 0 ]]; then
                    indexes=($(
                        for ((i = 1; i <= $#candidates; i++)); do
                            printf '%s %s %s\n' $i "${{#candidates[i]}}" "${{candidates[i]}}"
                        done | sort -nrk2,2 -rk3 | cut -f1 -d' '
                    ))
                    decreasing_length=()
                    for i in "${{indexes[@]}}"; do
                        decreasing_length+=("${{candidates[i]}}")
                    done

                    for candidate in "${{decreasing_length[@]}}"; do
                        if [[ $candidate == $word ]]; then
                            state=${{state_commands[$cmd_id]}}
                            word_index=$((word_index + 1))
                            continue 3
                        fi
                    done

                    if [[ $(($word_index + 1)) == $CURRENT ]]; then
                        break 3
                    fi
                fi
            done
        fi
"#
        )?;
    }

    if needs_top_level_compadds_code {
        write!(
            buffer,
            r#"
        if [[ -v "compadd_transitions[$state]" ]]; then
            eval "local -A state_commands=${{compadd_transitions[$state]}}"
            for cmd_id in "${{(k)state_commands}}"; do
                declare -a compadd_hook_matches=()
                declare compadd_original_type=${{${{(z)$(type -w compadd)}}[2]}}
                if [[ "$compadd_original_type" == builtin ]]; then
                    function compadd_original () {{
                        builtin compadd "$@"
                    }}
                else
                    functions -c compadd compadd_original
                fi
                functions -c compadd_hook compadd
                CURRENT=$word_index PREFIX="$word" compadd_hook_swallow=true _{command}_cmd_${{cmd_id}}
                if [[ "$compadd_original_type" == builtin ]]; then
                    unfunction compadd
                else
                    functions -c compadd_original compadd
                    unfunction compadd_original
                fi

                if [[ ${{#compadd_hook_matches[@]}} -gt 0 ]]; then
                    indexes=($(
                        for ((i = 1; i <= $#compadd_hook_matches; i++)); do
                            printf '%s %s %s\n' $i "${{#compadd_hook_matches[i]}}" "${{compadd_hook_matches[i]}}"
                        done | sort -nrk2,2 -rk3 | cut -f1 -d' '
                    ))
                    decreasing_length=()
                    for i in "${{indexes[@]}}"; do
                        decreasing_length+=("${{compadd_hook_matches[i]}}")
                    done

                    for candidate in "${{decreasing_length[@]}}"; do
                        if [[ $candidate == $word ]]; then
                            state=${{state_commands[$cmd_id]}}
                            word_index=$((word_index + 1))
                            continue 3
                        fi
                    done

                    if [[ $(($word_index + 1)) == $CURRENT ]]; then
                        break 3
                    fi
                fi
            done
        fi
"#
        )?;
    }

    if needs_top_level_star_code {
        writeln!(
            buffer,
            r#"
        if [[ -v "star_transitions[$state]" ]]; then
            state=${{star_transitions[$state]}}
            word_index=$((word_index + 1))
            continue
        fi
"#
        )?;
    }

    writeln!(
        buffer,
        r#"
        return 1
    done
"#
    )?;

    // ///////////////////////////// Completion ///////////////////////////////////

    write_completion_tables(buffer, &lookups.completion_transitions, "")?;

    if needs_subwords_code {
        for (level, transitions) in dfa
            .get_completion_subwords(
                id_from_dfa,
                lookups.completion_transitions.max_fallback_level,
            )
            .iter()
            .enumerate()
        {
            let initializer = transitions
                .iter()
                .map(|(from_state, subword_ids)| {
                    format!(
                        r#"[{from_state_zsh}]="{}""#,
                        subword_ids.iter().join(" "),
                        from_state_zsh = from_state + ARRAY_START
                    )
                })
                .join(" ");
            writeln!(
                buffer,
                r#"    declare -A subword_transitions_level_{level}=({initializer})"#
            )?;
        }
    }

    write!(
        buffer,
        r#"
    for (( fallback_level=0; fallback_level <= max_fallback_level; fallback_level++ )); do
        completions_no_description_trailing_space=()
        completions_no_description_no_trailing_space=()
        completions_trailing_space=()
        suffixes_trailing_space=()
        descriptions_trailing_space=()
        completions_no_trailing_space=()
        suffixes_no_trailing_space=()
        descriptions_no_trailing_space=()
        matches=()"#,
    )?;

    if needs_top_level_compadds_code {
        write!(
            buffer,
            r#"
        compadd_matches_count=0"#
        )?;
    }

    write!(
        buffer,
        r#"
        declare literal_transitions_name=literal_transitions_level_${{fallback_level}}
        eval "declare initializer=\${{${{literal_transitions_name}}[$state]}}"
        eval "declare -a transitions=($initializer)"
        for literal_id in "${{transitions[@]}}"; do
            if [[ -v "descr_id_from_literal_id[$literal_id]" ]]; then
                declare descr_id=$descr_id_from_literal_id[$literal_id]
                completions_trailing_space+=("${{literals[$literal_id]}}")
                suffixes_trailing_space+=("${{literals[$literal_id]}}")
                descriptions_trailing_space+=("${{descriptions[$descr_id]}}")
            else
                completions_no_description_trailing_space+=("${{literals[$literal_id]}}")
            fi
        done"#
    )?;

    if needs_subwords_code {
        write!(
            buffer,
            r#"
        declare subword_transitions_name=subword_transitions_level_${{fallback_level}}
        eval "declare initializer=\${{${{subword_transitions_name}}[$state]}}"
        eval "declare -a transitions=($initializer)"
        for subword_id in "${{transitions[@]}}"; do
            _{command}_subword_${{subword_id}} complete "${{words[$CURRENT]}}"
            completions_no_description_trailing_space+=("${{subword_completions_no_description_trailing_space[@]}}")
            completions_trailing_space+=("${{subword_completions_trailing_space[@]}}")
            completions_no_trailing_space+=("${{subword_completions_no_trailing_space[@]}}")
            suffixes_no_trailing_space+=("${{subword_suffixes_no_trailing_space[@]}}")
            suffixes_trailing_space+=("${{subword_suffixes_trailing_space[@]}}")
            descriptions_trailing_space+=("${{subword_descriptions_trailing_space[@]}}")
            descriptions_no_trailing_space+=("${{subword_descriptions_no_trailing_space[@]}}")
        done"#
        )?;
    }

    if needs_top_level_commands_code {
        write!(
            buffer,
            r#"
        declare commands_name=commands_level_${{fallback_level}}
        eval "declare initializer=\${{${{commands_name}}[$state]}}"
        eval "declare -a transitions=($initializer)"
        for cmd_id in "${{transitions[@]}}"; do
            declare output=$(PREFIX="${{words[$CURRENT]}}" _{command}_cmd_${{cmd_id}})
            declare -a command_completions=("${{(@f)output}}")
            for line in ${{command_completions[@]}}; do
                declare parts=(${{(@s:	:)line}})
                if [[ -v "parts[2]" ]]; then
                    completions_trailing_space+=("${{parts[1]}}")
                    suffixes_trailing_space+=("${{parts[1]}}")
                    descriptions_trailing_space+=("${{parts[2]}}")
                else
                    completions_no_description_trailing_space+=("${{parts[1]}}")
                fi
            done
        done"#
        )?;
    }

    if needs_top_level_compadds_code {
        write!(
            buffer,
            r#"
        declare compadd_commands_name=compadd_commands_level_${{fallback_level}}
        eval "declare initializer=\${{${{compadd_commands_name}}[$state]}}"
        eval "declare -a transitions=($initializer)"
        declare compadd_original_type=${{${{(z)$(type -w compadd)}}[2]}}
        if [[ "$compadd_original_type" == builtin ]]; then
            function compadd_original () {{
                builtin compadd "$@"
            }}
        else
            functions -c compadd compadd_original
        fi
        functions -c compadd_hook compadd
        for cmd_id in "${{transitions[@]}}"; do
            declare -a compadd_hook_matches=()
            _{command}_cmd_${{cmd_id}}
            (( compadd_matches_count += ${{#compadd_hook_matches}} ))
        done
        if [[ "$compadd_original_type" == builtin ]]; then
            unfunction compadd
        else
            functions -c compadd_original compadd
            unfunction compadd_original
        fi
"#
        )?;
    }

    write!(
        buffer,
        r#"
        declare maxlen=0
        for suffix in ${{suffixes_trailing_space[@]}}; do
            if [[ ${{#suffix}} -gt $maxlen ]]; then
                maxlen=${{#suffix}}
            fi
        done
        for suffix in ${{suffixes_no_trailing_space[@]}}; do
            if [[ ${{#suffix}} -gt $maxlen ]]; then
                maxlen=${{#suffix}}
            fi
        done

        for ((i = 1; i <= $#suffixes_trailing_space; i++)); do
            if [[ -z ${{descriptions_trailing_space[$i]}} ]]; then
                descriptions_trailing_space[$i]="${{(r($maxlen)( ))${{suffixes_trailing_space[$i]}}}}"
            else
                descriptions_trailing_space[$i]="${{(r($maxlen)( ))${{suffixes_trailing_space[$i]}}}} -- ${{descriptions_trailing_space[$i]}}"
            fi
        done

        for ((i = 1; i <= $#suffixes_no_trailing_space; i++)); do
            if [[ -z ${{descriptions_no_trailing_space[$i]}} ]]; then
                descriptions_no_trailing_space[$i]="${{(r($maxlen)( ))${{suffixes_no_trailing_space[$i]}}}}"
            else
                descriptions_no_trailing_space[$i]="${{(r($maxlen)( ))${{suffixes_no_trailing_space[$i]}}}} -- ${{descriptions_no_trailing_space[$i]}}"
            fi
        done

        compadd -O m -a completions_no_description_trailing_space; matches+=("${{m[@]}}")
        compadd -O m -a completions_no_description_no_trailing_space; matches+=("${{m[@]}}")
        compadd -O m -a completions_trailing_space; matches+=("${{m[@]}}")
        compadd -O m -a completions_no_trailing_space; matches+=("${{m[@]}}")"#
    )?;

    if needs_top_level_compadds_code {
        write!(
            buffer,
            r#"
        if [[ $compadd_matches_count -gt 0 || ${{#matches}} -gt 0 ]]; then
            compadd -Q -a completions_no_description_trailing_space
            compadd -Q -S ' ' -a completions_no_description_no_trailing_space
            compadd -l -Q -a -d descriptions_trailing_space completions_trailing_space
            compadd -l -Q -S '' -a -d descriptions_no_trailing_space completions_no_trailing_space
            return 0
        fi"#
        )?;
    } else {
        write!(
            buffer,
            r#"
        if [[ ${{#matches}} -gt 0 ]]; then
            compadd -Q -a completions_no_description_trailing_space
            compadd -Q -S ' ' -a completions_no_description_no_trailing_space
            compadd -l -Q -a -d descriptions_trailing_space completions_trailing_space
            compadd -l -Q -S '' -a -d descriptions_no_trailing_space completions_no_trailing_space
            return 0
        fi"#
        )?;
    }

    write!(
        buffer,
        r#"
    done
}}
"#
    )?;

    write!(
        buffer,
        r#"
if [[ $ZSH_EVAL_CONTEXT =~ :file$ ]]; then
    compdef _{command} {command}
else
    _{command}
fi
"#
    )?;

    Ok(())
}
