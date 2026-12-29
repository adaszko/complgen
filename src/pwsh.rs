use std::cell::RefCell;
use std::io::Write;
use std::rc::Rc;

use crate::LiteralId;
use crate::Result;
use crate::dfa::DFA;
use crate::intern::{Interner, StrId};
use crate::signature;
use crate::tables::CompletionTransitions;
use crate::tables::{LookupTables, MatchTransitions, get_lookup_tables};
use indexmap::IndexMap;
use itertools::Itertools;

// PowerShell array indexes start at 0 (like Bash).
// PowerShell uses dynamic scoping.

pub const ARRAY_START: u32 = 0;

fn make_string_constant(s: &str) -> String {
    // PowerShell string escaping: backtick is the escape character
    // Need to escape: backtick (`), double-quote ("), dollar sign ($), newline, carriage return
    format!(
        r#""{}""#,
        s.replace('`', "``")
            .replace('"', "`\"")
            .replace('$', "`$")
            .replace('\n', "`n")
            .replace('\r', "`r")
    )
}

fn write_subword_fn<W: Write>(
    buffer: &mut W,
    command: &str,
    needs_commands_code: bool,
    needs_star_code: bool,
) -> Result<()> {
    writeln!(
        buffer,
        r#"function _{command}_subword {{
    param([string]$mode, [string]$word)

    $subword_state = 0
    $char_index = 0
    $matched = $false
    :outer while ($true) {{
        if ($char_index -ge $word.Length) {{
            $matched = $true
            break
        }}

        $subword = $word.Substring($char_index)

        if ($literal_transitions.ContainsKey($subword_state)) {{
            $state_transitions = $literal_transitions[$subword_state]

            for ($literal_id = 0; $literal_id -lt $literals.Count; $literal_id++) {{
                $literal = $literals[$literal_id]
                if ($subword -eq $literal -And $state_transitions.ContainsKey($literal_id)) {{
                    $subword_state = $state_transitions[$literal_id]
                    $char_index += $literal.Length
                    continue outer
                }}
                if ($literal.StartsWith($subword, [StringComparison]::OrdinalIgnoreCase)) {{
                    break outer
                }}
                if ($subword.StartsWith($literal, [StringComparison]::OrdinalIgnoreCase) -And $state_transitions.ContainsKey($literal_id)) {{
                    $subword_state = $state_transitions[$literal_id]
                    $char_index += $literal.Length
                    continue outer
                }}
            }}
        }}"#
    )?;

    if needs_commands_code {
        write!(
            buffer,
            r#"
        if ($command_transitions.ContainsKey($subword_state)) {{
            $state_transitions = $command_transitions[$subword_state]

            foreach ($cmd_id in $state_transitions.Keys) {{
                $output = & "_{command}_cmd_$cmd_id"
                $decreasing_length = $output | Sort-Object -Property {{ $_.Length }} -Descending
                foreach ($line in $decreasing_length) {{
                    if ([string]::IsNullOrWhiteSpace($line)) {{ continue }}
                    $parts = $line -split "`t", 2
                    $candidate = $parts[0]
                    $desc = if ($parts.Count -gt 1) {{ $parts[1] }} else {{ $candidate }}

                    if ($candidate -eq $subword) {{
                        $char_index += $candidate.Length
                        $subword_state = $state_transitions[$cmd_id]
                        continue outer
                    }}

                    if ($candidate.StartsWith($subword, [StringComparison]::OrdinalIgnoreCase)) {{
                        break outer
                    }}

                    if ($subword.StartsWith($candidate, [StringComparison]::OrdinalIgnoreCase)) {{
                        $char_index += $candidate.Length
                        $subword_state = $state_transitions[$cmd_id]
                        continue outer
                    }}
                }}
            }}
        }}"#
        )?;
    }

    if needs_star_code {
        write!(
            buffer,
            r#"
        if ($star_transitions.ContainsKey($subword_state)) {{
            $matched = $true
            break
        }}
"#
        )?;
    }

    write!(
        buffer,
        r#"
        break
    }}

    if ($mode -eq 'matches') {{
        return $matched
    }}

    $matched_prefix = $word.Substring(0, $char_index)
    $completed_prefix = $word.Substring($char_index)
    $completions = @()

    for ($fallback_level = 0; $fallback_level -le $max_fallback_level; $fallback_level++) {{
        $transitions_var = "literal_transitions_level_$fallback_level"
        $transitions = Get-Variable -Name $transitions_var -ValueOnly -ErrorAction SilentlyContinue
        if ($transitions -and $transitions.ContainsKey($subword_state)) {{
            foreach ($literal_id in $transitions[$subword_state]) {{
                $literal = $literals[$literal_id]
                if ($literal.StartsWith($completed_prefix, [StringComparison]::OrdinalIgnoreCase)) {{
                    $completion = $matched_prefix + $literal
                    $desc = if ($descriptions.ContainsKey($literal_id)) {{ $descriptions[$literal_id] }} else {{ $completion }}
                    $completions += [PSCustomObject]@{{ Text = $completion; Description = $desc }}
                }}
            }}
        }}"#
    )?;

    if needs_commands_code {
        write!(
            buffer,
            r#"

        $commands_var = "commands_level_$fallback_level"
        $commands = Get-Variable -Name $commands_var -ValueOnly -ErrorAction SilentlyContinue
        if ($commands -and $commands.ContainsKey($subword_state)) {{
            foreach ($cmd_id in $commands[$subword_state]) {{
                $output = & "_{command}_cmd_$cmd_id"
                foreach ($line in $output) {{
                    if ([string]::IsNullOrWhiteSpace($line)) {{ continue }}
                    $parts = $line -split "`t", 2
                    $text = $matched_prefix + $parts[0]
                    $desc = if ($parts.Count -gt 1) {{ $parts[1] }} else {{ $text }}
                    if ($text.StartsWith($word, [StringComparison]::OrdinalIgnoreCase)) {{
                        $completions += [PSCustomObject]@{{ Text = $text; Description = $desc }}
                    }}
                }}
            }}
        }}"#
        )?;
    }

    write!(
        buffer,
        r#"

        if ($completions.Count -gt 0) {{
            break
        }}
    }}

    return $completions
}}

"#
    )?;
    Ok(())
}

fn write_literals<W: Write>(
    buffer: &mut W,
    all_literals: &[(LiteralId, StrId, StrId)],
    interner: Rc<RefCell<Interner>>,
) -> Result<()> {
    let interner = interner.borrow();
    let literals = all_literals
        .iter()
        .map(|(_, literal, _)| make_string_constant(interner.lookup(*literal)))
        .join(", ");
    writeln!(buffer, r#"    $literals = @({literals})"#)?;

    let descriptions = all_literals
        .iter()
        .filter(|(_, _, desc)| *desc != StrId::EMPTY)
        .map(|(id, _, desc)| {
            format!(
                "        {} = {};",
                id,
                make_string_constant(interner.lookup(*desc))
            )
        })
        .join("\n");
    if descriptions.is_empty() {
        writeln!(buffer, r#"    $descriptions = @{{}}"#)?;
    } else {
        writeln!(
            buffer,
            r#"    $descriptions = @{{
{descriptions}
    }}"#
        )?;
    }

    Ok(())
}

fn write_matching_tables<W: Write>(
    buffer: &mut W,
    match_transitions: &MatchTransitions,
) -> Result<()> {
    writeln!(buffer, r#"    $literal_transitions = @{{}}"#)?;
    for (state, state_transitions) in &match_transitions.literal {
        let transitions = state_transitions
            .iter()
            .map(|(literal_id, to)| format!("{}={}", literal_id, to))
            .join(";");
        writeln!(
            buffer,
            r#"    $literal_transitions[{state}] = @{{{transitions}}}"#
        )?;
    }

    if let Some(command_transitions) = &match_transitions.command {
        writeln!(buffer, r#"    $command_transitions = @{{}}"#)?;
        for (state, state_transitions) in command_transitions {
            let transitions = state_transitions
                .iter()
                .map(|(literal_id, to)| format!("{}={}", literal_id, to))
                .join(";");
            writeln!(
                buffer,
                r#"    $command_transitions[{state}] = @{{{transitions}}}"#
            )?;
        }
    }

    if let Some(star_transitions) = &match_transitions.star {
        let star_transitions = star_transitions
            .iter()
            .map(|(from, to)| format!("{from}={to}"))
            .join(";");
        writeln!(buffer, r#"    $star_transitions = @{{{star_transitions}}}"#)?;
    }

    Ok(())
}

fn write_completion_tables<W: Write>(
    buffer: &mut W,
    completion_transitions: &CompletionTransitions,
) -> Result<()> {
    for (level, transitions) in completion_transitions.literal.iter().enumerate() {
        let initializer = transitions
            .iter()
            .map(|(from_state, literal_ids)| {
                format!(
                    "{from_state}=@({})",
                    literal_ids.iter().map(|id| id.to_string()).join(",")
                )
            })
            .join("; ");
        writeln!(
            buffer,
            r#"    $literal_transitions_level_{level} = @{{{initializer}}}"#
        )?;
    }

    if let Some(command_completions) = &completion_transitions.command {
        for (level, transitions) in command_completions.iter().enumerate() {
            let initializer = transitions
                .iter()
                .map(|(from_state, cmd_ids)| {
                    format!(
                        "{from_state}=@({})",
                        cmd_ids.iter().map(|id| id.to_string()).join(",")
                    )
                })
                .join("; ");
            writeln!(
                buffer,
                r#"    $commands_level_{level} = @{{{initializer}}}"#
            )?;
        }
    }

    let max_fallback_level = completion_transitions.max_fallback_level;
    writeln!(buffer, r#"    $max_fallback_level = {max_fallback_level}"#)?;

    Ok(())
}

fn write_subword_wrapper_fn<W: Write>(
    buffer: &mut W,
    command: &str,
    id: usize,
    lookups: &LookupTables,
    interner: Rc<RefCell<Interner>>,
) -> Result<()> {
    writeln!(buffer, r#"function _{command}_subword_{id} {{"#)?;
    write_literals(buffer, &lookups.all_literals, interner)?;
    write_matching_tables(buffer, &lookups.match_transitions)?;
    write_completion_tables(buffer, &lookups.completion_transitions)?;
    writeln!(buffer, r#"    _{command}_subword $args[0] $args[1]"#,)?;
    writeln!(buffer, r#"}}"#)?;
    Ok(())
}

fn write_subword_shape_fn<W: Write>(
    buffer: &mut W,
    command: &str,
    shape_id: usize,
    lookups: &LookupTables,
) -> Result<()> {
    writeln!(buffer, r#"function _{command}_subword_shape_{shape_id} {{"#)?;
    write_matching_tables(buffer, &lookups.match_transitions)?;
    write_completion_tables(buffer, &lookups.completion_transitions)?;
    writeln!(buffer, r#"    _{command}_subword $args[0] $args[1]"#)?;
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
    writeln!(buffer, r#"function _{command}_subword_{id} {{"#)?;
    write_literals(buffer, &lookups.all_literals, interner)?;
    writeln!(
        buffer,
        r#"    _{command}_subword_shape_{shape_id} $args[0] $args[1]"#
    )?;
    writeln!(buffer, r#"}}"#)?;
    Ok(())
}

pub fn write_completion_script<W: Write>(buffer: &mut W, command: &str, dfa: &DFA) -> Result<()> {
    let needs_subwords_code = dfa.needs_subwords_code();
    let needs_top_level_commands_code = dfa.needs_top_level_commands_code();
    let needs_subword_commands_code = dfa.needs_subword_commands_code();
    let needs_top_level_star_code = dfa.needs_top_level_star_code();
    let needs_subword_star_code = dfa.needs_subword_star_code();

    writeln!(buffer, "# {}", signature(command))?;

    write!(
        buffer,
        r#"
# Requires PowerShell 7.0 or later

$ErrorActionPreference = "Stop"

"#
    )?;

    let id_from_cmd = dfa.get_commands();
    {
        let interner = dfa.interner.borrow();
        for cmd in &id_from_cmd {
            let id = id_from_cmd.get_index_of(cmd).unwrap();
            let cmd = interner.lookup(*cmd).trim();
            let cmd = if cmd.is_empty() {
                "# empty command"
            } else {
                cmd
            };
            writeln!(
                buffer,
                r#"function _{command}_cmd_{id} {{
    {cmd}
}}
"#
            )?;
        }
    }

    let id_from_dfa = dfa.get_subwords(ARRAY_START as usize);
    if needs_subwords_code {
        let tables_from_id = {
            let mut lookup_tables: IndexMap<usize, LookupTables> = Default::default();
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

        write_subword_fn(
            buffer,
            command,
            needs_subword_commands_code,
            needs_subword_star_code,
        )?;
    }

    writeln!(
        buffer,
        r#"Register-ArgumentCompleter -Native -CommandName '{command}' -ScriptBlock {{"#
    )?;

    writeln!(
        buffer,
        r#"    param($wordToComplete, $commandAst, $cursorPosition)

    # Parse command line into words
    $words = @($commandAst.CommandElements | ForEach-Object {{ $_.Extent.Text }})
    $lastElement = $commandAst.CommandElements[-1]
    # Determine current word index: if cursor is past the last element (trailing space),
    # we're completing a new word; otherwise we're completing the current word
    $cword = if ($words.Count -eq 0 -or $cursorPosition -gt $lastElement.Extent.EndOffset) {{ $words.Count }} else {{ $words.Count - 1 }}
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
    write_literals(buffer, &lookups.all_literals, Rc::clone(&dfa.interner))?;
    write_matching_tables(buffer, &lookups.match_transitions)?;

    if needs_subwords_code {
        writeln!(buffer, r#"    $subword_transitions = @{{}}"#)?;
        for state in dfa.get_all_states() {
            let subword_transitions = dfa.get_subword_transitions_from(state);
            if !subword_transitions.is_empty() {
                let state_transitions = subword_transitions
                    .into_iter()
                    .map(|(dfa, to)| format!("{}={to}", id_from_dfa.get(&dfa).unwrap()))
                    .join(";");
                writeln!(
                    buffer,
                    r#"    $subword_transitions[{state}] = @{{{state_transitions}}}"#
                )?;
            }
        }
    }

    write!(
        buffer,
        r#"
    $state = {starting_state}
    $word_index = 1
    :outer while ($word_index -lt $cword) {{
        $word = $words[$word_index]

        if ($literal_transitions.ContainsKey($state)) {{
            $state_transitions = $literal_transitions[$state]

            for ($literal_id = 0; $literal_id -lt $literals.Count; $literal_id++) {{
                if ($literals[$literal_id] -ceq $word) {{
                    if ($state_transitions.ContainsKey($literal_id)) {{
                        $state = $state_transitions[$literal_id]
                        $word_index++
                        continue outer
                    }}
                }}
            }}
        }}"#,
        starting_state = dfa.starting_state
    )?;

    if needs_subwords_code {
        write!(
            buffer,
            r#"

        if ($subword_transitions.ContainsKey($state)) {{
            $subword_state_transitions = $subword_transitions[$state]

            foreach ($subword_id in $subword_state_transitions.Keys) {{
                if (& "_{command}_subword_$subword_id" 'matches' $word) {{
                    $state = $subword_state_transitions[$subword_id]
                    $word_index++
                    continue outer
                }}
            }}
        }}"#
        )?;
    }

    if needs_top_level_commands_code {
        write!(
            buffer,
            r#"

        if ($command_transitions.ContainsKey($state)) {{
            $state_transitions = $command_transitions[$state]

            foreach ($cmd_id in $state_transitions.Keys) {{
                $output = & "_{command}_cmd_$cmd_id"
                foreach ($line in $output) {{
                    if ([string]::IsNullOrWhiteSpace($line)) {{ continue }}
                    $parts = $line -split "`t", 2
                    $text = $parts[0]
                    $desc = if ($parts.Count -gt 1) {{ $parts[1] }} else {{ $text }}

                    if ($text -eq $word) {{
                        $state = $state_transitions[$cmd_id]
                        $word_index++
                        continue outer
                    }}
                }}
            }}
        }}"#
        )?;
    }

    if needs_top_level_star_code {
        write!(
            buffer,
            r#"

        if ($star_transitions.ContainsKey($state)) {{
            $state = $star_transitions[$state]
            $word_index++
            continue
        }}
"#
        )?;
    }

    write!(
        buffer,
        r#"
        # No valid transition found
        return
    }}
"#
    )?;

    write_completion_tables(buffer, &lookups.completion_transitions)?;
    let max_fallback_level = lookups.completion_transitions.max_fallback_level;
    if needs_subwords_code {
        for (level, transitions) in dfa
            .get_completion_subwords(id_from_dfa, max_fallback_level)
            .iter()
            .enumerate()
        {
            let initializer = transitions
                .iter()
                .map(|(from_state, subword_ids)| {
                    format!(
                        r#"{from_state}=@({})"#,
                        subword_ids.iter().map(|id| id.to_string()).join(",")
                    )
                })
                .join("; ");
            writeln!(
                buffer,
                r#"    $subword_transitions_level_{level} = @{{{initializer}}}"#
            )?;
        }
    }

    write!(
        buffer,
        r#"
    $max_fallback_level = {max_fallback_level}
    $prefix = if ($cword -lt $words.Count) {{ $words[$cword] }} else {{ "" }}
    $results = @()

    for ($fallback_level = 0; $fallback_level -le $max_fallback_level; $fallback_level++) {{
        $transitions_var = "literal_transitions_level_$fallback_level"
        $transitions = Get-Variable -Name $transitions_var -ValueOnly -ErrorAction SilentlyContinue
        if ($transitions -and $transitions.ContainsKey($state)) {{
            foreach ($literal_id in $transitions[$state]) {{
                $literal = $literals[$literal_id]
                if ($literal.StartsWith($prefix, [StringComparison]::OrdinalIgnoreCase)) {{
                    $desc = if ($descriptions.ContainsKey($literal_id)) {{ $descriptions[$literal_id] }} else {{ $literal }}
                    $results += [System.Management.Automation.CompletionResult]::new(
                        $literal,
                        $literal,
                        'ParameterValue',
                        $desc
                    )
                }}
            }}
        }}"#
    )?;

    if needs_subwords_code {
        write!(
            buffer,
            r#"

        $transitions_var = "subword_transitions_level_$fallback_level"
        $transitions = Get-Variable -Name $transitions_var -ValueOnly -ErrorAction SilentlyContinue
        if ($transitions -and $transitions.ContainsKey($state)) {{
            foreach ($subword_id in $transitions[$state]) {{
                $subword_completions = & "_{command}_subword_$subword_id" 'complete' $prefix
                foreach ($comp in $subword_completions) {{
                    if ($comp.Text.StartsWith($prefix, [StringComparison]::OrdinalIgnoreCase)) {{
                        $results += [System.Management.Automation.CompletionResult]::new(
                            $comp.Text,
                            $comp.Text,
                            'ParameterValue',
                            $comp.Description
                        )
                    }}
                }}
            }}
        }}"#
        )?;
    }

    if needs_top_level_commands_code {
        write!(
            buffer,
            r#"

        $commands_var = "commands_level_$fallback_level"
        $commands = Get-Variable -Name $commands_var -ValueOnly -ErrorAction SilentlyContinue
        if ($commands -and $commands.ContainsKey($state)) {{
            foreach ($cmd_id in $commands[$state]) {{
                $output = & "_{command}_cmd_$cmd_id"
                foreach ($line in $output) {{
                    if ([string]::IsNullOrWhiteSpace($line)) {{ continue }}
                    $parts = $line -split "`t", 2
                    $text = $parts[0]
                    $desc = if ($parts.Count -gt 1) {{ $parts[1] }} else {{ $text }}
                    if ($text.StartsWith($prefix, [StringComparison]::OrdinalIgnoreCase)) {{
                        $results += [System.Management.Automation.CompletionResult]::new(
                            $text,
                            $text,
                            'ParameterValue',
                            $desc
                        )
                    }}
                }}
            }}
        }}"#
        )?;
    }

    write!(
        buffer,
        r#"

        if ($results.Count -gt 0) {{
            break
        }}
    }}

    return $results
}}
"#
    )?;

    Ok(())
}
