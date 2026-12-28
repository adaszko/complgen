# Plan: Migrate from `ustr` to `intern::Interner`

A 7-stage plan to replace `ustr` with `intern::Interner` (avoiding global mutable state so `complgen` can be used as a library, per `TODO.md`). Every stage compiles and passes both unit tests (`cargo test`) and end-to-end tests (`./run-e2e-tests.bash`) on its own.

## Target Architecture

- **Shared ownership via `Rc<RefCell<Interner>>`:** Store an `interner: Rc<RefCell<Interner>>` field on each pipeline struct (`Grammar`, `ValidGrammar`, `Regex`, `DFA`), cloning the `Rc` forward from stage to stage.
  - Because `Grammar::parse` creates the `Rc<RefCell<Interner>>` internally, **most public pipeline signatures stay unchanged**: `Grammar::parse`, `ValidGrammar::from_grammar`, `Regex::from_valid_grammar`, `Regex::to_dot*`, `DFA::from_regex*`, `DFA::minimize`, `DFA::check_ambiguity_best_effort`, `DFA::to_dot*`, `tables::get_lookup_tables`, and all four `write_completion_script` functions need no extra `interner` parameter or lifetime.
  - AST/regex/DFA leaf nodes (`Expr`, `RegexInput`, `Inp`) keep plain `Copy` `StrId(u32)` values—no `Rc` bloat per node.
  - **Pass `Rc<RefCell<Interner>>` by value everywhere instead of `&Rc<RefCell<Interner>>`, `&Interner`, or `&mut Interner`:** Do not pass `&mut *interner.borrow_mut()`, `&*interner.borrow()`, or `&Rc<RefCell<Interner>>` across function boundaries. Internal helpers and free functions outside a pipeline struct (such as nom parser helpers, `make_builtin_specializations`, `do_expr_to_dot`, `expr_to_dot*`, `diagnostic_display_input`, `write_literals`, and `main::handle_error`) take `Rc<RefCell<Interner>>` by value (using `Rc::clone(&interner)` at call sites).
  - **Borrow late, borrow rarely:** Perform `.borrow()` / `.borrow_mut()` right before usage inside each function, and minimize the number of borrows within a single function—acquire one guard per contiguous block/loop/sort instead of borrowing per item, and drop any `borrow_mut()` guard before calling another function that also receives the `Rc<RefCell<Interner>>`.
  - Ignore `interner` in the manual `PartialEq` and `Hash` impls on `Regex` (`src/regex.rs:667-704`) and `DFA` (`src/dfa.rs:37-76`), matching how `follow_cache` and `subdfas` are handled (`StrId` comparisons are scoped to the shared `Interner`).
- **Pre-interned empty string:** `StrId::EMPTY = StrId(0)` avoids needing `borrow_mut()` in `dfa.rs` and `fish.rs`.
- **Strategy:** Migrate upstream → downstream across shared-type boundaries, using tiny temporary `ustr(interner.lookup(id))` / `interner.intern(s.as_str())` shims only at the single seam between migrated and unmigrated layers, deleting each shim in the next stage.
- **Note:** `Rc<RefCell<Interner>>` is single-threaded (`!Send + !Sync`), which matches the rest of the crate's single-threaded design (e.g. `OnceCell` in `Regex`, `Rc<RefCell<Vec<Expr>>>` in `dfa.rs` tests). If thread-safety is ever needed later, it can be swapped for `Arc<Mutex<Interner>>`.

---

## Stage 1: Prepare `src/intern.rs`

No other files touched.

1. Add `pub const EMPTY: Self = Self(0);` and `impl Default for StrId` returning `Self::EMPTY` (required by `#[derive(Default)]` on `UserSpec` and `BuiltinSpec`).
2. Add `Interner::new()`, `impl Default for Interner` (delegating to `with_capacity`), and pre-intern `""` inside `with_capacity` with `debug_assert_eq!(empty, StrId::EMPTY)`.
3. Add `pub fn get(&self, name: &str) -> Option<StrId>` (read-only lookup for `main.rs` and temporary shims).
4. Guard `self.map.len() as u32` with `u32::try_from(self.map.len()).expect("interner capacity exceeded")`.
5. Export `pub type StrIdMap<V> = HashMap<StrId, V>;`, `pub type StrIdSet = HashSet<StrId>;` (using `hashbrown`).
6. Do **not** derive `PartialOrd`/`Ord` on `StrId`—sorting sites must explicitly sort by `interner.lookup(id)` to preserve lexicographic order.
7. Add `#[cfg(test)] mod tests` covering `StrId::EMPTY`, deduplication, `get` returning `None`/`Some`, and buffer growth across `full`.

**Verify:** `cargo test` and `./run-e2e-tests.bash`

---

## Stage 2: Migrate Grammar & Validation Metadata (`src/parse.rs`, `src/check.rs`, `src/main.rs`)

Keep `Expr` as `Ustr` for one more step so the diff stays focused on metadata.

1. In [src/parse.rs](src/parse.rs):
   - Add `pub interner: Rc<RefCell<Interner>>` to `Grammar`; create it in `Grammar::parse` (signature unchanged) and pass the `Rc<RefCell<Interner>>` handle into the nom parser helpers (never `&mut *interner.borrow_mut()`).
   - Inside each leaf parser helper (`call_variant`, `terminal_opt_description_expr`, `nonterm`, `nonterm_specialization`, `command_expr`, `subword_sequence_expr_opt_description`), call `interner.borrow_mut()` once right before interning all strings for that node (e.g. both `term` and `descr` under one guard, both `name` and `shell` under one guard), and drop the guard before returning or invoking another parser helper.
   - Switch `Statement::CallVariant::name`, `NontermDefn::{lhs_name, shell}`, `UserSpec::cmd`, `BuiltinSpec::cmd` to `StrId`.
   - Remove the unused `PartialOrd, Ord` derives on `UserSpec` (`src/parse.rs:285`) and `BuiltinSpec` (`src/parse.rs:292`).
   - Update `iter_call_variants` and `get_specializations` to use `StrId`/`StrIdMap`/`StrIdSet` and `self.interner` (borrowing `self.interner` once inside `get_specializations` right before the loop; use a temporary `interner.intern(cmd.as_str())` shim where `Expr::Command` is read, and `Shell::from_str(interner.lookup(*shell_name), ...)`).
2. In [src/check.rs](src/check.rs):
   - Add `pub interner: Rc<RefCell<Interner>>` to `ValidGrammar`, cloned from `grammar.interner` in `ValidGrammar::from_grammar` (signature unchanged).
   - Switch `ValidGrammar::{command, undefined_nonterminals, unused_nonterminals, unused_specializations}` to `StrId` / `StrIdMap<HumanSpan>`.
   - Update `make_builtin_specializations(shell, interner: Rc<RefCell<Interner>>)` to call `interner.borrow_mut()` once right before interning `"PATH"`, `"DIRECTORY"`, and the 8 shell command strings.
   - Borrow `grammar.interner` right before calling `is_valid_command_name(interner.lookup(command))`.
   - Switch dependency-graph and topological-sort helpers (`get_nonterm_refs`, `get_not_depended_on_nonterminals`, `traverse_nonterminal_dependencies_dfs`, `get_nonterminals_resolution_order`) to `StrId`/`StrIdMap`/`StrIdSet`.
   - Add temporary shims where `Expr` (`Ustr`) interacts with `StrId` maps and `UserSpec`/`BuiltinSpec`, acquiring one borrow guard per function/loop rather than per node.
3. In [src/main.rs](src/main.rs):
   - Acquire one `validated.interner.borrow()` right before removing `"_"` and looking up `validated.command` (`src/main.rs:317`):
     ```rust
     let command = {
         let interner = validated.interner.borrow();
         if let Some(underscore) = interner.get("_") {
             validated.undefined_nonterminals.remove(&underscore);
         }
         interner.lookup(validated.command).to_owned()
     };
     ```
   - Use `command` for `handle_error`, `write_completion_script`, and the zsh filename warning (dropping the borrow immediately).
4. Update assertions in `parse.rs` and `check.rs` unit tests that inspect `Statement`, `NontermDefn`, or `UserSpec`.

**Verify:** `cargo test` and `./run-e2e-tests.bash`

---

## Stage 3: Migrate `Expr` (`src/parse.rs`, `src/check.rs`, bridge in `src/regex.rs`)

Because `Expr` is shared across `parse.rs`, `check.rs`, and `regex.rs`, all three update together.

1. In [src/parse.rs](src/parse.rs):
   - Switch `Expr::{Terminal, NontermRef, Command, DistributiveDescription}` fields from `Ustr` to `StrId`.
   - Update `Debug for Expr` (`src/parse.rs:296-349`) to print `StrId` values (or derive `Debug`).
   - Pass `interner: Rc<RefCell<Interner>>` (by value via `Rc::clone`, not `&Rc<RefCell<Interner>>` or `&Interner`) to `do_expr_to_dot`, `expr_to_dot`, and `expr_to_dot_file`; borrow `interner.borrow()` once right before writing node labels inside `do_expr_to_dot` (avoiding repeated borrows per field).
   - Remove the Stage 2 shims in `get_specializations` (it now only calls `self.interner.borrow()` once right before the loop).
   - Remove `use ustr::...;` from `src/parse.rs`.
2. In [src/check.rs](src/check.rs):
   - Remove the Stage 2 `Expr` shims and `use ustr::...;` from `src/check.rs`.
3. In [src/regex.rs](src/regex.rs):
   - Add `interner: Rc<RefCell<Interner>>` to `Regex`, cloned from `validated.interner` in `Regex::from_valid_grammar` (signature unchanged).
   - Temporarily pass `interner: Rc<RefCell<Interner>>` (by value via `Rc::clone`, not `&Rc<RefCell<Interner>>` or `&Interner`) into `Regex::from_expr`, performing a single `interner.borrow()` right before the `StrId → Ustr` conversions when constructing `RegexInput`.
   - Ignore `interner: _` in `PartialEq` and skip it in `Hash` on `Regex` (`src/regex.rs:667-704`).
4. Update `parse.rs` / `check.rs` unit tests and `dfa.rs` proptest helpers (`arb_literal`, `arb_expr_match`, etc.):
   - Keep `proptest` strategies pure (generate `&'static str` / `String` instead of mutating an `Interner` inside strategy closures to avoid shrinking issues), and intern into a fresh `Rc<RefCell<Interner>>` inside each `proptest!` test body.
   - `parse.rs::tests::teq` keeps working unchanged because `StrId: PartialEq`.

**Check:** `parse.rs` and `check.rs` have zero `ustr` references.
**Verify:** `cargo test` and `./run-e2e-tests.bash`

---

## Stage 4: Migrate `RegexInput` (`src/regex.rs`, bridge in `src/dfa.rs`)

1. In [src/regex.rs](src/regex.rs):
   - Switch `RegexInput::{Literal, Nonterminal, Command}` fields from `Ustr` to `StrId`.
   - Remove the temporary `ustr(interner.lookup(...))` shim; `Regex::from_expr` takes `interner: Rc<RefCell<Interner>>` only to store it on `Regex` (and clone it for subword regexes).
   - Update `Regex::to_dot`, `Regex::to_dot_file`, and `do_to_dot` to borrow `self.interner` (public signatures unchanged).
   - Remove `use ustr::Ustr;`.
2. In [src/dfa.rs](src/dfa.rs):
   - Add `pub interner: Rc<RefCell<Interner>>` to `DFA`, cloned from `regex.interner` in `from_regex` / `from_regex_raw` / `dfa_from_regex` (moved through `minimize`; signatures unchanged).
   - Ignore `interner: _` in `PartialEq` and skip it in `Hash` on `DFA` (`src/dfa.rs:37-76`).
   - Temporarily borrow `regex.interner` once inside `Inp::from_input` right before the `match` to bridge `StrId → Ustr` when constructing `Inp`.

**Check:** `regex.rs` has zero `ustr` references.
**Verify:** `cargo test` and `./run-e2e-tests.bash`

---

## Stage 5: Migrate `Inp`, `Error::ConflictingDescriptions`, and `DFA` Internals (`src/lib.rs`, `src/dfa.rs`, `src/main.rs`)

1. In [src/lib.rs](src/lib.rs):
   - Change `Error::ConflictingDescriptions(Box<[Inp]>, StrId, StrId, StrId)` and remove `use ustr::Ustr;`.
2. In [src/dfa.rs](src/dfa.rs):
   - Switch `Inp::{Literal, Command, Compadd}` fields from `Ustr` to `StrId`.
   - Remove the Stage 4 bridge from `Inp::from_input`.
   - Replace `unwrap_or(ustr(""))` (lines 975, 976, 1055, 1270) **and** `description.unwrap_or("".into())` (line 1365) with `unwrap_or(StrId::EMPTY)`.
   - Use a single `self.interner.borrow()` right before the loop/sort/formatting block (signatures unchanged) in:
     - `do_to_dot` / `DFA::to_dot` / `DFA::to_dot_file`
     - `do_check_ambiguity_best_effort` / `DFA::check_ambiguity_best_effort` — sort `conflicting_description_inputs` by `interner.lookup(*literal)` (line 951) to preserve error ordering.
     - `get_top_level_literals_decreasing_length` — sort by `(interner.lookup(*left).len(), interner.lookup(*left))` (line 1034) to preserve exact literal ID assignment and script output order.
   - Add `interner: Rc<RefCell<Interner>>` (by value via `Rc::clone`, not `&Rc<RefCell<Interner>>` or `&Interner`) to the free function `diagnostic_display_input`, borrowing once right before the `match`.
   - Temporarily keep `DFA`'s table-export signatures (`get_commands`, `get_all_literals`, `get_*_transitions*`, `get_*_completions*`) returning/accepting `Ustr` by bridging via `ustr(interner.lookup(id))` and `interner.get(u.as_str()).unwrap()` (one `self.interner.borrow()` right before each iterator/loop).
   - Update `dfa.rs` unit tests (`Inp::literal`, `accepts_str`, `accepts`, `grammar_terms_get_deduped`).
3. In [src/main.rs](src/main.rs):
   - Pass `Rc::clone(&validated.interner)` (not `&Rc<RefCell<Interner>>` or `&Interner`) to `handle_error` (which forwards clones to `diagnostic_display_input`).
   - Inside the `Error::ConflictingDescriptions` arm, borrow `interner.borrow()` once right before formatting `literal`, `left_descr`, and `right_descr`.

**Check:** `lib.rs` and `main.rs` have zero `ustr` references; only `dfa.rs`'s export shims, `tables.rs`, and the 4 backends remain.
**Verify:** `cargo test` and `./run-e2e-tests.bash`

---

## Stage 6: Migrate `src/tables.rs` and Shell Backends (`bash.rs`, `fish.rs`, `zsh.rs`, `pwsh.rs`)

These 5 files have very few `Ustr` sites (~2–3 lines per backend), so migrating them together cleanly removes the last shims in one commit.

1. In [src/dfa.rs](src/dfa.rs):
   - Switch `get_commands`, `get_literal_transitions_from`, `get_command_transitions_from`, `get_compadd_transitions_from`, `get_all_literals`, `get_literal_transitions`, `get_command_transitions`, `get_compadd_transitions`, `get_literal_completions`, `get_command_completions`, and `get_completion_compadds` to `StrId`.
   - Remove the Stage 5 export shims and `use ustr::...;`.
2. In [src/tables.rs](src/tables.rs):
   - Switch `LookupTables::all_literals`, `id_from_literal_description`, and `id_from_cmd` to `StrId`.
   - `get_lookup_tables` calls `dfa.get_all_literals(array_start)` (signature unchanged because `dfa` owns `interner`).
   - Remove `use ustr::Ustr;`.
3. In [src/bash.rs](src/bash.rs), [src/fish.rs](src/fish.rs), [src/zsh.rs](src/zsh.rs), [src/pwsh.rs](src/pwsh.rs):
   - Keep `write_completion_script`'s signature unchanged; pass `Rc::clone(&dfa.interner)` (not `&Rc<RefCell<Interner>>` or `&Interner`) into `write_literals` (and any command-writing helper).
   - Inside each function, call `interner.borrow()` once right before its lookup/formatting loop to resolve strings via `interner.lookup(...)` before passing to `make_string_constant`, `.trim()`, `.is_empty()`.
   - In `src/fish.rs:364`, replace `std::iter::once(ustr(""))` with `std::iter::once(StrId::EMPTY)`.
   - Note: `fish.rs` and `zsh.rs` deduplicate descriptions with `IndexSet<StrId>` (insertion order matches `IndexSet<Ustr>`).
   - Remove `use ustr::...;` from all four backends.

**Verify:** `cargo test` and `./run-e2e-tests.bash`

---

## Stage 7: Remove `ustr` Dependency & Verify Parity

1. Remove `ustr = "0.9.0"` from [Cargo.toml](Cargo.toml) (and regenerate `Cargo.lock`).
2. Confirm no references remain:
   ```sh
   rg -n "ustr|Ustr" src/ Cargo.toml
   ```
3. Verify:
   - `cargo test`
   - `./run-e2e-tests.bash`
   - Optional: diff generated scripts for `examples/*.usage` against `master` (all four shells) to confirm byte-for-byte parity.

---

## Notes & Watchouts

- **`src/dfa.rs:1365`** uses `"".into()` instead of `ustr("")`—easy to miss if relying solely on `rg ustr`.
- **Ordering:** `src/dfa.rs:951` and `src/dfa.rs:1034` depend on lexicographic string ordering; sorting by `StrId` numeric order would silently change error output and literal ID numbering.
- **`RefCell` borrow discipline:** Pass explicit `Rc<RefCell<Interner>>` by value (`Rc::clone`) across function boundaries rather than `&Rc<RefCell<Interner>>`, `&Interner`, or `&mut Interner`. Borrow right before usage, minimize borrows per function (one guard per contiguous block/loop/sort, not per item), and always drop `borrow_mut()` guards before calling another function that receives the `Rc<RefCell<Interner>>`.
- **Proptest shrinking:** Avoid mutating an `Interner` inside `arb_expr_match` strategy closures in `src/dfa.rs`.
- **Drop safety in `src/intern.rs`:** `map` and `vec` are declared before `buf` and `full`, so Rust drops the `&'static str` references before the backing `String` buffers.
