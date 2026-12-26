# meow-ghostel shell command matrix (elate)

Reusable [`elate`](https://github.com/dakra/elate) scenarios that drive a live `ghostel`
+ `meow-ghostel` session and assert that meow editing over the PTY works, across shells.
(`elate` is a CLI for spawning and driving sandboxed, observable Emacs sessions.)
Each op types a command, applies a meow edit, executes the edited line, and asserts its
output — so the shell/REPL itself proves the edit landed.

## Files

- `lib/meow-ghostel-setup.el` — shared startup: puts `meow`/`ghostel`/`meow-ghostel`
  on the load-path (self-locating), defines meow's documented qwerty `meow-setup`,
  enables `meow-global-mode` + `meow-ghostel-mode`, disables
  `ghostel-macos-login-shell`. `meow` resolves from `ELATE_MEOW_DIR`, `../meow`, or
  `$XDG_CACHE_HOME/meow`; `ghostel` from `ELATE_GHOSTEL_DIR`, `../ghostel`, or
  `$XDG_CACHE_HOME/ghostel` — the ghostel checkout must have its native module built.
  A second `meow-normal-define-key` block adds `C`/`S` (kill-word forward/backward),
  `T`/`V` (kill-symbol forward/backward) and `N`/`M` (open-above/below-visual) on keys
  the qwerty suggestion leaves free: meow-ghostel remaps those six commands but the
  suggested layout binds none of them, so the matrix needs a way to press them.
- `matrix/meow-shells.json` — **one templated scenario driven once per shell** (`bash,
  zsh, fish, nu`). Meow is selection-first, so word ops select backward from the input
  end with `b` (back-word) before `s`/`c`/`r`; `x s`/`x c` are the line kill/change;
  `x i` enters insert from a selection that starts inside the prompt (point must land
  on the input start);
  `s` with no selection exercises the C-k fallback; plus a keypad smoke (`SPC` in
  normal state) and insert-state Ctrl passthrough groups. `{{u_expect}}` flips the
  nu-only undo xfail (meow has no paste-before, so there is no `P` group).
  meow-ghostel adds no insert-state passthrough layer, so `C-u` follows
  `ghostel-keymap-exceptions` (Emacs `universal-argument`, not shell kill-line) —
  the passthrough group uses `C-a` + `C-k` instead.
  The `S`/`C`/`V`/`T` groups cover the thing kills, whose PTY routing rests entirely
  on the remaps: their `kill-region` succeeds against the render (ghostel clears
  `buffer-read-only` on a live terminal), so `meow-kill-thing`'s read-only
  fallback never runs and an unremapped kill leaves the shell's line untouched.
  The `*-path` groups cover the Vim-style word boundaries (`b` per path
  component, `B` over the whole path) and `opt-out` the live `nil` reset.
  `M`/`N` cover the visual opens — `M` fails loudly if `meow-open-below-visual`
  reaches ghostel's RET sender, which executes the command line as typed.
- `matrix/meow-python3.json` — the REPL, kept separate because it has no `echo` and
  PyREPL editing doesn't word-split cleanly (word-heavy ops omitted). Its `x i`
  covers the regexp-detected prompt.
- `matrix/meow-readonly.json` — copy and Emacs mode across the meow states, on zsh:
  normal-state prompt jumps and isearch landings stay in semi-char; insert entry
  (`i`, `a`, `A`, `I`) leaves the read-only mode, `i` keeping point's column on the
  cursor row but not inside the prompt; entering copy mode from insert state lands in normal
  state. `A` fails loudly if `meow-open-below` reaches copy mode's RET binding, which
  executes the command line as typed.
- `matrix/meow-repaint-zsh.json` — a selection on the input row survives zsh redrawing
  its prompt every second; `s` then kills the selected word, not the rest of the line.
- `matrix/meow-compile.json` — `ghostel-compile` with `compilation-scroll-output` nil:
  point stays parked at the top in insert state while the run is live.
- `matrix/meow-boundary-<shell>-ghostel.json` — the input-region boundary suite
  (autosuggestion, right prompt, syntax-highlight tail, multi-line) on
  bash/zsh/fish/nu: `x a` (select line + append) exercises the autosuggestion clamp
  through the region-end path, `A` (open-below) through the input-end target,
  `x s` must not eat the right prompt.
- `matrix/meow-tracking.json` — normal-state point tracking across streamed output, on
  zsh: point parked at the cursor follows it through a stream and a single-frame burst;
  point elsewhere on or below the cursor's row keeps its column and row offset while the
  window stays anchored; point above the row stays put. The `tui-*` groups drive
  `lib/inline-tui.sh`, an inline program with three static rows
  below its input row.
- `matrix/meow-insert-exit.json` — what leaving insert state selects, on zsh: nothing
  after `i`/`a`/`A`/`I`, the typed text after `c` or with `meow-select-on-insert`, also
  when it wraps or, in line mode, holds a newline, and never the output of a command run
  since, a full-screen program included.
  meow 1.5.0 and master decide this differently, so drive it on both (`--set meow=`).
- `matrix/meow-line-mode.json` — line mode under an app that draws a grey suggestion
  after the input, on zsh: a selection into the suggestion, kill-word at the input end,
  `x s` and `x c` edit only the input, leaving the read-only prompt and suggestion.
- `matrix/meow-next-line.json` — `j` (`meow-ghostel-next-line`) in a live buffer, on
  zsh, over output lines of different lengths: one line per press, with the column
  clamped on the short line; past the terminal cursor's row in semi-char mode point stops
  on that row, also with a count and when that row is the last buffer line, leaving the
  input line and the shell untouched and signalling nothing; in copy and Emacs mode `j`
  moves like a plain line move, past the cursor's row. `j j` and `j k` keep the goal
  column across the short line, also with `line-move-visual` nil, as `C-n` does.

## Running (elate 0.11.0+)

The shells share co-varying template holes (`shell`/`echo`/`setup`), so drive one
shell per `elate run --keep-going` and read the per-group grid from the JSON:

```sh
S=test/elate/matrix/meow-shells.json
elate run --keep-going --format json --set shell=/opt/homebrew/bin/bash --set echo=echo --set setup= "$S"
elate run --keep-going --format json --set shell=/bin/zsh               --set echo=echo --set setup= "$S"
elate run --keep-going --format json --set shell=/opt/homebrew/bin/fish --set echo=echo \
  --set 'setup=function fish_prompt; echo -n "> "; end; function fish_right_prompt; end' "$S"
elate run --keep-going --format json --set shell=/opt/homebrew/bin/nu   --set echo=e \
  --set 'setup=def e [...rest] { $rest | str join " " }' --set u_expect=fail "$S"

elate run --keep-going --format json test/elate/matrix/meow-python3.json
elate run --keep-going --format json test/elate/matrix/meow-compile.json
elate run --keep-going --format json test/elate/matrix/meow-readonly.json
elate run --keep-going --format json test/elate/matrix/meow-repaint-zsh.json
elate run --keep-going --format json test/elate/matrix/meow-tracking.json
elate run --keep-going --format json test/elate/matrix/meow-line-mode.json
elate run --keep-going --format json test/elate/matrix/meow-next-line.json
for m in /path/to/meow-1.5.0 ~/.cache/meow; do
  elate run --keep-going --format json --set "meow=$m" test/elate/matrix/meow-insert-exit.json; done
for s in bash zsh fish nu; do
  elate run --keep-going --format json test/elate/matrix/meow-boundary-$s-ghostel.json; done
```

### Shells that do not mark their input (OSC 133;A without B)

fish before 4.3 sends 133;A but no 133;B, so typed text is marked as prompt and the
prompt run always ends at the cursor. `lib/fish-no-mark-prompt/fish` reproduces that
on a current fish (`--features no-mark-prompt`; `ELATE_FISH` overrides the fish path):

```sh
elate run --keep-going --format json --set shell=$PWD/test/elate/lib/fish-no-mark-prompt/fish \
  --set echo=echo \
  --set 'setup=function fish_prompt; echo -n "> "; end; function fish_right_prompt; end' "$S"
```

Two groups fail there by design, both of which need the input start: `I` and
`N-open-above-visual`. Every other group must pass: with the input start unknown,
kills and leftward moves stay unclamped.

Each run's JSON carries a `groups[]` array (`name` + `status` = `PASS`/`FAIL`/`XFAIL`/
`XPASS`). The run exits non-zero on any genuine `FAIL` or `XPASS` (`xfail` is
non-gating).

## Scenario gotchas

- `meow-keypad` runs a **blocking `read-key` loop**, which stalls elate's
  emacsclient stepping — the keypad group therefore sends `<escape> SPC <escape>`
  as ONE `keys` chunk so the loop consumes its own exit.
- Each semantic `keys` step runs as its own keyboard macro, which starts with
  `last-command` nil, so a step can't see the previous step's command. Steps that depend
  on `last-command` (the goal column of successive line moves) use `"delivery": "raw"`.
- An `<escape>` right after a `type` step can arrive before the shell has echoed the
  text, and the edit then acts on a stale row. Put a `"wait": "idle"` step between them.
- nu pads its output lines with spaces, so `wait` patterns that run on nu end in ` *$`.
- Repeated `meow-back-word` REPLACES the selection (it does not expand), so
  "kill two words" is two successive `b s` kills.
- The boundary suites' autosuggestion cells are the load-bearing ones: the
  color-based `meow-ghostel--input-end` detection is what stops a rightward
  PTY key from accepting the ghost text (the #493-class bug); it is only
  exercisable live (`color-values` needs a display frame).

## Known xfails

- **`u` (undo) on `nu` and `python3`** — `meow-ghostel-undo` sends `C-_`
  (readline/zle undo); reedline and PyREPL don't bind it.

## Overrides

- `ELATE_GHOSTEL_SHELL` — overrides `ghostel-shell` (setup reads it).
- `ELATE_MEOW_DIR` / `ELATE_GHOSTEL_DIR` — absolute paths to the checkouts
  (the sandbox hides `$HOME`, so the scenarios' `session.env` blocks pin them).
