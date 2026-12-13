# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## What this is

forbear is a small pure-Fortran (F2008+) library for drawing progress bars and spinners: animated on a terminal,
plain lines in a log. The public API is a single class, `bar_object` (plus the `ASCII`/`UCS4` character kinds),
re-exported by `src/lib/forbear.f90`. The user-facing reference is the VitePress site (`docs/guide/bar.md` for the
API); the README is a landing page.

## Build and test

FoBiS is the primary build tool; the `fobos` file defines GNU, Intel (ifx, FoBiS `intel_nextgen`) and NVIDIA
(nvfortran) modes. List them with `fobis build --lmodes`. Run `fobis fetch` first on a fresh clone (FACE).

```bash
fobis build --mode tests-gnu-debug    # every program under src/ into exe/; -O0, -fcheck=all, -std=f2008, -DDEBUG
bash scripts/run_tests.sh             # runs every executable in exe/; PASS = exit status 0
fobis build --mode static-gnu         # libforbear.a in ./static/   (shared-gnu → libforbear.so in ./shared/)
fobis rule --ex makecoverage          # clean + coverage build + run + gcov over src/lib/forbear*
fpm test                              # the same tests with fpm (each one is a [[test]] of fpm.toml)
```

Locally, ifx and nvfortran are installed but not on PATH: `source /opt/intel/oneapi/compiler/2025.3/env/vars.sh`
then `--mode tests-intel-debug`; `PATH=/opt/nvidia/hpc_sdk/Linux_x86_64/26.5/compilers/bin:$PATH` then
`--mode tests-nvf-debug`. `exe/` is shared by all modes: `fobis clean --mode <mode>` when switching compiler.

The tests (`src/tests/forbear_test_*.F90`, helpers in `forbear_test_tools.F90`) pass a capture file as `output_unit`,
read back every byte, and `check` it; `report` ends with `error stop 1` on any failure. Log mode
(`interactive=.false.`) gives exact, deterministic lines to compare. Terminal mode (`interactive=.true.`) checks the
control-sequence protocol: `ESC[K`+CR per frame, `ESC[nA` for positions, the end sequence. A capture file gets one
extra LF on `close` after a non-advancing write. Mutation-checked: reverting the rounding, `min_value` or `ESC[K`
fixes makes them fail. `forbear_test.F90` is the old visual demo (passes if it exits 0). New behaviour needs a test
here, and a new test program needs a `[[test]]` entry in `fpm.toml`. Executables named `*_xfail_*` must exit
non-zero, and names containing `mpi` run under `mpirun -np N`.

Portability lessons from ifx and nvfortran:
- keep every line, comments included, within 132 columns;
- never write `'\'` (nvfortran treats backslash as an escape in literals): use `achar(92)`;
- never import an unused `R8P=>…` alias into a private module: nvfortran leaked `forbear_element_object`'s
  `R8P=>real32` into `forbear_bar_object`;
- never grow an array of `element_object` with a constructor (`a = [a, e]`): nvfortran corrupted the strings of its
  elements. Count first, allocate once, assign element by element (`parse_zones`).

## Documentation examples and GIFs

Every code sample and output in the tutorial and cookbook comes from a real program in `docs/examples/src/*.f90`.
`bash scripts/docs_examples.sh` rebuilds `static-gnu`, compiles each program, runs it, and regenerates
`docs/examples/snippets/` and `docs/examples/output/*.ansi`. Never edit those two directories by hand. It takes about
a minute, because each `march_*` step waits 40 ms, so that the GIFs are watchable.

- Marker comments in the sources drive the generator. `!run [-s] [-f K] ID COMMAND` records a run: `-s` adds the exit
  status, and `-f K` shows the screen at the end of the K-th frame instead of the end of the run. A frame is a drawing
  that ends with `ESC[K` + CR: `start`'s first drawing, each drawn update, and each redraw after `write`. Frames keep
  counting across several bars in one program. `!region NAME … !endregion NAME` marks a snippet, and `!as NAME` sets
  the command name.
- Runs happen inside a pseudo-terminal (`script -qefc`, from util-linux), so forbear's auto-detection sees a terminal.
  A redirection inside COMMAND, such as `march > run.log`, really is not a terminal, which is how the log mode is
  shown. `FORBEAR_MIN_INTERVAL=0` is exported so that frame K does not depend on machine speed.
- `scripts/ansi_screen.py` replays the stream on a minimal terminal: CR, LF, cursor up and down, `K`/`2K`/`J` erase,
  and SGR colours. It keeps the final (or K-th) screen and masks the clock-dependent fields (speed `nn.nn`, ETA
  `hh:mm:ss`, summary, dates), so the outputs are identical from run to run (verified by regenerating twice).
- `bash scripts/docs_gifs.sh [name…]` records `docs/public/gifs/*.gif` with VHS, from `docs/gifs/<name>.tape`. Shared
  settings live in `settings.tape` (Catppuccin Mocha, the docs theme's palette). The recordings use the tutorial
  programs plus `docs/gifs/src/{hero,spinners}.f90`. GIFs are not reproducible byte for byte; commit them deliberately.
- Seven-segment digits (U+1FBF0–9, `digits='segment'`) are in few fonts. The site ships them as
  `docs/public/fonts/forbear-segments.woff2` (712 bytes, cut from Cascadia Mono with `fontTools.subset` and renamed
  "Forbear Segments", since the OFL reserves "Cascadia Code"; licence alongside), declared in the theme's `style.css`
  with `unicode-range` and first in `--vp-font-family-mono`. `dashboard.tape` sets `FontFamily "DejaVu Sans Mono,
  Forbear Segments"`: the recording machine needs that font installed (a TTF of the same subset in
  `~/.local/share/fonts`). Examples with segment digits must not show clock fields: `ansi_screen.py` masks only
  ASCII digits, so they would differ from run to run.
- The landing page (`docs/index.md`) has a **Gallery**: one real output of every kind of display, each linking to its
  cookbook recipe. A new feature needs its output there, a cookbook recipe, a guide section and a `features.md` row.
- Shiki's dual-theme ANSI renderer drops background colours, so examples whose `.ansi` output renders in the docs
  must use foreground colours only. The GIFs show backgrounds fine.
- `docs/guide/limitations.md`, `guide/bar.md` (the `update` steps), `guide/terminals.md` and the tutorial and cookbook
  describe the exact semantics of `update`. Any change to `update` must update them, then rerun both scripts.

## Dependencies

- **FACE** (ANSI colours, `colorize`) is the only dependency. `fobis fetch` puts it in `src/third_party/FACE`, as the
  `fobos` `[dependencies]` section declares. The spec has no `branch`/`tag`/`rev`, so FACE tracks its default branch:
  every fresh clone (CI, a new checkout) and every release tarball builds against FACE master. Run `fobis fetch` on a fresh clone
  before any build; an existing clone stays where it is until `fobis fetch --update`. `fobis fetch` always writes
  `src/third_party/fobos.lock`, but only `--frozen` (never used here) enforces it: the lock is a local record, not
  tracked, as in the other repos. Never pin a dependency. In `src/third_party`, only `.gitignore` and
  `.deps_config.ini` are tracked. The `.deps_config.ini` makes the CI `FoBiS.py fetch` steps run. `$EXDIRS` excludes FACE's own tests from the build. fpm resolves
  FACE from `fpm.toml`, also unpinned.
- The `UCS4_SUPPORTED` / `ASCII_SUPPORTED` preprocessor macros are set only in the GNU templates. The Intel and NVIDIA
  modes compile without them, so `ASCII` and `UCS4` both fall back to the default character kind. As a result, every
  `select type` over string kinds (`forbear_kinds.F90`, `forbear_element_object.F90`) has `#ifdef`'d branches. Keep
  new string-accepting procedures consistent with that pattern.

## Architecture

```
forbear (facade) ── bar_object (forbear_bar_object.F90) ── element_object ×N (forbear_element_object.F90) ── FACE.colorize
                 └─ forbear_kinds: ASCII, UCS4, ucs4_string(class(*)) → UCS4 string
```

- **`element_object`** is one coloured text fragment: a UCS4 string plus fg/bg/style. Its `output()` returns the
  string with the ANSI colours applied.
- **`bar_object`** is built from fixed `element_object` components (prefix, suffix, brackets, empty/filled chars,
  percent, count, speed, ETA, message, scale, date-time, summary) and an allocatable `spinner(:)` array. `initialize`
  takes about 70 optional keyword arguments, one `<component>_string/_color_fg/_color_bg/_style` group per element
  plus the switches. Strings are `class(*)`, so callers may pass default, ASCII or UCS4 literals. There is no defined
  assignment: intrinsic assignment copies the bar, and the components' own defined assignment handles them.
- **Spinners** are chosen by a *key* passed as `spinner_string` (one of the frames, not always the first):
  `create_spinner` has a large `select case` mapping each key to a hard-coded frame sequence.
- **Rendering**: `update` decides whether the bar is due, then `update_rate` updates the smoothed rate and
  `build_frame` builds the line into `frame_` (UCS4, no control sequences). `render(element, plain)` drops the colours
  in log mode. `draw` writes `ESC[?25l` + `ESC[?7l` + frame + `ESC[K` + CR + `ESC[?7h`, wrapped for `position>0` in LF×p …
  `ESC[pA`. Autowrap is off only while a frame is written: an over-wide line is cut instead of wrapping into a copy
  per drawing (issue #10), and `write` text still wraps.
  `complete` handles 100 %: at position 0 it restores the cursor, writes a newline and `ESC[J`, then the date and
  summary lines; at position>0 it clears its own line. `write_message` (bound as `write`) clears the line, prints the
  text and redraws `frame_`.
- **Layout**: the bar line is a list of `token_object`s in `tokens_`, each a literal or a field with its own colours,
  and `build_frame` loops over them. `template=` is parsed by `parse_template`; without it, `default_layout` builds
  the 1.x line from the keywords. "Decorated" tokens carry 1.x separators (`' nnn%'`, `' ETA …'`), and the docs
  outputs prove the two paths draw the same bytes. Program fields are `field_object` extensions (in
  `forbear_field_object`, re-exported), added with `add_field` after `initialize` and resolved by name in `start`.
  Prefix and suffix tokens keep only colours: `build_frame` reads `self%prefix%string`/`self%suffix%string` at every
  drawing, so a program may change them while the bar runs (v1.6.0 copied them, and silently broke that).
  Mistakes stop the program: template syntax, field names, colour, style and spinner names.
- **Colour zones**: `bar_zones='limit:colour …'` (`parse_zones`) fills `zone_limit(:)`/`zone_char(:)`, copies of
  `filled_char` with another fg. Every lit cell of `bar_body` goes through `lit_cells` (runs of one zone), the partial
  block and the indeterminate pulse included; `cell_zone` gives a cell the first zone whose limit reaches its end edge.
  `bar_profile='ramp'` (`profile`, `PROFILE_RAMP`) gives each cell its own `RAMP_BLOCKS(ramp_level(cell, width))`,
  lit (`lit_cells`) or unlit (`unlit_cells`: `empty_char` colours, `black_intense` by default, blank in a log); it
  rejects `partial_blocks`. `pulse_trail` (indeterminate only, `parse_trail`, `trail_char(:)`) makes `scanner_body`
  draw a one-cell head plus the cells of the last drawings (`pulse_phase(pulse_ - d, width - 1)`), oldest first so
  that later ones win. `digits='segment'` (`segment_digits`) routes the percent, count, ETA and elapsed tokens through
  `numeral`: digits to `SEGMENT_DIGITS`, the leading blanks (the fixed-width padding, never the decoration, which
  `build_frame` now writes apart) to unlit `🯸`s in `digits_unlit_color`, plain in a log. `theme` (`set_theme` inside
  `initialize`) only supplies defaults: every keyword goes through `pick(keyword, theme_default)`, so a keyword passed
  wins, and without a theme `pick` yields '' (the same as absent). Colours may be FACE 24-bit `#rrggbb`; `scripts/ansi_screen.py` keeps `38;2;r;g;b` whole
  (its zeros are no resets).
- **Modes**, resolved once in `initialize`: interactive comes from the `interactive` keyword, else
  `FORBEAR_INTERACTIVE`, else `is_terminal(output_unit)`. That calls C `isatty` through `iso_c_binding`, and only
  `output_unit`→fd 1 and `error_unit`→fd 2 can be terminals. `FORBEAR_DISABLE` (≠0) forces disabled. A
  non-interactive bar at position>0 is disabled.

### Non-obvious behaviour in `update`

- The run state lives in trailing-underscore components (`progress_drawn_`, `fraction_drawn_`, `rate_`,
  `rate_samples_`, `tic_`, `tic_start_`, `spinner_count_`, `date_time_start_`, `is_complete_`, `frame_`). `start`
  resets it and takes the start time. Never reintroduce `save` locals: they would be shared by every bar.
- Progress is `(current - min_value)/(max_value - min_value)`, clamped to [0, 1] and truncated with a 1e-9 % tolerance,
  so 100 % means done. Clamping keeps `REPEAT` counts non-negative. An empty range completes at `start`, and `start`
  locks *before* its first update so that this completion can unlock. Once complete, `update` returns until the next
  `start`.
- When a drawing is due, on a terminal:
  - 0 % and 100 % are always drawn;
  - otherwise at least `min_interval` must have passed since the last drawing (default 0.1 s; the
    `FORBEAR_MIN_INTERVAL` variable replaces the default);
  - with `frequency>1`, progress must also have entered a new multiple of it.

  In a log, a line is written at every new multiple of 10 % (of `frequency`, if >1), with no time throttle.
- The speed is an exponential moving average, weight `smoothing` (0.3) on the latest inter-drawing rate.
  `smoothing=0` gives the mean since the start. The ETA is `(1-fraction)/rate_`.
- With `partial_blocks`, the partial cell takes the filled fg colour and the *empty* bg colour, so a track drawn with
  `empty_char_color_bg` has no seam. The glyphs are UTF-8 byte literals (`PARTIAL_BLOCKS`). Do not build them with
  `char(code, UCS4)`: gfortran writes UCS4 characters above 255 as `?` to non-UTF-8 units. The byte strings work
  because every terminal just receives the bytes.
- Every number in the line has a fixed width, so the line never shrinks and `ESC[K` only matters for messages. The
  speed (6 characters) and the scale labels (5) go through `compact_real(x, w)`, which uses the first form that fits:
  two decimals, one decimal, an integer, `m.me<n>`, `me<n>`. It writes `F32.d` plus `adjustl`, because gfortran's
  `F0.d` drops the leading zero. The ETA uses `hms` (8 characters, days beyond 100 h); the summary uses `duration`.
- The percent is written `(A,I3,A)` as `' nnn%'`: it always has its own leading space (count, speed, ETA too), so an
  element before it needs no trailing space. `hide_cursor=.false.` drops the hide/show sequences; the end still
  writes a newline and `ESC[J`.
- Any column count must use `display_width`, never `len`: strings hold UTF-8 byte by byte, so it skips continuation
  bytes (128–191). Wide characters (CJK, emoji) count as one column, a documented limit. Today only the scale
  indentation needs it.
- `finish` ends a running bar where it is (the last `current_`, kept by every `update`): it sets `is_complete_` before
  `build_frame`, draws, then calls `complete`; the summary rate uses `fraction_drawn_`, so it counts only what was done.
  `indeterminate=.true.` makes `measure` return what is done (`current - min_value`, not clamped above) as `fraction`
  and 0%: the body is a block bouncing one cell per drawing (`pulse_`), full once complete, an empty track in a log; a
  log writes only the start and `finish` lines. Percent, ETA and scale tokens are rejected in `initialize`.
- `update` stores `current_`/message and calls `draw_progress(force)`, which owns the due test, the drawing and the
  completion. `suspend` (terminal only) clears the line, shows the cursor, unlocks and sets `is_suspended_`: updates
  then only record; `resume` relocks and calls `draw_progress(force=.true.)`, completing there at 100%. In a log,
  `log_interval` > 0 also makes a line due when that many seconds passed since the last (`tic_`); `finish` writes an
  indeterminate end line only if it differs from the last line.
- `width=0` makes a spinner-only or counter-only display, with no bar body. `add_scale_bar` requires `width >= 22`
  and otherwise raises `error stop`.

## Tooling

- Every workflow listed by `fobis scaffold list` is a thin caller of a reusable workflow of `szaghi/fortran-toolchains`
  pinned at `@v1` (repo `~/fortran/fortran-toolchains`), rendered from the `fobos` `[scaffold]` section:
  `toolchain = linux-gnu` is the `gnu-16.2` image (gfortran 16.2, FoBiS, formal), where `ci.yml` (coverage), `docs.yml`,
  `fpm.yml` (`fpm = true`) and `docs-examples.yml` (`docs_examples = docs/examples`: `docs_examples.sh` must leave it
  unchanged) run; `matrix.yml` (`matrix = linux-gnu linux-oneapi linux-nvhpc linux-lfortran`) runs the project's
  `scripts/ci/matrix.sh` (`tests-<family>-debug`, then `scripts/run_tests.sh`) with gfortran 16.2, ifx 2026.2 and
  nvfortran 26.9 in their images (no compatibility floor: fortran-toolchains #2 rule 3). LFortran is in
  `NONBLOCKING_FAMILIES`: `scripts/ci/evaluate.sh` (mode `tests-lfortran`, against
  `scripts/ci/lfortran-known-failures.txt`, always exit 0) until that list is empty; its header names the bug in the
  way (UCS4 strings of the bar corrupted, not reduced yet). ci.yml's coverage runs `fobis rule --ex makecoverage-analysis`, which removes FACE's coverage
  data and calls `scripts/compute-coverage.sh` to write `docs/public/coverage.json` (`{"pct":"…"}`). That file is a
  generated artifact: do not commit it. The release tarball bundles FACE (the reusable
  `release.yml`'s `bundle-dependencies`), so the one-line installer `scripts/install.sh` fetches nothing.
- The docs mirror FLAP's layout. "Start here" and the reference live in `docs/guide/`, the tutorial
  (`manual/tutorial/NN-*.md`, 11 chapters) and the cookbook live in `docs/manual/`, and `docs/api/` is generated by `formal` from
  `docs/ford.md` and committed. Build the site with `cd docs && npm install && npm run docs:build`; the `predocs` hook
  regenerates the API first (`formal` currently links forbear's `UCS4` to FACE's: check `git diff docs/api`, and
  preview with `npx vitepress dev` to skip it). `config.mts` sets the es2022 target for both `build` and dev
  `optimizeDeps`, and pre-bundles `mermaid` in dev. Without these, the build fails, or the dev site is blank because
  the CommonJS dependencies of a newer mermaid reach the browser unbundled. The custom theme (`docs/.vitepress/theme/`) uses the Catppuccin Latte palette in light
  mode and Mocha in dark mode, the GIFs' palette, plus the `img.gif` style.
- Visual identity: "Shiro-nuki" (Sumi family), applied from the 2026-11-10 identity kit. The marks in `docs/public`
  (`logo*.svg`, `logo-nav*.svg`, `favicon*`, `icons/*.svg`, light and `-dark`) are generated geometry: never edit or
  recolour them by hand, and never use a light mark on a dark ground or the reverse. Below 48 px use `logo-nav*` or the
  favicons. One coloured stroke per mark ("the now", `--forbear-now`: `#179299` / `#94e2d5`). The theme sets the
  VitePress ground, text and divider colours from the kit's tokens. The light link colour is `#1756d6`, not Latte's
  `#1e66f5` (4.3:1 fails AA). Buttons use `#137a80` / `#94e2d5`. There are no gradients and no hero halo. The hero
  name is Shippori Mincho 800 and the body is Inter, both from Google Fonts. Keep `Forbear Segments` first in the
  mono stack.

Releases: run `scripts/release.sh --patch|--minor|--major|vX.Y.Z` from `master`. It regenerates `CHANGELOG.md`
with git-cliff, writes `VERSION` (and the `fpm.toml` version, if the manifest declares one), commits, tags and
pushes. The tag push triggers `release.yml`. The install instructions (README, `guide/install.md`) follow
`master`, never a tag: a release needs no docs commit. Existing tags go up to `v1.9.0` (the 1980s dashboard looks: `#rrggbb` via FACE v1.1.17, `bar_zones`, `bar_profile`, `pulse_trail`, `digits`, `theme`); v1.8.0 brought `suspend`/`resume`, `log_interval`; v1.7.1 made prefix and suffix changeable while running again; v1.7.0 brought `finish` and indeterminate bars (#8); v1.6.1 cut lines wider than the terminal (#10); v1.6.0 brought templates, program fields and loud name errors; v1.4.0 brought the seven 2026 features and the compiler matrix, v1.5.0 `hide_cursor`.
