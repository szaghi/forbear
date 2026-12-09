<div align="center">

<picture>
  <source media="(prefers-color-scheme: dark)"  srcset="docs/public/logo-dark.svg">
  <source media="(prefers-color-scheme: light)" srcset="docs/public/logo.svg">
  <img src="docs/public/logo.svg" alt="forbear, an ink progress bar of moon-phase cells, the newest one lit in teal, on squared paper" width="320">
</picture>

#### *Progress bars for long-running Fortran programs*

### **For**tran (progress) **B**(**e**)**ar** environment

> Progress bars, spinners, ETA and messages in pure Fortran 2008: one object, three calls — `initialize`, `start`,
> `update`. On a terminal the bar animates in place; in the log of a batch job it writes clean lines. The `e` is mute:
> say *forbar*.

[![Version](https://img.shields.io/github/v/release/szaghi/forbear?label=version)](https://github.com/szaghi/forbear/releases)
[![CI](https://github.com/szaghi/forbear/actions/workflows/ci.yml/badge.svg)](https://github.com/szaghi/forbear/actions/workflows/ci.yml)
[![Matrix](https://github.com/szaghi/forbear/actions/workflows/matrix.yml/badge.svg)](https://github.com/szaghi/forbear/actions/workflows/matrix.yml)
[![Fortran](https://img.shields.io/badge/Fortran-modern-734f96?logo=fortran&logoColor=white)](https://fortran-lang.org/)
[![License: GPL v3](https://img.shields.io/badge/license-GPL%20v3-blue)](LICENSE.gpl3.md)
[![License: BSD-2](https://img.shields.io/badge/license-BSD--2--Clause-blue)](LICENSE.bsd-2.md)
[![License: BSD-3](https://img.shields.io/badge/license-BSD--3--Clause-blue)](LICENSE.bsd-3.md)
[![License: MIT](https://img.shields.io/badge/license-MIT-blue)](LICENSE.mit.md)

<div>
<table>
<tr>
<td><b>📊 Your layout, your fields</b><br><sub>One template lays the line out, <code>'{bar:30} {percent:yellow} ETA {eta}'</code>; a field of your own (extend <code>field_object</code>) shows the residual of your solver, or anything else. <a href="https://szaghi.github.io/forbear/manual/tutorial/09-templates">Layout templates</a></sub></td>
<td><b>⏱️ ETA, speed, count, summary</b><br><sub>A smoothed speed and the time to the end, the count of steps done, start and end time, a closing line with duration and throughput. <a href="https://szaghi.github.io/forbear/manual/tutorial/04-reports">What the bar reports</a></sub></td>
</tr>
<tr>
<td><b>💬 Talk while it runs</b><br><sub><code>bar%write</code> prints a line above the running bar; <code>update(message=)</code> shows the residual of the step at its end; <code>suspend</code>/<code>resume</code> let a library print freely. No broken lines. <a href="https://szaghi.github.io/forbear/manual/tutorial/06-terminal">Talking while the bar runs</a></sub></td>
<td><b>🪆 Nested and open-ended loops</b><br><sub>One bar per loop level, each on its own line with <code>position</code>; an <code>indeterminate</code> bar for a solver that runs until it converges; <code>finish</code> for a loop left early. <a href="https://szaghi.github.io/forbear/manual/tutorial/07-nested">Nested loops</a> · <a href="https://szaghi.github.io/forbear/manual/tutorial/10-unknown-ends">Unknown ends</a></sub></td>
</tr>
<tr>
<td><b>📜 Batch jobs and logs</b><br><sub>Not on a terminal, the bar writes a plain line every 10%: no carriage returns, no escape codes in your SLURM log, and a line every ten minutes with <code>FORBEAR_LOG_INTERVAL=600</code>. <code>FORBEAR_DISABLE=1</code> turns every bar off; <code>disabled=(rank /= 0)</code> under MPI. <a href="https://szaghi.github.io/forbear/manual/tutorial/08-logs">Batch jobs and logs</a></sub></td>
<td><b>🎨 Smooth, coloured, Unicode</b><br><sub>Eighth-of-a-cell partial blocks, 17 colours, 24-bit <code>#rrggbb</code> and 16 styles for every element through <a href="https://github.com/szaghi/FACE">FACE</a>, any Unicode string, 40 spinners. <a href="https://szaghi.github.io/forbear/guide/styling">Colours and styles</a> · <a href="https://szaghi.github.io/forbear/guide/spinners">Spinners</a></sub></td>
</tr>
<tr>
<td><b>🚘 A 1980s dashboard</b><br><sub>Lit and unlit segments, a redline (<code>bar_zones</code>), a rising tachometer (<code>bar_profile='ramp'</code>), a KITT scanner (<code>pulse_trail</code>), seven-segment numbers (<code>digits='segment'</code>), or all of it in one keyword: <code>theme='vfd'</code>, <code>'amber'</code>, <code>'kitt'</code>. <a href="https://szaghi.github.io/forbear/manual/tutorial/11-dashboard">A 1980s dashboard</a></sub></td>
<td><b>🛠️ Standard Fortran, small</b><br><sub>Fortran 2008, five modules and one small dependency (FACE, ANSI colours), fetched by <code>fobis fetch</code> or fpm. Tested on every push with gfortran 16.2, ifx 2026.2 and nvfortran 26.9. <a href="https://szaghi.github.io/forbear/guide/install">Installation</a></sub></td>
</tr>
</table>
</div>

<table>
<tr>
<td width="33%"><a href="https://szaghi.github.io/forbear/manual/tutorial/07-nested"><img src="docs/public/gifs/hero.gif" alt="a pretend CFD run: a mesh bar, then nested time-step and Newton bars, with checkpoints printed above, a residual and the ETA, and a closing summary"></a><br><sub><b>A (pretend) CFD run</b>: nested bars, messages above them, ETA and summary</sub></td>
<td width="33%"><a href="https://szaghi.github.io/forbear/manual/tutorial/11-dashboard"><img src="docs/public/gifs/dashboard.gif" alt="three bars at once: a blue-green segmented bar with a redline, an amber rising ramp, a red scanner, seven-segment numbers"></a><br><sub><b>A 1980s dashboard</b>: segments, a redline, a ramp, a scanner, seven-segment numbers</sub></td>
<td width="33%"><a href="https://szaghi.github.io/forbear/guide/spinners"><img src="docs/public/gifs/spinners.gif" alt="eighteen spinners animating, one per line"></a><br><sub><b>40 spinners</b>: eighteen of them, each a bar on its own line</sub></td>
</tr>
</table>

**[Full documentation](https://szaghi.github.io/forbear/)**: [start](https://szaghi.github.io/forbear/guide/) · [tutorial](https://szaghi.github.io/forbear/manual/tutorial/01-first-bar) · [cookbook](https://szaghi.github.io/forbear/manual/cookbook) · [reference](https://szaghi.github.io/forbear/guide/features) · [gallery](https://szaghi.github.io/forbear/#gallery) · [API](https://szaghi.github.io/forbear/api/)

</div>

---

## Quick start

```bash
git clone https://github.com/szaghi/forbear && cd forbear
fobis fetch                                                   # FACE
fobis build --mode static-gnu                                 # static/libforbear.a (FACE inside), modules in static/mod
fobis build --mode tests-gnu && bash scripts/run_tests.sh     # the tests, expected failures included
```

or install the latest release (the library, its modules and a pkg-config file, into `~/.local`; the release carries
FACE) with one line; the [installation page](https://szaghi.github.io/forbear/guide/install) has its options:

```bash
curl -fsSL https://github.com/szaghi/forbear/releases/latest/download/install.sh | bash
```

as a FoBiS dependency, in the `fobos` of your project (then `fobis fetch && fobis build`):

```ini
[dependencies]
deps_dir = src/third_party
FACE     = https://github.com/szaghi/FACE :: branch=master      # forbear's own dependency: fobis fetch is not transitive
forbear  = https://github.com/szaghi/forbear :: branch=master
```

or as an fpm dependency, in your `fpm.toml` (fpm fetches FACE too):

```toml
[dependencies]
forbear = { git = "https://github.com/szaghi/forbear", branch = "master" }
```

Initialize the bar, start it, update it at every step. This is a whole program:

```fortran
program minimal
!< The smallest progress bar: the default range is [0, 1].
use, intrinsic :: iso_fortran_env, only : R8P=>real64
use forbear, only : bar_object
implicit none
type(bar_object) :: bar ! the progress bar
real(R8P)        :: x   ! progress, in [0, 1]
integer          :: i   ! counter
integer          :: j   ! counter
real(R8P)        :: y   ! work result

x = 0._R8P
call bar%initialize(filled_char_string='+', prefix_string='progress |', suffix_string='|',  &
                    add_progress_percent=.true.)
call bar%start
do i = 1, 20
   x = x + 0.05_R8P
   do j = 1, 1000000
      y = sqrt(x) ! just spend some time
   enddo
   call bar%update(current=x)
enddo
if (y < 0._R8P) print *, y
endprogram minimal
```

```console
$ minimal
progress |++++++++++++++++++++++++++++++++| 100%
```

The [tutorial](https://szaghi.github.io/forbear/manual/tutorial/01-first-bar) grows this bar step by step, up to nested
loops, batch logs and a 1980s dashboard; the [cookbook](https://szaghi.github.io/forbear/manual/cookbook) has a short
recipe for each "how do I ...?"; the [reference](https://szaghi.github.io/forbear/guide/features) maps every keyword to
its page. Every example is a compiled, runnable program in [`docs/examples/src`](docs/examples/src), shown with its real
output in the documentation.

## Grows with your program

The same calls scale to what a solver needs: an ETA, the residual of every step at the end of the bar, checkpoints
printed above it. From [chapter 6 of the tutorial](https://szaghi.github.io/forbear/manual/tutorial/06-terminal),
where it runs:

```fortran
call bar%initialize(prefix_string='march ', bracket_left_string='[', bracket_right_string=']',  &
                    filled_char_string='#', empty_char_string='.', add_progress_percent=.true., &
                    message_color_fg='cyan', width=30, max_value=real(steps, R8P))
call bar%start
do step = 1, steps
   call advance
   residual = residual / 2._R8P
   if (mod(step, 10) == 0) then
      write(text, '(A,I0,A)') 'step ', step, ': solution saved'
      call bar%write(trim(text))                            ! a line above the bar
   endif
   write(text, '(A,ES9.2)') 'residual', residual
   call bar%update(current=real(step, R8P), message=trim(text)) ! the end of the bar line
enddo
```

## Authors

**[Stefano Zaghi](https://github.com/szaghi)**
> *Chief Yak Shaver & Serial Library Resurrector* — gave `initialize` eighty optional arguments to move a bar from left to right, then gave the bar a redline

Contributions are welcome: see the [Contributing](https://szaghi.github.io/forbear/guide/contributing) page.

## License

forbear is available under your choice of license:

| License | SPDX | File |
|---|---|---|
| GNU General Public License v3 | `GPL-3.0-or-later` | [LICENSE.gpl3.md](LICENSE.gpl3.md) |
| BSD 2-Clause | `BSD-2-Clause` | [LICENSE.bsd-2.md](LICENSE.bsd-2.md) |
| BSD 3-Clause | `BSD-3-Clause` | [LICENSE.bsd-3.md](LICENSE.bsd-3.md) |
| MIT | `MIT` | [LICENSE.mit.md](LICENSE.mit.md) |

The documentation site ships a 712-byte subset of Cascadia Mono, renamed "Forbear Segments", for the seven-segment
digits; it keeps its own license, the SIL Open Font License 1.1
([forbear-segments-OFL.txt](docs/public/fonts/forbear-segments-OFL.txt)).

© [Stefano Zaghi](https://github.com/szaghi)
