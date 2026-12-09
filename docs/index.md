---
layout: home

hero:
  name: forbear
  text: Progress bars for long-running Fortran programs
  tagline: "Fortran (progress) B(e)ar environment: Progress bars, spinners, ETA and messages in pure Fortran 2008: one object, three calls — <code>initialize</code>, <code>start</code>, <code>update</code>. On a terminal the bar animates in place; in the log of a batch job it writes clean lines. The <code>e</code> is mute: say <em>forbar</em>."
  image:
    light: /logo.svg
    dark: /logo-dark.svg
    alt: "forbear (Fortran (progress) B(e)ar environment), an ink progress bar of moon-phase cells, the newest one lit in teal, on squared paper"
  actions:
    - theme: brand
      text: Quick start
      link: /guide/install
    - theme: alt
      text: Tutorial
      link: /manual/tutorial/01-first-bar
    - theme: alt
      text: Cookbook
      link: /manual/cookbook
    - theme: alt
      text: Reference
      link: /guide/features
    - theme: alt
      text: API
      link: /api/
    - theme: alt
      text: View on GitHub
      link: https://github.com/szaghi/forbear

features:
  - icon:
      light: /icons/layout.svg
      dark: /icons/layout-dark.svg
      width: 44
      height: 44
    title: Your layout, your fields
    details: "One template lays the line out, '{bar:30} {percent:yellow} ETA {eta}'; a field of your own shows the residual of your solver, or anything else."
    link: /manual/tutorial/09-templates
    linkText: Layout templates
  - icon:
      light: /icons/eta.svg
      dark: /icons/eta-dark.svg
      width: 44
      height: 44
    title: ETA, speed, count, summary
    details: "A smoothed speed and the time to the end, the count of steps done, start and end time, a closing line with duration and throughput."
    link: /manual/tutorial/04-reports
    linkText: What the bar reports
  - icon:
      light: /icons/talk.svg
      dark: /icons/talk-dark.svg
      width: 44
      height: 44
    title: Talk while it runs
    details: "bar%write prints a line above the running bar, update(message=) shows the residual of the step at its end, suspend and resume let a library print freely: no broken lines."
    link: /manual/tutorial/06-terminal
    linkText: Talking while the bar runs
  - icon:
      light: /icons/nested.svg
      dark: /icons/nested-dark.svg
      width: 44
      height: 44
    title: Nested and open-ended loops
    details: "One bar per loop level, each on its own line; a bar for a solver that runs until it converges; finish for a loop left early."
    link: /manual/tutorial/07-nested
    linkText: Nested loops
  - icon:
      light: /icons/logs.svg
      dark: /icons/logs-dark.svg
      width: 44
      height: 44
    title: Batch jobs and logs
    details: "Not on a terminal, the bar writes a plain line every 10%: no carriage returns, no escape codes in your SLURM log; a line every ten minutes, if asked. One variable turns it off."
    link: /manual/tutorial/08-logs
    linkText: Batch jobs and logs
  - icon:
      light: /icons/colour.svg
      dark: /icons/colour-dark.svg
      width: 44
      height: 44
    title: Smooth, coloured, Unicode
    details: "Eighth-of-a-cell partial blocks, 17 colours, 24-bit #rrggbb and 16 styles for every element, any Unicode string, 40 spinners."
    link: /guide/styling
    linkText: Colours and styles
  - icon:
      light: /icons/dashboard.svg
      dark: /icons/dashboard-dark.svg
      width: 44
      height: 44
    title: A 1980s dashboard
    details: "Lit and unlit segments, a redline, a rising tachometer, a KITT scanner, seven-segment numbers, or all of it in one keyword: theme='vfd', 'amber' or 'kitt'."
    link: /manual/tutorial/11-dashboard
    linkText: A 1980s dashboard
  - icon:
      light: /icons/fortran.svg
      dark: /icons/fortran-dark.svg
      width: 44
      height: 44
    title: Standard Fortran, small
    details: "Fortran 2008, five modules and one small dependency (FACE, ANSI colours), fetched by fobis fetch or fpm. Tested on every push with gfortran 16.2, ifx 2026.2 and nvfortran 26.9."
    link: /guide/install
    linkText: Installation
---

<script setup>
import { VPTeamMembers } from 'vitepress/theme-without-fonts'

const authors = [
  {
    avatar: 'https://github.com/szaghi.png',
    name: 'Stefano Zaghi',
    title: 'Chief Yak Shaver & Serial Library Resurrector',
    desc: 'Gave initialize eighty optional arguments to move a bar from left to right, then gave the bar a redline.',
    links: [{ icon: 'github', link: 'https://github.com/szaghi' }],
  },
]
</script>

## Quick start

Initialize the bar, start it, update it at every step: this is a whole program.

<<< @/examples/snippets/minimal.f90

<<< @/examples/output/minimal.ansi{ansi}

Build it from the sources, install the latest release, or add it to the dependencies of your project:

::: code-group

```bash [From the sources]
git clone https://github.com/szaghi/forbear && cd forbear
fobis fetch                                                   # FACE
fobis build --mode static-gnu                                 # static/libforbear.a (FACE inside), modules in static/mod
fobis build --mode tests-gnu && bash scripts/run_tests.sh     # the tests, expected failures included
```

```bash [One-line installer]
# the latest release (FACE included) into ~/.local, usable through pkg-config
curl -fsSL https://github.com/szaghi/forbear/releases/latest/download/install.sh | bash
```

```ini [FoBiS dependency]
[dependencies]
deps_dir = src/third_party
FACE     = https://github.com/szaghi/FACE :: branch=master      # forbear's own dependency: fobis fetch is not transitive
forbear  = https://github.com/szaghi/forbear :: branch=master
```

```toml [fpm dependency]
[dependencies]
forbear = { git = "https://github.com/szaghi/forbear", branch = "master" }
```

:::

The [tutorial](/manual/tutorial/01-first-bar) grows this bar step by step, up to nested loops, batch logs and a 1980s
dashboard; the [cookbook](/manual/cookbook) has a short recipe for each "how do I ...?"; the
[reference](/guide/features) maps every keyword to its page; the [installation](/guide/install) page has every option
of every build.

## Gallery

Three recordings of real runs in a terminal, then every kind of output forbear draws, each the real output of a
program of the docs (at the end of the run or while running); each title leads to its recipe in the
[cookbook](/manual/cookbook).

### A (pretend) CFD run

![a pretend CFD run: a mesh bar, then nested time-step and Newton bars, with checkpoints printed above, a residual and the ETA, and a closing summary](/gifs/hero.gif){.gif}

[Nested bars](/manual/tutorial/07-nested), [messages above the bar](/manual/tutorial/06-terminal),
[ETA and summary](/manual/tutorial/04-reports). Every frame is drawn by forbear.

### A 1980s dashboard

Segments lit and unlit, a redline, a rising tachometer, a scanner and seven-segment numbers: `theme`, `bar_zones`,
`bar_profile`, `pulse_trail` and `digits`.

![three bars at once: a blue-green segmented bar with a redline, an amber rising ramp, a red scanner, seven-segment numbers](/gifs/dashboard.gif){.gif}

All of it in [chapter 11 of the tutorial](/manual/tutorial/11-dashboard).

### 40 spinners

Every spinner of forbear is a bar too: here eighteen of them, each one a bar on its own line.

![eighteen spinners animating, one per line](/gifs/spinners.gif){.gif}

The whole catalogue is in [Spinners](/guide/spinners).

### The bar

**[The smallest bar](/manual/cookbook#the-smallest-bar)**

<<< @/examples/output/minimal.ansi{ansi}

**[A bar over the steps of a loop](/manual/cookbook#a-bar-over-the-steps-of-a-loop)**

<<< @/examples/output/march_1.ansi{ansi}

**[A loop of many iterations](/manual/cookbook#a-loop-of-many-iterations)**

<<< @/examples/output/many.ansi{ansi}

**[A smooth bar](/manual/cookbook#a-smooth-bar)**

<<< @/examples/output/march_2s.ansi{ansi}

**[A Unicode bar](/manual/cookbook#a-unicode-bar)**

<<< @/examples/output/march_2u.ansi{ansi}

### Colours and dashboard looks

**[A coloured, solid bar](/manual/cookbook#a-coloured-solid-bar)**

<<< @/examples/output/march_3.ansi{ansi}

**[Exact colours, #rrggbb](/manual/cookbook#exact-colours)**

<<< @/examples/output/hex.ansi{ansi}

**[A redline: colours by position](/manual/cookbook#a-redline-colours-by-position)**

<<< @/examples/output/zones.ansi{ansi}

**[A rising ramp](/manual/cookbook#a-rising-ramp)**

<<< @/examples/output/ramp.ansi{ansi}

**[Seven-segment numbers](/manual/cookbook#seven-segment-numbers)**

<<< @/examples/output/digits.ansi{ansi}

**[Three dashboard themes](/manual/cookbook#a-dashboard-look-in-one-keyword)**

<<< @/examples/output/themes.ansi{ansi}

### What the bar reports

**[Percent, count, speed, ETA, scale, times, summary](/manual/cookbook#percent-count-speed-eta-scale-times-summary)**

<<< @/examples/output/march_4.ansi{ansi}

**[A prefix that names the phase](/manual/cookbook#a-prefix-that-names-the-phase)**

<<< @/examples/output/phases.ansi{ansi}

### Spinners and counters

**[A spinner next to the bar](/manual/cookbook#a-spinner-next-to-the-bar)**

<<< @/examples/output/march_5-bar.ansi{ansi}

**[A spinner alone](/manual/cookbook#a-spinner-alone)**

<<< @/examples/output/march_5-spinner.ansi{ansi}

**[A percentage alone](/manual/cookbook#a-percentage-alone)**

<<< @/examples/output/march_5-counter.ansi{ansi}

### Talking while the bar runs

**[Lines above the bar, a message at its end](/manual/cookbook#lines-above-the-bar-a-message-at-its-end)**

<<< @/examples/output/march_6.ansi{ansi}

**[Output of a library while the bar runs](/manual/cookbook#output-of-a-library-while-the-bar-runs)**

<<< @/examples/output/march_6p.ansi{ansi}

### Many bars

**[A bar for each loop of a nest](/manual/cookbook#a-bar-for-each-loop-of-a-nest)**

<<< @/examples/output/march_7-running.ansi{ansi}

**[Several bars one after another](/manual/cookbook#several-bars-one-after-another)**

<<< @/examples/output/sequence.ansi{ansi}

### Layouts and fields

**[A layout of your own](/manual/cookbook#a-layout-of-your-own)**

<<< @/examples/output/layout-running.ansi{ansi}

**[A field of your own](/manual/cookbook#a-field-of-your-own)**

<<< @/examples/output/march_9.ansi{ansi}

### Unknown ends

**[A loop of unknown length](/manual/cookbook#a-loop-of-unknown-length)**

<<< @/examples/output/march_10-running.ansi{ansi}

**[A scanner for a loop of unknown length](/manual/cookbook#a-scanner-for-a-loop-of-unknown-length)**

<<< @/examples/output/scanner.ansi{ansi}

**[Leaving a loop early](/manual/cookbook#leaving-a-loop-early)**

<<< @/examples/output/march_10.ansi{ansi}

### Logs, batch jobs and other units

**[A clean log in a batch job](/manual/cookbook#a-clean-log-in-a-batch-job)**

<<< @/examples/output/march_8-log.ansi{ansi}

**[A log line every so often](/manual/cookbook#a-log-line-every-ten-minutes)**

<<< @/examples/output/march_8l.ansi{ansi}

**[No bars at all](/manual/cookbook#no-bars-at-all)**

<<< @/examples/output/march_8-disabled.ansi{ansi}

**[The bar on standard error](/manual/cookbook#the-bar-on-standard-error)**

<<< @/examples/output/stderr-bar.ansi{ansi}

### Mistakes stop the program

**[A scale on a narrow bar](/manual/cookbook#percent-count-speed-eta-scale-times-summary)**

<<< @/examples/output/scale_narrow.ansi{ansi}

## Authors

<VPTeamMembers size="medium" :members="authors" />

Contributions are welcome: see the [Contributing](/guide/contributing) page.

## License

forbear is available under your choice of license:

| License | SPDX | File |
|---|---|---|
| GNU General Public License v3 | `GPL-3.0-or-later` | [LICENSE.gpl3.md](https://github.com/szaghi/forbear/blob/master/LICENSE.gpl3.md) |
| BSD 2-Clause | `BSD-2-Clause` | [LICENSE.bsd-2.md](https://github.com/szaghi/forbear/blob/master/LICENSE.bsd-2.md) |
| BSD 3-Clause | `BSD-3-Clause` | [LICENSE.bsd-3.md](https://github.com/szaghi/forbear/blob/master/LICENSE.bsd-3.md) |
| MIT | `MIT` | [LICENSE.mit.md](https://github.com/szaghi/forbear/blob/master/LICENSE.mit.md) |

This site ships a 712-byte subset of Cascadia Mono, renamed "Forbear Segments", for the seven-segment digits; it keeps
its own license, the SIL Open Font License 1.1
([forbear-segments-OFL.txt](https://github.com/szaghi/forbear/blob/master/docs/public/fonts/forbear-segments-OFL.txt)).

© [Stefano Zaghi](https://github.com/szaghi)
