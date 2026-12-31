<!-- ai-config:begin (managed by Morrison-Lab/ai-config scripts/wire-repo-config.py) -->
## Cross-project agent rules (ai-config)

This repository follows the maintainer's cross-project agent rules in
[Morrison-Lab/ai-config](https://github.com/Morrison-Lab/ai-config).
If your harness has not already loaded them (Claude Code loads them through
the ai-config plugin), read
[AGENTS.md](https://github.com/Morrison-Lab/ai-config/blob/main/AGENTS.md)
before starting work, and follow it alongside this file.
This file's own instructions add to those rules, and win only where they are
more specific.
<!-- ai-config:end -->

## This repository

cie, *Causal Inference in Epidemiology*, is a [Quarto](https://quarto.org/) website of lecture notes,
published at <https://morrison-lab.github.io/cie/>.
It assumes the lab's math, probability, and statistics notes;
ai-config's [`course-sequence.md`](https://github.com/Morrison-Lab/ai-config/blob/main/shared/writing/course-sequence.md)
says which site comes before which.

- The chapters are the `.qmd` files at the root that `_quarto-website.yml` lists under `render:`.
  Add a new chapter there, to the navbar's "Chapters" menu, to the sidebar,
  and to the guide on the home page, `index.qmd`.
- `definitions/` holds one unit per file, each a single definition, example, exercise, or solution,
  named `_def-<term>.qmd`, `_exm-<term>.qmd`, `_exr-<slug>.qmd`, or `_sol-<slug>.qmd`.
  Theorems and longer sections are in `_thm-*.qmd` and `_sec-*.qmd` at the root.
  A chapter includes these units and separates its slides with `---`.
- `_chapter-formats.yml` holds the options of the slide, PDF, and Word versions of a chapter.
  A chapter's own front matter lists its formats and names each output file.
  The PDF build stops at a character that its fonts lack, instead of leaving a blank.
  Quarto then names a `.log` file next to the page, whose "Missing character" line gives the character.
  Use math for a Greek letter or other symbol, or map the character in the `newunicodechar` block of this YAML file.
- `resources.csv` holds the resource lists of the home page, one resource per row.
- `references/references.bib` is the bibliography.
- `tools/` holds the R functions that chapters load, a folder per topic, and the pre-render scripts.
  `DESCRIPTION` lists the R packages that the pages need.

## Writing a chapter

The lab's rules for lecture notes are in [*Principles of Scientific Writing*](https://morrison-lab.github.io/psw/),
and ai-config's [`lecture-conventions.md`](https://github.com/Morrison-Lab/ai-config/blob/main/shared/writing/lecture-conventions.md)
links the ones that agents need most, with some of its own.
Read that file and [`notes-content-rules.md`](https://github.com/Morrison-Lab/ai-config/blob/main/shared/writing/notes-content-rules.md)
before you write or review a page here.
Change a rule there, not in this file.

The rules that a change to cie meets most often are these:

- [Give each defined term its own div](https://morrison-lab.github.io/psw/chapters/note-units.html#give-each-defined-term-its-own-div),
  and follow it with an example.
- [Pair each exercise with its solution](https://morrison-lab.github.io/psw/chapters/exercises.html#pair-each-exercise-with-its-solution).
- [Use real data and compute every number](https://morrison-lab.github.io/psw/chapters/teaching-illustrations.html#use-real-data-and-compute-every-number)
  in a chunk or inline code.
- [Show each idea applied and in a figure](https://morrison-lab.github.io/psw/chapters/teaching-illustrations.html#show-each-idea-applied-and-in-a-figure).
  An example with nothing to plot says so in a `<!-- no-figure: reason -->` comment.

What is specific to cie:

- **Math:** each chapter includes `latex-macros/macros.qmd` once, before its first math.
  Use its macros, such as `\potout{\predvar}` for a potential outcome.
  Add a missing one in [`Morrison-Lab/macros`](https://github.com/Morrison-Lab/macros), not in a chapter.
- **Links between chapters:** link a definition or result by its page and id,
  as in `[confounder](confounding.qmd#def-confounder)`.
- **Prerequisites:** link a definition from the math, probability, or statistics notes by its full address,
  and do not define it again here.
- **Definitions shared with [win](https://morrison-lab.github.io/win/) and [rme](https://morrison-lab.github.io/rme/):**
  each site keeps its own copy, and the copies link to each other
  (Ezra, 2026-12-22, [#113](https://github.com/Morrison-Lab/cie/issues/113)).
  <!-- repo-only: "Keep copies, cross-link them", chosen on a card about cie, win, and rme -->
  Put the links in a `::: {.notes}` div after the definition, and say how the other site's version differs.
- **Alt text with numbers:** compute them in the figure's chunk,
  as ai-config's [`alt-text` skill](https://github.com/Morrison-Lab/ai-config/blob/main/skills/alt-text/references/quarto.md) shows.
  [knitr evaluates `fig.alt` after the chunk](https://yihui.org/knitr/options/#package-options), so the text can use its results.
- **Citations:** cite each claim where you make it, with the most specific source,
  as [`.github/copilot-instructions.md`](.github/copilot-instructions.md) says.

## Checking a change

- `git submodule update --init latex-macros` fetches the macros, which every chapter needs.
- `quarto render <chapter>.qmd --to html` renders one chapter;
  render each other format in its front matter too when you change math, a table, or a figure.
- `.github/workflows/content-checks.yml` runs the lab's content checks on the lines that a pull request adds.
  `.github/content-checks.yml` holds their settings for cie.
  Fix a finding, or mark a false alarm with the check's own `allow` comment and a reason.

## Shared files

`dependency-graph.js`, `tools/build_dependency_graph.py`, its test, `offwhite.scss`, `theme-picker.html`,
`tools/install-extensions.py`, and `tools/install_extensions/`
are copies of files that Morrison-Lab/gha and Morrison-Lab/qwt own.
Edit them there, not here:
`.github/workflows/sync-site-scaffolding.yml` brings each change in by pull request.
