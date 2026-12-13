# Architecture and design decisions

This document records what was found in the existing package, which
approaches were considered for chaining, what was chosen, and why. For a
walk-through of the running system see `vignettes/how-it-works.Rmd`; for what
does not work see `docs/limitations.md`.

## 1. Starting point: animatedplyr 0.1.0 (project 165)

Repository: <https://github.com/gato365/project-165-animations>. That
repository is the JOSS version and is **not modified** by this project. This
project is a separate package with a different name (`animatedplyr2`), so
both can be installed and loaded together.

What 0.1.0 does:

* One exported animator per verb: `animate_filter()`, `animate_select()`,
  `animate_mutate()`, `animate_arrange()`, `animate_group_summarize()`, and
  a `with_animation(data, verb(...))` wrapper. Each handles one verb call.
* Each animator computes a `before`/`after` pair on a random sample (at most
  5 rows by 4 columns), builds a JSON payload, and pastes it into one HTML
  string containing its own `<style>` and `<script>` (`R/render.R`).
* The JavaScript has one hard-coded four-step storyboard per verb, selected
  by `if (PAYLOAD.verb === "filter") ...`.
* Output is an `htmltools::HTML` string with a `print()` method that opens
  the Viewer.

Why that design cannot be extended to chains as it stands:

| 0.1.0 | Obstacle for chaining |
|---|---|
| The animator *is* the verb call | A chain needs the animation to follow ordinary dplyr code, not replace it |
| One storyboard per verb, in JS | Every new verb, and every combination, needs new JS |
| A fresh random sample per call | Consecutive steps would show unrelated rows |
| `mutate` animates one new column; `filter` one condition | Real pipelines use several |
| Template + `gsub()` per animation | No shared code between animations on a page; no channel for several steps |
| Verified against payload strings | No check that what is drawn matches the data |

## 2. What was reused, and what was replaced

| From 0.1.0 | Status here |
|---|---|
| Cell formatting in R, strings only to JS (`.fmt_cell`) | Reused, vectorised (`R/utils.R`). `NA` is now sent as JSON `null` so it can be styled |
| Sampling for the story: always show kept and dropped rows, and the columns the verb reads (`R/sampling.R`) | Idea reused; rewritten to be deterministic and driven by the diff (`R/payload.R`) |
| "N rows / M cols not shown" disclosure | Reused |
| Keep / drop / new colour language; rows collapsing with a CSS transition | Reused (`style.css`) |
| Group boxes coloured per group, with a count badge | Reused as row stripes and a count tag |
| Edge-case callouts (nothing filtered, already sorted, ...) | Reused as notes, now shown alongside the animation rather than instead of it |
| Hand-built test fixtures (`toy_df`, `nasty_df`) | Reused |
| `</script>` escaping of the payload | Replaced by htmlwidgets' own JSON embedding |
| Per-verb animators and `with_animation()` | Replaced by `animate()` |
| Per-verb JS storyboards | Replaced by frames built from a diff |
| `animate_config()` theming, `animate_studio()` Shiny app, GIF export | Not carried over (see section 7) |

## 3. Capturing a chain: approaches considered

The requirement is standard dplyr syntax plus one `animate()` at the end. A
data frame arriving at `animate()` carries no history, so the history has to
come from somewhere else.

**A. Read the unevaluated pipe expression (chosen).** `df |> f() |> g() |>
animate()` is parsed as `animate(g(f(df)))`, and lazy evaluation hands
`animate()` that call unevaluated. Take it apart, evaluate each layer once.
For `%>%`, recover the expression from the call stack.

* For: standard syntax with nothing else to load or call; no dplyr functions
  are masked or modified; works for any data-first function; each step is
  evaluated by the real function, so results are dplyr's own.
* Against: only the pipeline in the same expression is visible.

**B. A tracked data-frame class.** `df |> track() |> ... |> animate()`, with
a subclass that records each verb in an attribute.

* Against: needs an extra call, so it is not standard syntax; needs a method
  per verb, or reliance on `dplyr_reconstruct()`, which not all verbs call;
  attributes are dropped by many operations; the subclass can change how
  other packages treat the data.

**C. Masking dplyr's verbs (the tidylog approach).** Export `filter()`,
`select()` and so on from this package, each recording before calling dplyr.

* Against: one wrapper per verb, which is the per-verb design this project
  is meant to leave; load order decides which `filter()` runs; records
  history for every pipeline in the session, wanted or not.

**D. `trace()` on dplyr's functions.**

* Against: modifies another package's namespace globally; fragile across
  dplyr versions; hard to scope to one pipeline.

**E. Parse the chunk's source text in a knitr hook.**

* Against: only works inside knitr; would re-run the code from text,
  separately from the user's own run.

A is the only option that needs no change to how the user writes or loads
anything. Its one limitation is narrow and easy to explain, and B could be
added later as an opt-in for the saved-variable case without changing
anything downstream, because every approach produces the same thing: a list
of (code, input, output).

### Details of approach A

* **What counts as a step.** A call whose function's first formal argument
  is one of `.data`, `data`, `x`, `.x`, `.tbl`, `tbl`, `df`, `_data`. The
  function is looked up in the caller's environment, so namespaced calls
  (`dplyr::filter()`) and user-defined verbs work. Functions that do not
  take the data first (`tibble(...)`, `read.csv(file)`) end the unwinding
  and become part of the source. Verbs registered with `other = "..."`
  (`bind_rows()`, `bind_cols()`) take every table in `...`; their first
  unnamed argument is the data.
* **Where the source starts.** At the first point in the chain that yields a
  data frame. Anything before it is folded into the source expression.
* **Evaluation.** In a child of the caller's environment, so variables used
  in the pipeline resolve as they normally would.
* **Errors.** By default a failing step raises an error naming the step,
  with dplyr's own error as its parent. `on_error = "show"` keeps the
  successful steps and displays the error in the animation.

## 4. Is general dplyr support feasible?

Yes, with a defined boundary. The decision that makes it possible is to
describe a step by its **effect on the data** rather than by its name.

Every one of the six core verbs, and most others, has an effect that is some
combination of:

* rows removed, rows reordered, rows added or copied;
* columns removed, added, changed, renamed, moved;
* grouping changed;
* groups of rows collapsed into single rows.

`R/diff.R` computes exactly that from the input and output data frames. The
JavaScript builds an animation phase for each component that is present. So
`filter` (rows removed), `arrange` (rows reordered), `slice_max` (both),
`transmute` (columns removed and added), `distinct`, `rename`, `relocate`,
`head`, `left_join`, `count` and so on are all animated by the same code.

Row provenance is the hard part, and is worked out by a cascade:

1. **Shadow replay.** Run the step again on the input plus a row-id column.
   If the column survives and the rest equals the real output, provenance is
   exact. The RNG state is saved and restored around the replay so that
   random steps (`slice_sample()`) draw the same rows both times.
2. **Identity.** Same row count and every shared column unchanged (or the
   verb is registered as row-preserving).
3. **Value matching.** If the output's columns all exist in the input, match
   each output row to the earliest unused identical input row.
4. **Collapse.** Match output rows to groups of input rows by key columns
   (the input's grouping, a `.by` argument, or inferred).
5. **Unknown.** Show before and after, with a note.

What per-verb knowledge remains is in `R/registry.R` and is small: a one-word
row hint for verbs where the data alone is ambiguous, the names of any
arguments that hold further tables, and optional wording. Twenty-six verbs
are registered; the row hint matters for about six of them.

**Steps that read a second table** (the joins, `bind_rows()`, `bind_cols()`)
use the same cascade with one addition. The registry names the arguments
that hold the other tables (`other = "y"`, or `"..."`). Those are evaluated
once, and the shadow replay gives each of them an id column too, numbered
consecutively across tables. Every output row then has two origins: a row of
the pipeline's data, a row of another table, both (a match), or only one (an
unmatched row kept by a left, right or full join, or a row appended by
`bind_rows()`). Filtering joins do not carry the other table into their
output, so for those the step is replayed once more as an inner join to
learn which of its rows matched. The payload sends each other table with a
state per row (`match`, `new`, `unused`), and `core.js` attaches it to every
frame of the step except the last, which shows the result alone. Only the
matching columns (`by`) and the captions are join-specific, and both live in
the registry.

The boundary: verbs that move cells to different rows *and* columns
(`pivot_longer()`, `pivot_wider()`) are not expressible in this vocabulary
and fall through to "unknown". See `docs/limitations.md`.

## 5. Display below the code chunk

The output is an htmlwidget rather than a raw HTML string. The reasons:

* knitr, Quarto, RStudio and Shiny already know how to place an htmlwidget;
  a raw `htmltools::HTML` string is handled less consistently by IDEs.
* JS and CSS are declared as a dependency, so a page with ten animations
  loads the code once. 0.1.0 repeated the whole script and stylesheet per
  animation.
* htmlwidgets does the JSON embedding and escaping.
* `htmlwidgets::saveWidget()` gives a standalone HTML file for free.

The cost is one more dependency (`htmlwidgets`, which brings `htmltools` and
`jsonlite`, both already used by 0.1.0).

The widget has a fixed height, computed from the number of steps and rows
drawn, and scrolls internally. A height that changed with every frame would
make the document jump while playing.

## 6. Testing strategy

"The final data is correct" and "the animation is correct" are different
claims, so they are tested separately (`tests/testthat/helper-fixtures.R`):

1. **Computation** (`expect_matches_dplyr`): every intermediate and final
   data frame is `identical()` to the result of plain dplyr.
2. **Description** (`expect_faithful_diff`): the recorded row origins,
   dropped rows, changed cells, renames and group members, applied to the
   input, reproduce the output.
3. **Payload** (`expect_payload_matches_data`): every cell sent to the
   browser equals the formatted value of the real data at that row and
   column, and the reported dimensions are the true ones.
4. **Frames** (`expect_faithful_frames`): `core.js` is loaded into V8 from
   R. For every step, the first frame shows the input, the last shows the
   output, the rows and columns marked for removal are exactly the ones that
   are gone, the table after the removal frame is exactly the survivors with
   their input values, and collapse frames assign each row to its real
   group with the real count.
5. **Browser** (`test-07-browser.R`): the widget is opened in headless
   Chrome, the table is read back from the DOM at the end of every step and
   compared with the data, and every control is exercised.

Splitting the JavaScript into a DOM-free `core.js` and a `player.js` exists
to make layer 4 possible.

The checks were themselves checked by breaking the code on purpose (dropped
rows left visible; final rows in the wrong order; row origins reversed). Each
change caused failures.

## 7. Not carried over from 0.1.0

* **`animate_config()` theming.** The player has a fixed appearance for now.
  CSS custom properties on `.ap2` are the intended hook.
* **`animate_studio()`.** It configured the theming above.
* **GIF export.** The static-frame mechanism in 0.1.0 relied on its
  four-step storyboards. The player exposes `go(step, frame)` on the widget
  element, which is what a new exporter would drive.

## 8. Layout of the code

```
R/capture.R    pipe expression -> evaluated steps
R/diff.R       (before, after) -> description of the step
R/registry.R   per-verb hints and wording; register_verb()
R/payload.R    choose what to draw; build the JSON
R/animate.R    animate(), widget creation, knitr/Shiny glue
inst/htmlwidgets/lib/animatedplyr2/
  core.js      step description -> frames (no DOM)
  player.js    frames -> DOM, controls
  style.css
```
