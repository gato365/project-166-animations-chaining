# Current limitations

## Capturing the pipeline

* **Only the expression that ends in `animate()` is captured.** Steps run
  earlier and saved to a variable are not visible. `x <- df |> filter(...)`
  followed by `x |> select(...) |> animate()` animates one step.
* **A function must take the data as its first argument to be a step.**
  `bind_rows(a, b)`, `tibble(...)`, `read.csv(file)` and similar become part
  of the source instead.
* **A step must return a data frame.** A pipeline ending in `pull()` or a
  model fit raises an error naming that step.
* **Database and other lazy tables are not animated.** Steps on a `tbl_lazy`
  before `collect()` are folded into the source.
* **`animate()` shares its name with `gganimate::animate()`.** With both
  packages attached, call `animatedplyr2::animate()`.
* **Anonymous functions and `{ }` blocks on the right of `%>%`** are run as
  steps, but are labelled with their full source text.

## Row tracking

* **Each step's expressions are evaluated more than once.** To trace rows,
  a step is replayed on a copy of its input, and `filter()` conditions are
  evaluated again to explain removed rows. The random-number state is saved
  and restored, so random steps give the same result and the user's random
  stream is unaffected. Warnings and messages are raised once. But a step
  with other side effects (writing a file, incrementing a counter, calling
  an API) performs them more than once, and a slow step takes roughly twice
  as long.
* **If the random-number generator has never been used in the session,
  `animate()` initialises it.** This does not change any result.
* **When tracking is "inferred", identical rows can be paired arbitrarily.**
  This applies when the replay is not possible (for example `distinct()`
  with no arguments, or a filter on a condition that is random and not
  seeded). The set of rows shown as removed is one valid explanation, not
  necessarily the actual one. The animation shows a note when this happens.
* **Reshaping verbs are not tracked.** `pivot_longer()`, `pivot_wider()`,
  `separate_rows()` and others whose cells move between rows and columns
  are shown as before and after only.
* **A data frame that already has a column named `.animate_row_id`** is
  tracked by value matching only.
* **`rowwise()` data** is handled as one group per row in summaries; other
  rowwise steps are tracked as ordinary rows.

## What is drawn

* **Large data is sampled.** At most `max_rows` rows and `max_cols` columns
  are drawn per step. Dimensions, counts and the Data tab refer to the full
  data.
* **Consecutive steps may draw different rows.** Each step picks the rows
  that show what that step did. Rows drawn in the previous step are
  preferred, but a row can appear or disappear from the picture between
  steps without having been added or removed. The "Not drawn" line under
  the table is the cue.
* **The Data tab embeds only the first `inspect_rows` rows** (default 100)
  of each intermediate data set, to bound the size of the document.
* **Document size grows with the number of steps and of animations.**
  Each step stores its drawn sample and up to `inspect_rows` rows.
* **Numbers are shown to four significant digits.**
* **Column reordering is not animated as movement**; columns jump to their
  new positions and the caption says so.
* **Nested and list columns** are shown as a type placeholder such as
  `<int>`.
* **The appearance is fixed.** There is no theming API yet, and no dark
  theme: the player keeps its own light colours inside a dark document.

## Where it displays

Verified in this repository's tests or by rendering:

| Where | Result |
|---|---|
| R Markdown rendered to HTML | Animation appears directly below the chunk (tested) |
| Quarto rendered to HTML | Animation appears directly below the chunk (rendered by hand, see below) |
| Standalone HTML via `htmlwidgets::saveWidget()` | Works; used by the browser test |
| Headless Chrome | All controls work (tested) |

Not verified, because they need an interactive IDE session:

| Where | Expected behaviour | Basis |
|---|---|---|
| RStudio, chunk output inline (`.Rmd`, `.qmd`) | Animation below the chunk | RStudio captures htmlwidgets printed in a chunk |
| RStudio console | Opens in the Viewer pane | htmlwidgets' `print()` method |
| Positron console | Opens in the Viewer pane | Same |
| Positron, Quarto inline output | Unknown | Positron's inline output for Quarto is turned on with the `quarto.inlineOutput.enabled` setting. Its documentation does not say whether HTML widgets are shown inline |
| Shiny | `animatedplyrOutput()` / `renderAnimatedplyr()` are provided | Standard htmlwidgets bindings; no test |

Other formats:

* **PDF and Word.** There is nothing to play. If `webshot` or `webshot2` is
  installed, knitr inserts a screenshot of the first frame; otherwise a
  table of the steps is printed.
* **Animations need JavaScript.** Viewers that strip scripts, such as
  GitHub's file preview and most email clients, show nothing.

## Not yet built

* Export to GIF or video.
* Theming.
* Editing the code from the animation and re-running it.
* Comparing two versions of a pipeline.
