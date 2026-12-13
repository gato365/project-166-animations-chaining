# animatedplyr2

Add `animate()` to the end of a dplyr pipeline and watch every step of it.

```r
library(dplyr)
library(animatedplyr2)

df |>
  select(mpg, hp, wt) |>
  mutate(kpl = 0.425 * mpg) |>
  filter(hp > 100) |>
  filter(wt < 3) |>
  animate()
```

The pipeline runs as it normally would. `animate()` keeps each intermediate
data frame, works out what each step did to the rows, columns and groups, and
draws it as an interactive animation: below the code chunk in Quarto and
R Markdown documents, in the Viewer pane at the console.

The player has play/pause, previous/next transformation, previous/next
frame, restart and a speed control. It shows the line of code being
animated, the step number, and the data's dimensions before and after the
step. The **Data** tab shows the input and output of any step.

This is the next generation of
[animatedplyr](https://github.com/gato365/project-165-animations), which
animates one verb at a time. The two are separate packages and can be
installed side by side; that repository is unchanged by this one.

## Install

```r
# install.packages("remotes")
remotes::install_github("gato365/project-166-animations-chaining")
```

## What it handles

* Both pipes, `|>` and `%>%`, and plain nested calls.
* Any number of steps, any order, the same verb repeated.
* Grouped data: `group_by()` followed by `summarise()` is shown as groups
  forming and then collapsing; grouped `filter()`, `mutate()` and
  `arrange()` keep their group markers.
* `select()`, `filter()`, `mutate()`, `arrange()` with `desc()`,
  `group_by()`, `summarise()`, and also verbs that were never specifically
  programmed, such as `rename()`, `relocate()`, `distinct()`, `count()`,
  `slice_max()` and `head()`. Steps are animated from the difference between
  their input and output, not from a per-verb script.
* Steps that bring in a second table: every dplyr join (`inner_join()`,
  `left_join()`, `right_join()`, `full_join()`, `semi_join()`, `anti_join()`,
  `cross_join()`, `nest_join()`), `bind_rows()` and `bind_cols()`. The other
  table is drawn beside the data, with the matching columns highlighted and
  each of its rows marked as matched, added or unused.
* Missing values, duplicate rows, empty and one-row data, steps that change
  nothing, and steps that fail (`animate(on_error = "show")`).

```r
anim <- mtcars |> filter(mpg > 25) |> select(mpg, hp) |> animate()

pipeline_result(anim)    # the final data frame
pipeline_steps(anim)     # every intermediate data frame
pipeline_summary(anim)   # rows and columns in and out of each step
```

## What it does not handle

The main ones; the full list is in [docs/limitations.md](docs/limitations.md).

* `animate()` sees only the pipeline written in the same expression. Steps
  saved to a variable earlier are not shown.
* Each step's code is evaluated twice, once for the result and once to trace
  rows. Results are unaffected, but side effects happen twice.
* Reshaping verbs such as `pivot_longer()` are shown as before and after
  only.
* Large data is sampled for drawing. Dimensions and the Data tab are always
  the real ones.
* Display inside the RStudio and Positron editors has not been tested, only
  rendered HTML documents and a headless browser.

## Documentation

Vignettes, in `vignettes/`:

| | |
|---|---|
| `single-transformations` | one verb at a time |
| `short-pipelines` | a few steps, both pipes, getting the data back |
| `long-pipelines` | eight and twelve steps |
| `grouped-transformations` | `group_by()`, `summarise()`, `.by`, `count()` |
| `edge-cases` | missing values, duplicates, empty results, errors, large data |
| `how-it-works` | capture, diff, the R-to-JavaScript payload, the player, display |
| `extending` | supporting more verbs with `register_verb()` |

Design notes, in `docs/`:

* [architecture.md](docs/architecture.md): what was reused from
  animatedplyr, the approaches considered for capturing a chain, and the
  reasons for the choices made.
* [limitations.md](docs/limitations.md)

## Development

```r
devtools::load_all()
devtools::test()     # the browser test needs Chrome; the frame tests need V8
devtools::check()
```

## License

MIT
