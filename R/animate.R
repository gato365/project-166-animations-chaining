# =============================================================================
# R/animate.R -- the user-facing function and how it prints
# =============================================================================

#' Animate a dplyr pipeline
#'
#' Put `animate()` at the end of a pipeline to see every transformation in it,
#' one step at a time. The pipeline runs exactly as it would without
#' `animate()`; each intermediate data frame is kept, compared with the one
#' before it, and drawn as an interactive animation.
#'
#' In a Quarto or R Markdown document the animation appears below the code
#' chunk. At the console it opens in the Viewer pane.
#'
#' @section What is captured:
#' `animate()` sees the pipeline written in the same expression as the call,
#' with either pipe (`|>` or `%>%`). Work done earlier and saved in a variable
#' is not visible to it:
#'
#' ```r
#' small <- mtcars |> filter(mpg > 25)   # not captured
#' small |> select(mpg, hp) |> animate() # one step: select()
#' ```
#'
#' @param .data A pipeline ending in a data frame. Normally supplied by the
#'   pipe.
#' @param max_rows,max_cols The most rows and columns to draw for a step.
#'   Larger data is sampled so that removed, kept, new and changed parts are
#'   all visible; the true dimensions are always reported.
#' @param inspect_rows How many rows of each intermediate data set to embed
#'   for the Data tab.
#' @param speed Starting playback speed; `1` is normal, `2` is twice as fast.
#' @param autoplay Start playing as soon as the animation is shown?
#' @param on_error What to do when a step fails. `"stop"` (default) raises
#'   the error, naming the step. `"show"` animates the steps that worked and
#'   displays the error at the failing step.
#' @param width,height Size of the widget (CSS units or pixels). The default
#'   height is chosen from the number of steps and rows.
#'
#' @return An htmlwidget of class `"animatedplyr2"`. Use [pipeline_result()]
#'   to get the final data frame and [pipeline_steps()] for every
#'   intermediate one.
#' @export
#'
#' @examples
#' library(dplyr)
#'
#' mtcars |>
#'   select(mpg, hp, wt) |>
#'   mutate(kpl = 0.425 * mpg) |>
#'   filter(hp > 100) |>
#'   arrange(desc(kpl)) |>
#'   animate()
#'
#' mtcars |>
#'   group_by(cyl) |>
#'   summarise(n = n(), mean_mpg = mean(mpg)) |>
#'   animate()
animate <- function(.data, max_rows = 10, max_cols = 6, inspect_rows = 100,
                    speed = 1, autoplay = FALSE,
                    on_error = c("stop", "show"),
                    width = NULL, height = NULL) {
  on_error <- match.arg(on_error)
  max_rows <- .count_arg(max_rows, "max_rows", 2L)
  max_cols <- .count_arg(max_cols, "max_cols", 2L)
  inspect_rows <- .count_arg(inspect_rows, "inspect_rows", 0L)
  if (!is.numeric(speed) || length(speed) != 1L || is.na(speed) || speed <= 0) {
    rlang::abort("`speed` must be a single positive number.")
  }

  quo <- rlang::enquo(.data)
  expr <- rlang::quo_get_expr(quo)
  env <- rlang::quo_get_env(quo)
  if (identical(expr, quote(.))) {
    found <- .find_magrittr(sys.calls(), sys.frames(), sys.parents())
    if (!is.null(found)) {
      expr <- found$expr
      env <- found$env
    }
  }

  cap <- .capture(expr, env, on_error = on_error)
  x <- .build_payload(cap, env, max_rows, max_cols, inspect_rows,
                      speed = speed, autoplay = isTRUE(autoplay))

  if (is.null(height)) {
    drawn <- max(vapply(x$steps, function(s) {
      max(length(s$before$rows), length(s$after$rows),
          vapply(s$others, function(o) length(o$table$rows), numeric(1)))
    }, numeric(1)))
    height <- 250 + min(length(x$steps), 10) * 24 + (drawn + 1) * 34
    height <- max(420, min(height, 900))
  }
  w <- htmlwidgets::createWidget(
    name = "animatedplyr2", x = x, width = width, height = height,
    package = "animatedplyr2",
    sizingPolicy = htmlwidgets::sizingPolicy(
      defaultWidth = "100%", padding = 0,
      viewer.fill = TRUE, browser.fill = TRUE, knitr.figure = FALSE
    )
  )
  w$pipeline <- cap
  w
}

.count_arg <- function(x, name, min) {
  if (!is.numeric(x) || length(x) != 1L || is.na(x) || x < min) {
    rlang::abort(paste0("`", name, "` must be a single number >= ", min, "."))
  }
  as.integer(x)
}

# In documents that are not HTML (PDF, Word) there is nothing to play. knitr
# takes a screenshot of the widget when webshot/webshot2 is installed; when it
# is not, this method prints a table of the steps instead of failing.
#' @exportS3Method knitr::knit_print
knit_print.animatedplyr2 <- function(x, ...) {
  if (knitr::is_html_output()) return(NextMethod())
  tab <- pipeline_summary(x)
  knitr::asis_output(paste(c(
    "", knitr::kable(tab, format = "pipe"), "",
    "*Interactive animation available in HTML output.*", ""
  ), collapse = "\n"))
}

#' Use an animation in a Shiny app
#'
#' @param outputId Output variable to read from.
#' @param width,height CSS sizes.
#' @param expr An expression that returns the result of [animate()].
#' @param env The environment in which to evaluate `expr`.
#' @param quoted Is `expr` a quoted expression?
#'
#' @return Shiny output and render functions.
#' @export
animatedplyrOutput <- function(outputId, width = "100%", height = "560px") {
  htmlwidgets::shinyWidgetOutput(outputId, "animatedplyr2", width, height,
                                 package = "animatedplyr2")
}

#' @rdname animatedplyrOutput
#' @export
renderAnimatedplyr <- function(expr, env = parent.frame(), quoted = FALSE) {
  if (!quoted) expr <- substitute(expr)
  htmlwidgets::shinyRenderWidget(expr, animatedplyrOutput, env, quoted = TRUE)
}
