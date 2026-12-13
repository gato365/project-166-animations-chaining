# =============================================================================
# R/capture.R -- turn an unevaluated pipe expression into evaluated steps
#
# The native pipe is pure syntax: `df |> f(a) |> g(b)` is parsed as
# `g(f(df, a), b)`. Because R evaluates arguments lazily, a function at the
# end of the pipe receives that whole nested call *unevaluated*. animate()
# takes it apart, evaluates the innermost expression, then replays each call
# once, keeping every intermediate result.
# =============================================================================

.PREV <- quote(.animate_prev)

# First-argument names that mark a function as "takes the data first".
.DATA_FORMALS <- c(".data", "data", "x", ".x", ".tbl", "tbl", "df", "_data")

.verb_name <- function(head) {
  if (is.symbol(head)) return(as.character(head))
  if (rlang::is_call(head, c("::", ":::")) && length(head) == 3L) {
    return(as.character(head[[3]]))
  }
  NULL
}

.is_plain_name <- function(x) {
  !is.null(x) && grepl("^[A-Za-z.][A-Za-z0-9._]*$", x) &&
    !x %in% c("function", "if", "for", "while", "repeat", "quote")
}

# Try to peel one data-first call off a nested expression. Returns
# list(step =, inner =) or NULL when `expr` is not a pipeline step.
.native_step <- function(expr, env) {
  if (!is.call(expr) || length(expr) < 2L) return(NULL)
  verb <- .verb_name(expr[[1]])
  if (!.is_plain_name(verb)) return(NULL)
  fn <- tryCatch(eval(expr[[1]], env), error = function(e) NULL)
  if (!is.function(fn) || is.primitive(fn)) return(NULL)
  first <- names(formals(fn))[1]
  if (is.null(first)) return(NULL)
  # bind_rows(...) and friends take every table in `...`: the first unnamed
  # argument is the data.
  in_dots <- identical(first, "...") && "..." %in% .verb_spec(verb)$other
  if (!first %in% .DATA_FORMALS && !in_dots) return(NULL)

  args <- as.list(expr)[-1]
  nms <- rlang::names2(args)
  pos <- if (first %in% nms) match(first, nms) else match("", nms)
  if (is.na(pos)) return(NULL)
  inner <- args[[pos]]
  if (rlang::is_missing(inner)) return(NULL)

  call <- expr
  call[[pos + 1L]] <- .PREV
  shown <- expr
  if (pos == 1L) {
    shown[[2]] <- NULL
  } else {
    shown[[pos + 1L]] <- quote(`_`)
  }
  list(
    step = list(verb = verb, call = call, code = .deparse1(shown), dot = FALSE),
    inner = inner
  )
}

# One right-hand side of a magrittr pipe.
.magrittr_step <- function(rhs) {
  code <- .deparse1(rhs)
  if (is.symbol(rhs) || rlang::is_call(rhs, c("::", ":::"))) {
    return(list(verb = .verb_name(rhs), call = as.call(list(rhs, .PREV)),
                code = paste0(code, "()"), dot = TRUE))
  }
  if (!is.call(rhs)) {
    rlang::abort(paste0("Can't interpret `", code, "` as a pipeline step."))
  }
  if (rlang::is_call(rhs, "{")) {
    return(list(verb = "{", call = rhs, code = code, dot = TRUE))
  }
  if (rlang::is_call(rhs, c("(", "function"))) {
    return(list(verb = "function", call = as.call(list(rhs, .PREV)),
                code = code, dot = TRUE))
  }
  args <- as.list(rhs)[-1]
  uses_dot <- any(vapply(args, identical, logical(1), quote(.)))
  call <- if (uses_dot) rhs else as.call(c(list(rhs[[1]], .PREV), args))
  list(verb = .verb_name(rhs[[1]]) %||% code, call = call, code = code,
       dot = TRUE)
}

# Split an expression into a source expression and an ordered list of steps.
.flatten_pipeline <- function(expr, env) {
  steps <- list()
  repeat {
    if (rlang::is_call(expr, "(") && length(expr) == 2L) {
      expr <- expr[[2]]
      next
    }
    if (rlang::is_call(expr, "%>%") && length(expr) == 3L) {
      steps <- c(list(.magrittr_step(expr[[3]])), steps)
      expr <- expr[[2]]
      next
    }
    st <- .native_step(expr, env)
    if (is.null(st)) break
    steps <- c(list(st$step), steps)
    expr <- st$inner
  }
  list(source = expr, steps = steps)
}

.eval_step <- function(step, value, env, extra = NULL) {
  e <- new.env(parent = env)
  for (nm in names(extra)) assign(nm, extra[[nm]], envir = e)
  assign(".animate_prev", value, envir = e)
  if (isTRUE(step$dot)) assign(".", value, envir = e)
  eval(step$call, e)
}

# Put a source expression back into a step's call (for display only).
.inline_source <- function(call, source_expr) {
  do.call(substitute, list(call, list(.animate_prev = source_expr)))
}

# When animate() is reached through magrittr, its argument is just `.`.
# Find the `%>%` call on the stack and recover the left-hand side from it.
.find_magrittr <- function(calls, frames, parents) {
  for (i in rev(seq_along(calls))) {
    cl <- calls[[i]]
    if (rlang::is_call(cl, "%>%") && length(cl) == 3L) {
      env <- if (parents[i] == 0L) globalenv() else frames[[parents[i]]]
      return(list(expr = cl[[2]], env = env))
    }
  }
  NULL
}

.capture <- function(expr, env, on_error = c("stop", "show"),
                     pipe = "|>") {
  on_error <- match.arg(on_error)
  flat <- .flatten_pipeline(expr, env)
  if (any(vapply(flat$steps, function(s) isTRUE(s$dot), logical(1)))) {
    pipe <- "%>%"
  }

  # Make sure the RNG has a state, so that steps which draw random numbers
  # can be replayed with the same draws when rows are traced (R/diff.R).
  if (is.null(.get_seed())) stats::runif(1)

  value <- eval(flat$source, env)
  source_expr <- flat$source
  steps <- flat$steps

  # The source is the first point in the chain that yields a data frame.
  # Anything before that is folded back into the source expression. When the
  # inner expression is just a name or a constant it is re-evaluated in place,
  # so functions that look at how their argument was written (for example
  # as.data.frame(v) naming a column "v") behave exactly as they normally do.
  while (!is.data.frame(value) && length(steps)) {
    inlined <- .inline_source(steps[[1]]$call, source_expr)
    value <- if (is.call(source_expr)) {
      .eval_step(steps[[1]], value, env)
    } else {
      .eval_step(list(call = inlined, dot = steps[[1]]$dot), value, env)
    }
    source_expr <- inlined
    steps <- steps[-1]
  }
  if (!is.data.frame(value)) {
    rlang::abort(c(
      "`animate()` needs a pipeline that starts from a data frame.",
      x = paste0("`", .deparse1(source_expr), "` is <", class(value)[1], ">.")
    ), call = NULL)
  }

  source_data <- value
  out <- vector("list", length(steps))
  failed <- FALSE
  for (i in seq_along(steps)) {
    st <- steps[[i]]
    st$index <- i
    st$input <- value
    if (failed) {
      st$skipped <- TRUE
      out[[i]] <- st
      next
    }
    seed_before <- .get_seed()
    res <- tryCatch(.eval_step(st, value, env), error = function(e) e)
    seed_after <- .get_seed()

    problem <- NULL
    if (inherits(res, "error")) {
      problem <- conditionMessage(res)
      parent <- res
    } else if (!is.data.frame(res)) {
      problem <- paste0("returned <", class(res)[1],
                        ">, and only data frames can be animated.")
      parent <- NULL
    }
    if (!is.null(problem)) {
      if (on_error == "stop") {
        rlang::abort(
          paste0("Step ", i, " of the pipeline failed: `", st$code, "`",
                 if (is.null(parent)) paste0(" ", problem)),
          parent = parent, call = NULL, class = "animatedplyr2_step_error",
          step = i
        )
      }
      st$error <- .strip_ansi(problem)
      failed <- TRUE
      out[[i]] <- st
      next
    }

    st$output <- res
    st$diff <- .diff_step(value, res, st, env, seed_before, seed_after)
    out[[i]] <- st
    value <- res
  }

  structure(
    list(
      source = list(code = .deparse1(source_expr), data = source_data),
      steps = out,
      pipe = pipe,
      result = value
    ),
    class = "pipeline_capture"
  )
}

.strip_ansi <- function(x) gsub("\033\\[[0-9;]*m", "", x)

#' Capture the steps of a pipeline without drawing anything
#'
#' Evaluates a pipeline one step at a time and returns every intermediate
#' data frame together with a description of what each step changed. This is
#' the data [animate()] draws from; call it directly to inspect or test a
#' pipeline.
#'
#' @param pipeline A pipeline, written exactly as you would run it, e.g.
#'   `df |> filter(x > 1) |> select(x)`.
#' @param on_error `"stop"` (default) raises an error naming the failing
#'   step. `"show"` keeps the steps that worked and records the error.
#'
#' @return An object of class `"pipeline_capture"`: a list with `source`
#'   (`code`, `data`), `steps` (one element per step with `verb`, `code`,
#'   `input`, `output` and `diff`), `pipe` and `result`.
#' @export
#'
#' @examples
#' library(dplyr)
#' cap <- capture_pipeline(mtcars |> filter(mpg > 25) |> select(mpg, hp))
#' cap
#' cap$steps[[1]]$output
capture_pipeline <- function(pipeline, on_error = c("stop", "show")) {
  quo <- rlang::enquo(pipeline)
  .capture(rlang::quo_get_expr(quo), rlang::quo_get_env(quo),
           on_error = match.arg(on_error))
}

#' @export
print.pipeline_capture <- function(x, ...) {
  cat("<pipeline_capture> ", .plural(length(x$steps), "step"), "\n", sep = "")
  print(pipeline_summary(x), row.names = FALSE)
  invisible(x)
}

.as_capture <- function(x) {
  if (inherits(x, "pipeline_capture")) return(x)
  if (inherits(x, "animatedplyr2")) return(x$pipeline)
  rlang::abort("Expected the result of `animate()` or `capture_pipeline()`.")
}

#' Get the data frames a pipeline passed through
#'
#' @param x The result of [animate()] or [capture_pipeline()].
#'
#' @return `pipeline_steps()` returns a named list of data frames: the source
#'   first, then the output of each step that ran. `pipeline_result()` returns
#'   the final data frame. `pipeline_summary()` returns one row per step with
#'   its code and the dimensions going in and coming out.
#' @export
#'
#' @examples
#' library(dplyr)
#' anim <- mtcars |> filter(mpg > 25) |> select(mpg, hp) |> animate()
#' names(pipeline_steps(anim))
#' pipeline_result(anim)
#' pipeline_summary(anim)
pipeline_steps <- function(x) {
  x <- .as_capture(x)
  ok <- Filter(function(s) !is.null(s$output), x$steps)
  out <- c(list(x$source$data), lapply(ok, function(s) s$output))
  names(out) <- c(x$source$code, vapply(ok, function(s) s$code, character(1)))
  out
}

#' @rdname pipeline_steps
#' @export
pipeline_result <- function(x) {
  .as_capture(x)$result
}

#' @rdname pipeline_steps
#' @export
pipeline_summary <- function(x) {
  x <- .as_capture(x)
  n <- length(x$steps)
  dim_or_na <- function(d, i) if (is.null(d)) NA_integer_ else dim(d)[i]
  data.frame(
    step = seq_len(n),
    code = vapply(x$steps, function(s) s$code, character(1)),
    rows_in = vapply(x$steps, function(s) dim_or_na(s$input, 1L), integer(1)),
    cols_in = vapply(x$steps, function(s) dim_or_na(s$input, 2L), integer(1)),
    rows_out = vapply(x$steps, function(s) dim_or_na(s$output, 1L), integer(1)),
    cols_out = vapply(x$steps, function(s) dim_or_na(s$output, 2L), integer(1)),
    tracking = vapply(x$steps, function(s) s$diff$provenance %||% "error",
                      character(1)),
    stringsAsFactors = FALSE
  )
}
