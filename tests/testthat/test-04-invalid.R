# Invalid operations.

test_that("a failing step raises an error that names the step", {
  expect_error(mtcars |> filter(mpg > 20) |> select(nope) |> animate(),
               "Step 2 of the pipeline failed: `select\\(nope\\)`",
               class = "animatedplyr2_step_error")
  err <- tryCatch(mtcars |> filter(zzz > 1) |> animate(), error = function(e) e)
  expect_identical(err$step, 1L)
  expect_match(conditionMessage(err$parent), "zzz")
})

test_that("the error is the same one dplyr raises", {
  ours <- tryCatch(mtcars |> mutate(x = mpg + "a") |> animate(), error = function(e) e)
  theirs <- tryCatch(mtcars |> mutate(x = mpg + "a"), error = function(e) e)
  expect_identical(class(ours$parent), class(theirs))
})

test_that("a step that returns something other than a data frame is rejected", {
  expect_error(mtcars |> filter(mpg > 20) |> pull(mpg) |> animate(),
               "Step 2 .*returned <numeric>")
})

test_that("on_error = 'show' keeps the steps that worked", {
  anim <- mtcars |> filter(mpg > 20) |> select(nope) |> arrange(mpg) |>
    animate(on_error = "show")
  kinds <- vapply(anim$x$steps, function(s) s$kind, "")
  expect_identical(kinds, c("source", "rowwise", "error", "skipped"))
  expect_match(anim$x$steps[[3]]$error, "nope")
  expect_identical(pipeline_result(anim), filter(mtcars, mpg > 20))
  expect_length(pipeline_steps(anim), 2)
  expect_null(anim$x$inspect[[3]])
  expect_faithful_frames(anim)
})

test_that("arguments are validated", {
  expect_error(mtcars |> animate(max_rows = 0), "max_rows")
  expect_error(mtcars |> animate(max_cols = "a"), "max_cols")
  expect_error(mtcars |> animate(speed = -1), "speed")
  expect_error(mtcars |> animate(on_error = "ignore"))
  expect_error(pipeline_steps(mtcars), "animate")
})

test_that("warnings from a step are raised once, not twice", {
  n <- 0
  withCallingHandlers(
    mtcars |> mutate(x = as.integer("a")) |> animate(),
    warning = function(w) { n <<- n + 1; invokeRestart("muffleWarning") })
  expect_identical(n, 1)
})
