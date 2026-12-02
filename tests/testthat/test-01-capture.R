# How the pipeline's history is recovered from the call.

test_that("the native pipe is split into one step per call", {
  cap <- capture_pipeline(mtcars |> select(mpg, hp) |> filter(hp > 100))
  expect_s3_class(cap, "pipeline_capture")
  expect_identical(cap$source$code, "mtcars")
  expect_identical(vapply(cap$steps, function(s) s$code, ""),
                   c("select(mpg, hp)", "filter(hp > 100)"))
  expect_identical(vapply(cap$steps, function(s) s$verb, ""), c("select", "filter"))
  expect_identical(cap$pipe, "|>")
  expect_identical(cap$source$data, mtcars)
})

test_that("nested calls without any pipe are the same pipeline", {
  a <- capture_pipeline(filter(select(mtcars, mpg, hp), hp > 100))
  b <- capture_pipeline(mtcars |> select(mpg, hp) |> filter(hp > 100))
  expect_identical(a$result, b$result)
  expect_length(a$steps, 2)
})

test_that("the magrittr pipe is captured, including through animate()", {
  skip_if_not_installed("magrittr")
  `%>%` <- magrittr::`%>%`
  anim <- mtcars %>% filter(mpg > 20) %>% select(mpg, cyl) %>% animate()
  expect_identical(vapply(steps_of(anim), function(s) s$code, ""),
                   c("filter(mpg > 20)", "select(mpg, cyl)"))
  expect_identical(anim$pipeline$pipe, "%>%")
  expect_identical(pipeline_result(anim),
                   mtcars %>% filter(mpg > 20) %>% select(mpg, cyl))
})

test_that("magrittr dot placeholder and bare function names work", {
  skip_if_not_installed("magrittr")
  `%>%` <- magrittr::`%>%`
  anim <- mtcars %>% head %>% filter(., mpg > 20) %>% animate()
  expect_identical(pipeline_result(anim), filter(head(mtcars), mpg > 20))
  expect_length(steps_of(anim), 2)
})

test_that("both pipes can be mixed", {
  skip_if_not_installed("magrittr")
  `%>%` <- magrittr::`%>%`
  anim <- (mtcars |> filter(mpg > 20)) %>% select(mpg) |> arrange(mpg) |> animate()
  expect_identical(vapply(steps_of(anim), function(s) s$verb, ""),
                   c("filter", "select", "arrange"))
})

test_that("namespaced verbs are captured", {
  anim <- mtcars |> dplyr::filter(mpg > 30) |> dplyr::select(mpg) |> animate()
  expect_identical(vapply(steps_of(anim), function(s) s$verb, ""), c("filter", "select"))
  expect_identical(steps_of(anim)[[1]]$code, "dplyr::filter(mpg > 30)")
})

test_that("variables are looked up where the pipeline was written", {
  f <- function(d, limit) {
    keep <- c("mpg", "cyl")
    d |> filter(mpg > limit) |> select(all_of(keep)) |> animate()
  }
  anim <- f(mtcars, 25)
  expect_identical(pipeline_result(anim),
                   mtcars |> filter(mpg > 25) |> select(mpg, cyl))
})

test_that("the source is the first data frame in the chain", {
  skip_if_not_installed("tibble")
  cap <- capture_pipeline(tibble::tibble(x = 1:3) |> mutate(y = x * 2))
  expect_identical(cap$source$code, "tibble::tibble(x = 1:3)")
  expect_length(cap$steps, 1)

  # a non-data-frame start is folded into the source
  v <- 1:4
  cap <- capture_pipeline(v |> as.data.frame() |> filter(v > 2))
  expect_identical(cap$source$code, "as.data.frame(v)")
  expect_length(cap$steps, 1)
  expect_identical(cap$result$v, 3:4)
})

test_that("only the expression handed to animate() is visible", {
  small <- mtcars |> filter(mpg > 25)
  anim <- small |> select(mpg, hp) |> animate()
  expect_length(steps_of(anim), 1)
  expect_identical(anim$pipeline$source$code, "small")

  none <- animate(small)
  expect_length(steps_of(none), 0)
  expect_match(none$x$steps[[1]]$notes[[1]], "No transformations were captured")
  expect_identical(pipeline_result(none), small)
})

test_that("the source expression is evaluated exactly once", {
  n <- 0
  make <- function() { n <<- n + 1; mtcars }
  anim <- make() |> filter(mpg > 20) |> select(mpg) |> animate()
  expect_identical(n, 1)
})

test_that("a pipeline that never yields a data frame is rejected", {
  expect_error(animate(1:10), "starts from a data frame")
  expect_error(mtcars$mpg |> mean() |> animate(), "starts from a data frame")
})

test_that("accessors return every intermediate data frame", {
  anim <- mtcars |> filter(mpg > 25) |> select(mpg, hp) |> animate()
  st <- pipeline_steps(anim)
  expect_named(st, c("mtcars", "filter(mpg > 25)", "select(mpg, hp)"))
  expect_identical(st[[2]], filter(mtcars, mpg > 25))
  s <- pipeline_summary(anim)
  expect_identical(s$rows_in, c(32L, 6L))
  expect_identical(s$rows_out, c(6L, 6L))
  expect_identical(s$cols_out, c(11L, 2L))
  expect_output(print(anim$pipeline), "2 steps")
})
