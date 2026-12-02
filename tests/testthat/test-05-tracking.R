# Row tracking beyond the six core verbs: the diff engine is verb-agnostic.

test_that("each core verb gets the expected kind of tracking", {
  s <- pipeline_summary(
    mtcars |> select(mpg, cyl, hp) |> filter(hp > 100) |> mutate(x = hp * 2) |>
      arrange(desc(mpg)) |> group_by(cyl) |> summarise(n = n()) |> animate())
  expect_identical(s$tracking, c("exact", "exact", "exact", "exact", "exact", "collapse"))
})

test_that("verbs with no registry entry are animated from the data alone", {
  expect_false(any(c("slice_head", "slice_max", "head", "rename", "relocate",
                     "distinct", "slice_sample", "add_count") %in%
                     setdiff(registered_verbs(), c("rename", "relocate"))))
  d <- toy_df()
  anim <- d |> slice_max(score, n = 3) |> head(2) |> animate()
  expect_truthful(anim, list(slice_max(d, score, n = 3), head(slice_max(d, score, n = 3), 2)))
  expect_identical(steps_of(anim)[[1]]$diff$origin, c(6L, 5L, 4L))
  expect_true(steps_of(anim)[[1]]$diff$rows_reordered)
  expect_identical(steps_of(anim)[[1]]$diff$provenance, "exact")
})

test_that("rename and relocate are recognised from the data", {
  d <- toy_df()
  anim <- d |> rename(points = score) |> relocate(grade) |> animate()
  expect_truthful(anim, list(rename(d, points = score), relocate(rename(d, points = score), grade)))
  r <- steps_of(anim)[[1]]$diff$cols$renamed
  expect_identical(c(r$from, r$to), c("score", "points"))
  expect_true(steps_of(anim)[[2]]$diff$cols$reordered)
  expect_identical(steps_of(anim)[[2]]$diff$cols$dropped, character(0))
})

test_that("transmute and select-with-rename", {
  d <- toy_df()
  anim <- d |> transmute(double = score * 2, id) |> animate()
  expect_truthful(anim, list(transmute(d, double = score * 2, id)))
  anim <- d |> select(key = id, grade) |> animate()
  expect_truthful(anim, list(select(d, key = id, grade)))
  expect_identical(steps_of(anim)[[1]]$diff$cols$renamed$to, "key")
})

test_that("random steps are replayed with the same random draws", {
  set.seed(42)
  anim <- mtcars |> slice_sample(n = 6) |> animate()
  set.seed(42)
  truth <- slice_sample(mtcars, n = 6)
  expect_identical(pipeline_result(anim), truth)
  expect_identical(steps_of(anim)[[1]]$diff$provenance, "exact")
  expect_identical(rownames(mtcars)[steps_of(anim)[[1]]$diff$origin], rownames(truth))
  expect_truthful(anim)
  # the user's random stream continues exactly as it would without animate()
  set.seed(7); a <- { mtcars |> slice_sample(n = 3) |> animate(); runif(1) }
  set.seed(7); b <- { slice_sample(mtcars, n = 3); runif(1) }
  expect_identical(a, b)
})

test_that("count, tally and .by collapse with the right members", {
  d <- toy_df()
  anim <- d |> count(grade) |> animate()
  expect_truthful(anim, list(count(d, grade)))
  expect_identical(steps_of(anim)[[1]]$diff$members, list(c(1L, 3L, 6L), c(2L, 5L), 4L))
  anim <- d |> summarise(m = mean(score), .by = grade) |> animate()
  expect_truthful(anim, list(summarise(d, m = mean(score), .by = grade)))
  expect_identical(steps_of(anim)[[1]]$diff$keys, "grade")
  anim <- mtcars |> group_by(cyl) |> count(am) |> animate()
  expect_truthful(anim)
  expect_setequal(steps_of(anim)[[2]]$diff$keys, c("cyl", "am"))
  expect_truthful(mtcars |> group_by(cyl) |> tally() |> animate())
})

test_that("a summary column that reuses an input name is not mistaken for a key", {
  d <- toy_df()
  anim <- d |> group_by(grade) |> summarise(score = mean(score)) |> animate()
  expect_identical(steps_of(anim)[[2]]$diff$keys, "grade")
  expect_identical(steps_of(anim)[[2]]$diff$cols$added, "score")
  expect_truthful(anim)
})

test_that("joins and row-adding verbs: copies and new rows are tracked", {
  d <- toy_df()
  look <- data.frame(grade = c("A", "A", "B"), w = 1:3)
  anim <- d |> left_join(look, by = "grade", relationship = "many-to-many") |> animate()
  expect_truthful(anim)
  dd <- steps_of(anim)[[1]]$diff
  expect_identical(dd$provenance, "exact")
  expect_gt(length(dd$copied_rows), 0)
  expect_identical(dd$cols$added, "w")

  anim <- d |> rows_append(data.frame(id = 99L, score = 1, grade = "Z")) |> animate()
  expect_truthful(anim)
  expect_identical(steps_of(anim)[[1]]$diff$new_rows, 7L)
})

test_that("a function that does not take the data first is part of the source", {
  d <- toy_df()
  anim <- d |> bind_rows(d) |> filter(id == 1) |> animate()
  expect_length(steps_of(anim), 1)
  expect_identical(anim$pipeline$source$code, "bind_rows(d, d)")
})

test_that("a reshaping verb falls back to before/after and says so", {
  skip_if_not_installed("tidyr")
  wide <- data.frame(id = 1:2, a = c(1, 2), b = c(3, 4))
  anim <- wide |> tidyr::pivot_wider(names_from = id, values_from = c(a, b)) |> animate()
  expect_identical(steps_of(anim)[[1]]$diff$kind, "unknown")
  expect_match(paste(unlist(anim$x$steps[[2]]$notes), collapse = " "),
               "could not track individual rows")
  expect_truthful(anim)
})

test_that("register_verb adds captions and reasons without touching the engine", {
  my_top <- function(.data, n) dplyr::slice_head(.data, n = n)
  old <- register_verb(
    "my_top",
    describe = function(ctx) list(mark = "Only the top rows stay", note = "custom note"),
    explain = function(ctx, rows) rep("too far down", length(rows)))
  on.exit(rm(list = "my_top", envir = animatedplyr2:::.registry), add = TRUE)
  expect_null(old)
  expect_true("my_top" %in% registered_verbs())
  anim <- toy_df() |> my_top(2) |> animate()
  p <- anim$x$steps[[2]]
  expect_identical(p$labels$mark, "Only the top rows stay")
  expect_true("custom note" %in% unlist(p$notes))
  expect_identical(p$before$rows[[3]]$reason, "too far down")
  expect_truthful(anim, list(head(toy_df(), 2)))
  expect_error(register_verb("x", describe = "no"), "function")
})

test_that("a broken describe() never breaks the animation", {
  boom <- function(.data) .data
  register_verb("boom", describe = function(ctx) stop("oops"))
  on.exit(rm(list = "boom", envir = animatedplyr2:::.registry), add = TRUE)
  expect_no_error(toy_df() |> boom() |> animate())
})
