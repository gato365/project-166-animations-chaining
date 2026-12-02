# Edge cases named in the project brief.

test_that("missing values: filter drops NA conditions and says why", {
  d <- na_df()
  anim <- d |> filter(x > 3) |> animate()
  expect_truthful(anim, list(filter(d, x > 3)))
  s <- steps_of(anim)[[1]]
  expect_identical(s$diff$dropped_rows, which(!(d$x > 3) | is.na(d$x)))
  reasons <- vapply(anim$x$steps[[2]]$before$rows,
                    function(r) r$reason %||% NA_character_, "")
  ids <- vapply(anim$x$steps[[2]]$before$rows, function(r) r$id, 1L)
  expect_identical(reasons[ids == 2], "x > 3 is NA")
  expect_identical(reasons[ids == 3], "x > 3 is FALSE")
  expect_true(is.na(reasons[ids == 1]))
})

test_that("missing values survive mutate, arrange, group_by and summarise", {
  d <- na_df()
  e1 <- mutate(d, y = x * 2)
  e2 <- arrange(e1, desc(x))
  e3 <- group_by(e2, g)
  e4 <- summarise(e3, n = n(), m = mean(x), m2 = mean(x, na.rm = TRUE))
  anim <- d |> mutate(y = x * 2) |> arrange(desc(x)) |> group_by(g) |>
    summarise(n = n(), m = mean(x), m2 = mean(x, na.rm = TRUE)) |> animate()
  expect_truthful(anim, list(e1, e2, e3, e4))
  # NA is a group of its own, with its own members
  d4 <- steps_of(anim)[[4]]$diff
  na_row <- which(is.na(e4$g))
  expect_identical(sort(d4$members[[na_row]]), which(is.na(e2$g)))
  # NA cells reach the browser as null, not as the string "NA"
  cells <- unlist(lapply(anim$x$steps[[2]]$after$rows, function(r) r$cells), recursive = FALSE)
  expect_true(any(vapply(cells, is.na, NA)))
})

test_that("replacing NA is reported as changed cells only where it changed", {
  d <- na_df()
  anim <- d |> mutate(x = coalesce(x, 0)) |> animate()
  expect_truthful(anim, list(mutate(d, x = coalesce(x, 0))))
  expect_identical(steps_of(anim)[[1]]$diff$cols$changed$x, is.na(d$x))
})

test_that("duplicate observations are tracked row by row", {
  d <- dup_df()
  anim <- d |> filter(v < 3) |> arrange(desc(k)) |> animate()
  expect_truthful(anim, list(filter(d, v < 3), arrange(filter(d, v < 3), desc(k))))
  # exact tracking: identical rows are still told apart by position
  expect_identical(steps_of(anim)[[1]]$diff$origin, c(1L, 2L, 3L, 4L, 7L))
  expect_identical(steps_of(anim)[[1]]$diff$provenance, "exact")
  expect_identical(steps_of(anim)[[2]]$diff$origin, c(3L, 4L, 1L, 2L, 5L))
})

test_that("distinct keeps the first of each set of duplicates", {
  d <- dup_df()
  anim <- d |> distinct() |> animate()
  expect_truthful(anim, list(distinct(d)))
  expect_identical(steps_of(anim)[[1]]$diff$origin, c(1L, 3L, 5L, 6L))
  expect_identical(steps_of(anim)[[1]]$diff$dropped_rows, c(2L, 4L, 7L))
  anim2 <- d |> distinct(k) |> animate()
  expect_truthful(anim2, list(distinct(d, k)))
  expect_identical(steps_of(anim2)[[1]]$diff$origin, c(1L, 3L, 6L))
})

test_that("empty data sets", {
  d <- toy_df()[0, ]
  e1 <- filter(d, score > 1); e2 <- mutate(e1, z = score * 2)
  e3 <- arrange(e2, z); e4 <- select(e3, z)
  anim <- d |> filter(score > 1) |> mutate(z = score * 2) |> arrange(z) |>
    select(z) |> animate()
  expect_truthful(anim, list(e1, e2, e3, e4))
  expect_true("The input has 0 rows." %in% unlist(anim$x$steps[[2]]$notes))

  g <- group_by(d, grade)
  anim <- d |> group_by(grade) |> summarise(n = n()) |> animate()
  expect_truthful(anim, list(g, summarise(g, n = n())))
  # summarise of an empty ungrouped frame still returns one row
  anim <- d |> summarise(n = n()) |> animate()
  expect_truthful(anim, list(summarise(d, n = n())))
  expect_identical(steps_of(anim)[[1]]$diff$members, list(integer(0)))
})

test_that("a filter that removes everything, and one that removes nothing", {
  d <- toy_df()
  none <- d |> filter(score > 1000) |> mutate(z = 1) |> animate()
  expect_truthful(none, list(filter(d, score > 1000), mutate(filter(d, score > 1000), z = 1)))
  expect_true("No rows remain after this step." %in% unlist(none$x$steps[[2]]$notes))
  all <- d |> filter(score > 0) |> animate()
  expect_truthful(all, list(d))
  expect_match(paste(unlist(all$x$steps[[2]]$notes), collapse = " "), "Every row satisfies")
  expect_match(paste(unlist(all$x$steps[[2]]$notes), collapse = " "), "did not change")
})

test_that("single-row data sets", {
  d <- toy_df()[3, ]
  e1 <- filter(d, score > 5); e2 <- arrange(e1, desc(score))
  e3 <- mutate(e2, z = score / 2); e4 <- group_by(e3, grade)
  e5 <- summarise(e4, z = sum(z))
  anim <- d |> filter(score > 5) |> arrange(desc(score)) |> mutate(z = score / 2) |>
    group_by(grade) |> summarise(z = sum(z)) |> animate()
  expect_truthful(anim, list(e1, e2, e3, e4, e5))
  expect_identical(steps_of(anim)[[5]]$diff$members, list(1L))
})

test_that("arrange that changes nothing is reported as such", {
  d <- toy_df()
  anim <- d |> arrange(id) |> animate()
  expect_truthful(anim, list(d))
  expect_false(steps_of(anim)[[1]]$diff$rows_reordered)
  expect_match(paste(unlist(anim$x$steps[[2]]$notes), collapse = " "), "already in this order")
})

test_that("ties and NA in arrange follow dplyr", {
  d <- na_df()
  for (anim in list(d |> arrange(g, desc(x)) |> animate(),
                    d |> arrange(desc(g), x) |> animate())) {
    expect_truthful(anim)
  }
  a <- d |> arrange(g, desc(x)) |> animate()
  expect_identical(steps_of(a)[[1]]$diff$origin, arrange(d, g, desc(x))$id)
})

test_that("text that is hostile to HTML passes through unchanged", {
  d <- nasty_df()
  anim <- d |> filter(!is.na(val)) |> mutate(txt2 = paste0(txt, "!")) |> animate()
  expect_truthful(anim)
  html <- htmlwidgets:::toHTML(anim)
  txt <- paste(as.character(html), collapse = "")
  expect_false(grepl("</script><b>x</b>", txt, fixed = TRUE))
})

test_that("wide and long data are sampled but reported in full", {
  wide <- as.data.frame(matrix(seq_len(40 * 30), nrow = 40))
  anim <- wide |> filter(V1 > 5) |> select(V1, V2, V30) |> mutate(s = V1 + V30) |>
    animate(max_rows = 6, max_cols = 5)
  expect_truthful(anim)
  p <- anim$x$steps[[2]]
  expect_lte(length(p$before$rows), 6)
  expect_lte(length(p$before$cols), 5)
  expect_true("V1" %in% unlist(p$before$cols))          # the column the step reads
  expect_identical(unlist(p$dims$before), c(40L, 30L))  # true size, not sample size
  expect_identical(p$before$hidden_cols, 25L)
  # both kept and dropped rows are drawn
  kept <- unlist(lapply(p$after$rows, function(r) r$from))
  ids <- vapply(p$before$rows, function(r) r$id, 1L)
  expect_true(any(ids %in% kept) && any(!ids %in% kept))
})

test_that("list columns and factors do not break the payload", {
  skip_if_not_installed("tibble")
  d <- tibble::tibble(id = 1:3, f = factor(c("a", "b", "a")), l = list(1, "a", 1:3))
  anim <- d |> filter(id > 1) |> mutate(f = as.character(f)) |> animate()
  expect_truthful(anim)
  expect_match(paste(unlist(anim$x$steps[[3]]$notes), collapse = " "), "Type changed: f")
})
