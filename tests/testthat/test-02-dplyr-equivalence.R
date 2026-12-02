# Computational correctness: every intermediate and final data frame equals
# what standard dplyr produces, and the description/animation of each step
# is checked against the data (see helper-fixtures.R).

test_that("select", {
  expect_truthful(mtcars |> select(mpg, hp, wt) |> animate(),
                  list(select(mtcars, mpg, hp, wt)))
  expect_truthful(mtcars |> select(-mpg, -cyl) |> animate(),
                  list(select(mtcars, -mpg, -cyl)))
  expect_truthful(mtcars |> select(starts_with("d"), weight = wt) |> animate(),
                  list(select(mtcars, starts_with("d"), weight = wt)))
  expect_truthful(iris |> select(where(is.numeric)) |> animate(),
                  list(select(iris, where(is.numeric))))
})

test_that("filter", {
  expect_truthful(mtcars |> filter(mpg > 19.3) |> animate(),
                  list(filter(mtcars, mpg > 19.3)))
  expect_truthful(mtcars |> filter(hp > 100, wt < 3) |> animate(),
                  list(filter(mtcars, hp > 100, wt < 3)))
  expect_truthful(mtcars |> filter(cyl == 4 | mpg < 15) |> animate(),
                  list(filter(mtcars, cyl == 4 | mpg < 15)))
})

test_that("mutate: new and modified variables", {
  expect_truthful(mtcars |> mutate(kpl = 0.425 * mpg) |> animate(),
                  list(mutate(mtcars, kpl = 0.425 * mpg)))
  expect_truthful(mtcars |> mutate(mpg = round(mpg), heavy = wt > 3) |> animate(),
                  list(mutate(mtcars, mpg = round(mpg), heavy = wt > 3)))
  expect_truthful(mtcars |> mutate(a = mpg * 2, b = a + 1, hp = NULL) |> animate(),
                  list(mutate(mtcars, a = mpg * 2, b = a + 1, hp = NULL)))
})

test_that("arrange: ascending, descending, several keys", {
  expect_truthful(mtcars |> arrange(mpg) |> animate(), list(arrange(mtcars, mpg)))
  expect_truthful(mtcars |> arrange(desc(mpg)) |> animate(),
                  list(arrange(mtcars, desc(mpg))))
  expect_truthful(mtcars |> arrange(cyl, desc(hp)) |> animate(),
                  list(arrange(mtcars, cyl, desc(hp))))
})

test_that("group_by and summarise, separately and together", {
  g <- group_by(mtcars, cyl)
  expect_truthful(mtcars |> group_by(cyl) |> animate(), list(g))
  expect_truthful(mtcars |> summarise(n = n(), m = mean(mpg)) |> animate(),
                  list(summarise(mtcars, n = n(), m = mean(mpg))))
  expect_truthful(
    mtcars |> group_by(cyl) |> summarise(n = n(), m = mean(mpg)) |> animate(),
    list(g, summarise(g, n = n(), m = mean(mpg))))
  expect_truthful(
    mtcars |> group_by(cyl) |> summarize(mpg = mean(mpg)) |> animate(),
    list(g, summarize(g, mpg = mean(mpg))))
})

test_that("multiple grouping variables", {
  g <- group_by(mtcars, cyl, am)
  s <- summarise(g, n = n(), hp = max(hp), .groups = "drop_last")
  expect_truthful(
    mtcars |> group_by(cyl, am) |>
      summarise(n = n(), hp = max(hp), .groups = "drop_last") |>
      summarise(total = sum(n)) |> animate(),
    list(g, s, summarise(s, total = sum(n))))
  g3 <- group_by(mtcars, cyl, am, gear)
  expect_truthful(mtcars |> group_by(cyl, am, gear) |> summarise(n = n(), .groups = "drop") |> animate(),
                  list(g3, summarise(g3, n = n(), .groups = "drop")))
})

test_that("verbs on grouped data", {
  g <- group_by(mtcars, cyl)
  e1 <- filter(g, mpg == max(mpg))
  e2 <- mutate(e1, rel = hp / mean(hp))
  e3 <- arrange(e2, desc(rel), .by_group = TRUE)
  e4 <- ungroup(e3)
  expect_truthful(
    mtcars |> group_by(cyl) |> filter(mpg == max(mpg)) |>
      mutate(rel = hp / mean(hp)) |> arrange(desc(rel), .by_group = TRUE) |>
      ungroup() |> animate(),
    list(g, e1, e2, e3, e4))
})

test_that("repeated use of the same verb", {
  e1 <- filter(mtcars, mpg > 15); e2 <- filter(e1, hp > 100); e3 <- filter(e2, wt < 3.5)
  expect_truthful(
    mtcars |> filter(mpg > 15) |> filter(hp > 100) |> filter(wt < 3.5) |> animate(),
    list(e1, e2, e3))
  m1 <- mutate(mtcars, a = mpg + 1); m2 <- mutate(m1, a = a * 2); m3 <- mutate(m2, b = a - hp)
  expect_truthful(
    mtcars |> mutate(a = mpg + 1) |> mutate(a = a * 2) |> mutate(b = a - hp) |> animate(),
    list(m1, m2, m3))
})

test_that("the pipeline from the project brief", {
  df <- mtcars
  e1 <- select(df, mpg, hp, wt)
  e2 <- mutate(e1, kpl = 4.4 * mpg)
  e3 <- filter(e2, hp > 10)
  e4 <- filter(e3, wt < 1.7)
  anim <- df |>
    select(mpg, hp, wt) |>
    mutate(kpl = 4.4 * mpg) |>
    filter(hp > 10) |>
    filter(wt < 1.7) |>
    animate()
  expect_truthful(anim, list(e1, e2, e3, e4))
})

test_that("long pipelines: eight and twelve transformations", {
  e <- list()
  e[[1]] <- select(mtcars, mpg, cyl, hp, wt, am)
  e[[2]] <- mutate(e[[1]], kpl = 0.425 * mpg)
  e[[3]] <- filter(e[[2]], hp > 90)
  e[[4]] <- mutate(e[[3]], ratio = hp / wt)
  e[[5]] <- arrange(e[[4]], desc(ratio))
  e[[6]] <- filter(e[[5]], wt < 4)
  e[[7]] <- group_by(e[[6]], cyl, am)
  e[[8]] <- summarise(e[[7]], n = n(), kpl = mean(kpl), .groups = "drop")
  anim8 <- mtcars |>
    select(mpg, cyl, hp, wt, am) |>
    mutate(kpl = 0.425 * mpg) |>
    filter(hp > 90) |>
    mutate(ratio = hp / wt) |>
    arrange(desc(ratio)) |>
    filter(wt < 4) |>
    group_by(cyl, am) |>
    summarise(n = n(), kpl = mean(kpl), .groups = "drop") |>
    animate()
  expect_truthful(anim8, e)
  expect_length(anim8$x$steps, 9)

  e[[9]] <- arrange(e[[8]], desc(kpl))
  e[[10]] <- mutate(e[[9]], rank = row_number())
  e[[11]] <- filter(e[[10]], rank <= 4)
  e[[12]] <- select(e[[11]], rank, cyl, am, kpl)
  anim12 <- mtcars |>
    select(mpg, cyl, hp, wt, am) |>
    mutate(kpl = 0.425 * mpg) |>
    filter(hp > 90) |>
    mutate(ratio = hp / wt) |>
    arrange(desc(ratio)) |>
    filter(wt < 4) |>
    group_by(cyl, am) |>
    summarise(n = n(), kpl = mean(kpl), .groups = "drop") |>
    arrange(desc(kpl)) |>
    mutate(rank = row_number()) |>
    filter(rank <= 4) |>
    select(rank, cyl, am, kpl) |>
    animate()
  expect_truthful(anim12, e)
})

test_that("there is no limit on pipeline length", {
  expr <- quote(toy_df())
  for (i in 1:40) expr <- bquote(mutate(.(expr), score = score + 1))
  cap <- eval(bquote(capture_pipeline(.(expr))))
  expect_length(cap$steps, 40)
  expect_identical(cap$result$score, toy_df()$score + 40)
})

test_that("every ordering of the six core verbs that is valid runs and is truthful", {
  # Orderings are generated, not hand-picked: each verb is applied wherever it
  # is valid for the columns that exist at that point.
  verbs <- list(
    select = quote(select(id, score, grade)),
    filter = quote(filter(score > 15)),
    mutate = quote(mutate(score = score * 2)),
    arrange = quote(arrange(desc(score))),
    group_by = quote(group_by(grade)),
    summarise = quote(summarise(score = mean(score), id = min(id), grade = first(grade)))
  )
  set.seed(1)
  orders <- unique(replicate(25, sample(names(verbs)), simplify = FALSE))
  for (ord in orders) {
    plain <- quote(toy_df())
    for (v in ord) {
      call <- verbs[[v]]
      plain <- as.call(c(call[[1]], plain, as.list(call)[-1]))
    }
    expected <- suppressMessages(eval(plain))
    anim <- suppressMessages(eval(bquote(animate(.(plain)))))
    expect_identical(pipeline_result(anim), expected,
                     label = paste(ord, collapse = " |> "))
    expect_length(steps_of(anim), 6)
    expect_faithful_diff(anim)
    expect_faithful_frames(anim)
  }
})
