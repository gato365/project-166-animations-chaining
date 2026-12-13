# Steps that read a second table: every join, bind_rows() and bind_cols().
# The other table is part of the picture, so it is checked like the data is.

pupils <- function() toy_df()
grades <- function() {
  data.frame(grade = c("A", "A", "B", "D"), w = 1:4, stringsAsFactors = FALSE)
}

# The other tables in the payload are the real tables, and the row states
# say what really happened to each row.
expect_faithful_others <- function(anim, i = 1L) {
  s <- steps_of(anim)[[i]]
  d <- s$diff
  p <- anim$x$steps[[i + 1L]]
  expect_length(p$others, length(d$others))
  for (k in seq_along(d$others)) {
    o <- d$others[[k]]
    po <- p$others[[k]]
    plain <- as.data.frame(dplyr::ungroup(o$data))
    cols <- unlist(po$table$cols)
    expect_identical(unlist(po$dims), dim(o$data))
    expect_identical(po$table$hidden_rows, nrow(plain) - length(po$table$rows))
    for (r in po$table$rows) {
      truth <- vapply(cols, function(cn) fmt(plain[[cn]][r$id]), character(1))
      expect_identical(unname(unlist(lapply(r$cells, function(v) v %||% NA_character_))),
                       unname(truth))
      if (!is.null(o$matched)) {
        expect_identical(r$state, if (o$matched[r$id]) "match" else if (o$used[r$id]) "new" else "unused")
      }
    }
    # output rows traced to this table carry its values
    if (!is.null(d$other_origin)) {
      from <- d$other_origin - o$offset
      mine <- which(!is.na(from) & from >= 1 & from <= nrow(plain))
      for (cn in intersect(setdiff(names(plain), o$keys$other), names(s$output))) {
        if (cn %in% names(s$input)) next
        expect_identical(s$output[[cn]][mine], plain[[cn]][from[mine]])
      }
    }
  }
  invisible(anim)
}

test_that("every join is a tracked step that shows its other table", {
  d <- pupils()
  g <- grades()
  m2m <- "many-to-many"
  cases <- list(
    inner_join = list(d |> inner_join(g, by = "grade", relationship = m2m) |> animate(),
                      inner_join(d, g, by = "grade", relationship = m2m)),
    left_join  = list(d |> left_join(g, by = "grade", relationship = m2m) |> animate(),
                      left_join(d, g, by = "grade", relationship = m2m)),
    right_join = list(d |> right_join(g, by = "grade", relationship = m2m) |> animate(),
                      right_join(d, g, by = "grade", relationship = m2m)),
    full_join  = list(d |> full_join(g, by = "grade", relationship = m2m) |> animate(),
                      full_join(d, g, by = "grade", relationship = m2m)),
    semi_join  = list(d |> semi_join(g, by = "grade") |> animate(), semi_join(d, g, by = "grade")),
    anti_join  = list(d |> anti_join(g, by = "grade") |> animate(), anti_join(d, g, by = "grade")),
    cross_join = list(d |> cross_join(g) |> animate(), cross_join(d, g)),
    nest_join  = list(d |> nest_join(g, by = "grade") |> animate(), nest_join(d, g, by = "grade"))
  )
  for (verb in names(cases)) {
    anim <- cases[[verb]][[1]]
    expect_truthful(anim, list(cases[[verb]][[2]]))
    expect_faithful_others(anim)
    dd <- steps_of(anim)[[1]]$diff
    expect_identical(dd$provenance, "exact", label = verb)
    expect_identical(dd$others[[1]]$code, "g", label = verb)
    expect_true(verb %in% registered_verbs())
    if (verb != "cross_join") {
      expect_identical(dd$others[[1]]$keys$main, "grade", label = verb)
      # rows of g: A, A, B have partners; D does not
      expect_identical(dd$others[[1]]$matched, c(TRUE, TRUE, TRUE, FALSE), label = verb)
    }
  }
  diff_of <- function(verb) steps_of(cases[[verb]][[1]])[[1]]$diff
  expect_identical(diff_of("inner_join")$dropped_rows, 4L)
  expect_identical(diff_of("left_join")$other_origin, c(1L, 2L, 3L, 1L, 2L, NA, 3L, 1L, 2L))
  expect_identical(diff_of("right_join")$new_rows, 9L)
  expect_identical(diff_of("right_join")$others[[1]]$used, rep(TRUE, 4))
  expect_identical(diff_of("full_join")$new_rows, 10L)
  expect_identical(diff_of("semi_join")$origin, c(1L, 2L, 3L, 5L, 6L))
  expect_identical(diff_of("anti_join")$origin, 4L)
  expect_null(diff_of("anti_join")$other_origin)
  expect_length(diff_of("cross_join")$origin, 24)
})

test_that("join captions say which table, which columns and why rows go", {
  d <- pupils()
  g <- grades()
  p <- (d |> inner_join(g, by = "grade", relationship = "many-to-many") |> animate())$x$steps[[2]]
  expect_match(p$labels$focus, "in g by grade")
  expect_match(p$labels$mark, "1 row of 6 has no match in g")
  expect_identical(p$before$rows[[4]]$reason, "no match in g")
  expect_identical(unlist(p$changes$used), "grade")

  p <- (d |> anti_join(g, by = "grade") |> animate())$x$steps[[2]]
  expect_match(p$labels$mark, "5 rows of 6 have a match in g")
  expect_identical(p$before$rows[[1]]$reason, "has a match in g")

  p <- (d |> left_join(g, by = "grade", relationship = "many-to-many") |> animate())$x$steps[[2]]
  expect_match(p$labels$columns, "Columns from g are attached: w \\(NA for the 1 row with no match\\)")
  expect_match(p$labels$reorder, "3 rows are repeats")

  p <- (d |> full_join(g, by = "grade", relationship = "many-to-many") |> animate())$x$steps[[2]]
  expect_match(p$labels$reorder, "1 row of g has no match here and is added as a new row")

  p <- (d |> semi_join(g[1:3, ], by = "grade") |> filter(id > 0) |> animate())$x$steps[[2]]
  expect_match(p$labels$mark, "no match")
  all_in <- d |> filter(grade != "C") |> semi_join(g, by = "grade") |> animate()
  expect_match(paste(unlist(all_in$x$steps[[3]]$notes), collapse = " "), "Every row has a match in g")
})

test_that("join keys: different names, join_by(), natural joins, suffixes", {
  d <- pupils()
  g <- grades()
  anim <- d |> rename(g_code = grade) |>
    left_join(g, by = c("g_code" = "grade"), relationship = "many-to-many") |> animate()
  k <- steps_of(anim)[[2]]$diff$others[[1]]$keys
  expect_identical(c(k$main, k$other, k$text), c("g_code", "grade", "g_code = grade"))
  expect_identical(unlist(anim$x$steps[[3]]$others[[1]]$keys), "grade")
  expect_truthful(anim)
  expect_faithful_others(anim, 2)

  anim <- d |> inner_join(g, by = join_by(grade), relationship = "many-to-many") |> animate()
  expect_identical(steps_of(anim)[[1]]$diff$others[[1]]$keys$text, "grade")

  expect_message(anim <- d |> inner_join(g, relationship = "many-to-many") |> animate(), "Joining")
  expect_identical(steps_of(anim)[[1]]$diff$others[[1]]$keys$main, "grade")

  lo <- data.frame(min = c(0, 35), band = c("low", "high"))
  anim <- d |> left_join(lo, by = join_by(closest(score >= min))) |> animate()
  expect_identical(steps_of(anim)[[1]]$diff$others[[1]]$keys$text, "score >= min")
  expect_truthful(anim, list(left_join(d, lo, by = join_by(closest(score >= min)))))

  # a column present in both tables gets suffixes: shown as a rename
  anim <- d |> left_join(data.frame(grade = c("A", "B"), score = 1:2), by = "grade") |> animate()
  r <- steps_of(anim)[[1]]$diff$cols$renamed
  expect_identical(c(r$from, r$to), c("score", "score.x"))
  expect_truthful(anim)
})

test_that("bind_rows() is a step and its new rows are traced to their table", {
  d <- pupils()
  extra <- data.frame(id = 7:8, score = c(70, 80), grade = c("B", "Z"), stringsAsFactors = FALSE)
  more <- data.frame(id = 9L, note = "late", stringsAsFactors = FALSE)
  anim <- d |> filter(score > 20) |> bind_rows(extra, more) |> animate()
  expect_truthful(anim, list(filter(d, score > 20), bind_rows(filter(d, score > 20), extra, more)))
  expect_identical(anim$pipeline$source$code, "d")
  expect_identical(steps_of(anim)[[2]]$code, "bind_rows(extra, more)")
  dd <- steps_of(anim)[[2]]$diff
  expect_identical(dd$provenance, "exact")
  expect_identical(dd$origin, c(1:4, NA, NA, NA))
  expect_identical(dd$other_origin, c(NA, NA, NA, NA, 1L, 2L, 3L))
  expect_identical(vapply(dd$others, function(o) o$code, ""), c("extra", "more"))
  expect_identical(dd$others[[2]]$offset, 2L)
  expect_identical(dd$cols$added, "note")
  expect_faithful_others(anim, 2)
  p <- anim$x$steps[[3]]
  expect_match(p$labels$reorder, "3 rows from extra, more are stacked underneath")
  expect_identical(unique(vapply(p$others[[1]]$table$rows, function(r) r$state, "")), "new")

  # the nested-call form is the same pipeline
  anim <- bind_rows(d, extra) |> animate()
  expect_identical(anim$pipeline$source$code, "d")
  expect_length(steps_of(anim), 1)
  # .id, and tables given as a list, still work
  anim <- d |> bind_rows(extra, .id = "src") |> animate()
  expect_truthful(anim, list(bind_rows(d, extra, .id = "src")))
  anim <- d |> bind_rows(list(extra, more)) |> animate()
  expect_truthful(anim, list(bind_rows(d, list(extra, more))))
  expect_identical(steps_of(anim)[[1]]$diff$new_rows, 7:9)
  # a list as the first argument is the source, not a step
  anim <- bind_rows(list(d, extra)) |> filter(id > 6) |> animate()
  expect_identical(anim$pipeline$source$code, "bind_rows(list(d, extra))")
  expect_length(steps_of(anim), 1)
})

test_that("bind_cols() places the other table alongside", {
  d <- pupils()
  side <- data.frame(rank = 6:1, score = 0)
  anim <- d |> bind_cols(data.frame(rank = 6:1)) |> animate()
  expect_truthful(anim, list(bind_cols(d, data.frame(rank = 6:1))))
  dd <- steps_of(anim)[[1]]$diff
  expect_identical(dd$other_origin, 1:6)
  expect_identical(dd$cols$added, "rank")
  expect_faithful_others(anim)
  # clashing names are repaired by position, so the replay cannot be used;
  # rows are still known to be preserved
  suppressMessages(anim <- d |> bind_cols(side) |> animate())
  expect_identical(steps_of(anim)[[1]]$diff$origin, 1:6)
  expect_truthful(anim)
})

test_that("combining steps work with %>%, grouped data, edge cases and sampling", {
  skip_if_not_installed("magrittr")
  `%>%` <- magrittr::`%>%`
  d <- pupils()
  g <- grades()
  anim <- d %>% left_join(g, by = "grade", relationship = "many-to-many") %>% bind_rows(d) %>% animate()
  expect_identical(anim$x$pipe, "%>%")
  expect_truthful(anim)
  expect_faithful_others(anim, 1)
  expect_faithful_others(anim, 2)
  # the pipeline's data passed as `y`: the other table is `x`
  anim <- g %>% left_join(d, ., by = "grade", relationship = "many-to-many") %>% animate()
  dd <- steps_of(anim)[[1]]$diff
  expect_identical(dd$others[[1]]$code, "d")
  expect_identical(dd$provenance, "exact")
  expect_truthful(anim, list(left_join(d, g, by = "grade", relationship = "many-to-many")))

  anim <- d |> group_by(grade) |> left_join(g[c(1, 3), ], by = "grade") |> summarise(w = sum(w)) |> animate()
  expect_truthful(anim)
  # no rows on either side, and no match at all
  expect_truthful(d |> inner_join(g[0, ], by = "grade") |> animate())
  expect_truthful(d[0, ] |> full_join(g, by = "grade") |> animate())
  expect_truthful(d |> bind_rows(d[0, ]) |> animate())
  anim <- d |> semi_join(data.frame(grade = "Q"), by = "grade") |> animate()
  expect_identical(nrow(pipeline_result(anim)), 0L)
  expect_truthful(anim)
  # NA keys match each other by default
  expect_truthful(na_df() |> left_join(data.frame(g = c(NA, "a"), z = 1:2), by = "g") |> animate())

  big <- data.frame(k = 1:200, v = rnorm(200))
  lookup <- data.frame(k = seq(2, 400, by = 2), z = 1)
  anim <- big |> inner_join(lookup, by = "k") |> animate(max_rows = 6)
  expect_truthful(anim)
  expect_faithful_others(anim)
  expect_length(anim$x$steps[[2]]$others[[1]]$table$rows, 6)
})

test_that("a random other table is evaluated with the user's random draws", {
  g <- data.frame(grade = c("A", "B", "C", "D"), w = 1:4)
  set.seed(11)
  a <- { anim <- pupils() |> inner_join(slice_sample(g, n = 2), by = "grade") |> animate(); runif(1) }
  set.seed(11)
  b <- { truth <- inner_join(pupils(), slice_sample(g, n = 2), by = "grade"); runif(1) }
  expect_identical(pipeline_result(anim), truth)
  expect_identical(a, b)
  expect_identical(steps_of(anim)[[1]]$diff$provenance, "exact")
  expect_faithful_others(anim)
})

test_that("the other table is drawn until the result, and a failing join is reported", {
  skip_if_not_installed("V8")
  anim <- pupils() |> inner_join(grades(), by = "grade", relationship = "many-to-many") |> animate()
  ctx <- js_context()
  ctx$assign("payload", V8::JS(payload_json(anim)))
  fr <- jsonlite::fromJSON(ctx$eval("JSON.stringify(AnimatedplyrCore.buildFrames(payload.steps[1]).map(function (f) {
    var o = (f.others || [])[0];
    return { phase: f.phase, n: (f.others || []).length,
             states: o ? o.rows.map(function (r) { return r.state; }) : [],
             cols: o ? o.cols.map(function (c) { return c.state; }) : [] };
  }))"), simplifyVector = FALSE)
  phases <- vapply(fr, function(f) f$phase, "")
  expect_identical(vapply(fr, function(f) f$n, 1L), c(rep(1L, length(fr) - 1L), 0L))
  expect_identical(unlist(fr[[1]]$states), rep("normal", 4))
  mark <- fr[[match("mark", phases)]]
  expect_identical(unlist(mark$states), c("keep", "keep", "keep", "unused"))
  expect_identical(unlist(mark$cols), c("key", "normal"))

  expect_error(pupils() |> left_join(grades(), by = "nope") |> animate(),
               class = "animatedplyr2_step_error")
  shown <- pupils() |> left_join(grades(), by = "nope") |> animate(on_error = "show")
  expect_identical(shown$x$steps[[2]]$kind, "error")
})

test_that("register_verb(other =) makes a user's two-table verb show both tables", {
  add_from <- function(.data, lookup) dplyr::left_join(.data, lookup, by = "grade")
  register_verb("add_from", other = "lookup")
  on.exit(rm(list = "add_from", envir = animatedplyr2:::.registry), add = TRUE)
  g <- grades()[c(1, 3), ]
  anim <- pupils() |> add_from(g) |> animate()
  dd <- steps_of(anim)[[1]]$diff
  expect_identical(dd$others[[1]]$code, "g")
  expect_identical(dd$other_origin, c(1L, 2L, 1L, NA, 2L, 1L))
  expect_faithful_others(anim)
  expect_error(register_verb("x", other = 1), "character")
})
