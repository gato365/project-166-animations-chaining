# =============================================================================
# Shared fixtures and the three "is the animation telling the truth?" checks.
#
#   expect_matches_dplyr()   computation: every intermediate data frame equals
#                            what plain dplyr produces
#   expect_faithful_diff()   description: the recorded row/column changes,
#                            applied to the input, reproduce the output
#   expect_faithful_frames() animation: the frames the player draws start at
#                            the input, end at the output, and mark exactly
#                            the rows and columns that really changed
# =============================================================================

# Helpers are also sourced by devtools::load_all(), into an environment that
# does not see attached packages, so everything from dplyr is qualified here.
suppressPackageStartupMessages(library(dplyr))

# toy_df() and the idea of small hand-built fixtures come from
# animatedplyr 0.1.0 (project 165, tests/testthat/helper-fixtures.R).
toy_df <- function() {
  data.frame(
    id    = 1:6,
    score = c(10, 20, 30, 40, 50, 60),
    grade = c("A", "B", "A", "C", "B", "A"),
    stringsAsFactors = FALSE
  )
}

# Missing values in a number, a string and a grouping column.
na_df <- function() {
  data.frame(
    id = 1:8,
    x  = c(5, NA, 3, 8, NA, 1, 9, 4),
    g  = c("a", "b", NA, "a", "b", NA, "a", "b"),
    stringsAsFactors = FALSE
  )
}

# Fully duplicated rows.
dup_df <- function() {
  data.frame(
    k = c("a", "a", "b", "b", "b", "c", "a"),
    v = c(1, 1, 2, 2, 3, 4, 1),
    stringsAsFactors = FALSE
  )
}

# Text that is hostile to HTML/JSON embedding.
nasty_df <- function() {
  data.frame(
    txt = c("quote\"here", "</script><b>x</b>", "a & b < c > d", NA),
    val = c(1, 2, NA, 4),
    stringsAsFactors = FALSE
  )
}

`%||%` <- function(x, y) if (is.null(x)) y else x

steps_of <- function(anim) anim$pipeline$steps

# ---- 1. computation --------------------------------------------------------

# `expected` is a list of data frames computed with plain dplyr, one per step.
expect_matches_dplyr <- function(anim, expected) {
  st <- steps_of(anim)
  expect_length(st, length(expected))
  for (i in seq_along(expected)) {
    expect_identical(st[[i]]$output, expected[[i]],
                     label = paste0("output of step ", i, " (", st[[i]]$code, ")"))
    if (i > 1) expect_identical(st[[i]]$input, expected[[i - 1]])
  }
  expect_identical(pipeline_result(anim), expected[[length(expected)]])
}

# ---- 2. description --------------------------------------------------------

same_values <- function(a, b) {
  isTRUE(all.equal(a, b, check.attributes = FALSE)) || identical(a, b)
}

expect_faithful_diff <- function(anim) {
  for (s in steps_of(anim)) {
    if (is.null(s$output)) next
    d <- s$diff
    b <- as.data.frame(dplyr::ungroup(s$input))
    a <- as.data.frame(dplyr::ungroup(s$output))
    lab <- paste0("step ", s$index, " (", s$code, ")")
    expect_identical(d$dims$before, dim(s$input), label = lab)
    expect_identical(d$dims$after, dim(s$output), label = lab)

    if (d$kind == "rowwise") {
      o <- d$origin
      expect_length(o, nrow(a))
      ok <- !is.na(o)
      expect_setequal(d$dropped_rows, setdiff(seq_len(nrow(b)), o))
      # untouched columns: the output row equals the input row it points at
      for (cn in setdiff(d$cols$kept, d$cols$modified)) {
        expect_true(identical(a[[cn]][ok], b[[cn]][o[ok]]),
                    label = paste0(lab, ": column ", cn, " follows its origin"))
      }
      # renamed columns carry the old column's values
      for (k in seq_len(nrow(d$cols$renamed))) {
        expect_true(identical(a[[d$cols$renamed$to[k]]][ok],
                              b[[d$cols$renamed$from[k]]][o[ok]]), label = lab)
      }
      # changed-cell flags are exactly the cells that differ
      for (cn in d$cols$modified) {
        new <- a[[cn]][ok]; old <- b[[cn]][o[ok]]
        differs <- !((is.na(new) & is.na(old)) |
                       (!is.na(new) & !is.na(old) & as.character(new) == as.character(old)))
        expect_identical(d$cols$changed[[cn]][ok], differs,
                         label = paste0(lab, ": changed cells of ", cn))
      }
      expect_setequal(c(d$cols$dropped, d$cols$kept, d$cols$renamed$from), names(b))
      expect_setequal(c(d$cols$added, d$cols$kept, d$cols$renamed$to), names(a))
    } else if (d$kind == "collapse") {
      expect_length(d$members, nrow(a))
      for (j in seq_along(d$members)) {
        m <- d$members[[j]]
        for (k in d$keys) {
          expect_true(all(same_values(rep(a[[k]][j], length(m)), b[[k]][m]) |
                            length(m) == 0),
                      label = paste0(lab, ": members of row ", j, " share key ", k))
        }
      }
      if (length(d$keys) && !anyDuplicated(a[d$keys])) {
        # every input row belongs to at most one output row
        expect_false(anyDuplicated(unlist(d$members)) > 0, label = lab)
        truth <- dplyr::count(b, dplyr::across(dplyr::all_of(d$keys)), name = ".n")
        got <- a[d$keys]; got$.got <- lengths(d$members)
        chk <- dplyr::left_join(got, truth, by = d$keys, na_matches = "na")
        expect_identical(chk$.got, dplyr::coalesce(chk$.n, 0L), label = lab)
      } else if (!length(d$keys) && nrow(a) == 1) {
        expect_identical(d$members[[1]], seq_len(nrow(b)))
      }
    }
  }
}

# ---- payload: what is sent to the browser is the real data -----------------

fmt <- function(x) animatedplyr2:::.fmt_cells(x)

expect_payload_matches_data <- function(anim) {
  ps <- anim$x$steps
  st <- steps_of(anim)
  for (i in seq_along(st)) {
    p <- ps[[i + 1]]
    for (side in c("before", "after")) {
      df <- if (side == "before") st[[i]]$input else st[[i]]$output
      tab <- p[[side]]
      if (is.null(df) || is.null(tab)) next
      plain <- as.data.frame(dplyr::ungroup(df))
      cols <- unlist(tab$cols)
      expect_true(all(cols %in% names(plain)))
      expect_identical(unlist(p$dims[[side]]), dim(df))
      expect_identical(tab$hidden_rows, nrow(df) - length(tab$rows))
      expect_identical(tab$hidden_cols, ncol(df) - length(cols))
      for (r in tab$rows) {
        truth <- vapply(cols, function(cn) fmt(plain[[cn]][r$id]), character(1))
        expect_identical(unname(unlist(lapply(r$cells, function(v) v %||% NA_character_))),
                         unname(truth))
      }
    }
  }
}

# ---- 3. animation ----------------------------------------------------------

payload_json <- function(anim) {
  as.character(jsonlite::toJSON(anim$x, auto_unbox = TRUE, null = "null",
                                na = "null", digits = NA))
}

js_context <- local({
  ctx <- NULL
  function() {
    if (is.null(ctx)) {
      ctx <<- V8::v8()
      ctx$source(system.file("htmlwidgets/lib/animatedplyr2/core.js",
                             package = "animatedplyr2"))
    }
    ctx
  }
})

# Frames for every step, plus what each frame visibly shows.
frames_of <- function(anim) {
  ctx <- js_context()
  ctx$assign("payload", V8::JS(payload_json(anim)))
  out <- ctx$eval("JSON.stringify(payload.steps.map(function (s) {
    return AnimatedplyrCore.buildFrames(s).map(function (f) {
      return { phase: f.phase, label: f.label, visible: AnimatedplyrCore.visible(f),
               ncols: f.cols.length,
               widths: f.rows.map(function (r) { return r.cells.length; }),
               keys: f.rows.map(function (r) { return r.key; }),
               states: f.rows.map(function (r) { return r.state; }),
               g: f.rows.map(function (r) { return r.g; }),
               badges: f.rows.map(function (r) { return r.badge; }),
               colStates: f.cols.map(function (c) { return c.state; }),
               colNames: f.cols.map(function (c) { return c.name; }) };
    });
  }))")
  jsonlite::fromJSON(out, simplifyVector = FALSE)
}

cells_of <- function(tab) {
  lapply(tab$rows, function(r) lapply(r$cells, function(v) v %||% NA_character_))
}
norm_rows <- function(rows) {
  lapply(rows, function(r) lapply(r, function(v) v %||% NA_character_))
}

expect_faithful_frames <- function(anim) {
  testthat::skip_if_not_installed("V8")
  all_frames <- frames_of(anim)
  ps <- anim$x$steps
  expect_length(all_frames, length(ps))
  for (i in seq_along(ps)) {
    p <- ps[[i]]
    fr <- all_frames[[i]]
    lab <- paste0("step ", p$index, " (", p$code, ")")
    phases <- vapply(fr, function(f) f$phase, character(1))

    # every frame is rectangular
    for (f in fr) {
      expect_true(all(unlist(f$widths) == f$ncols), label = lab)
      expect_false(anyDuplicated(unlist(f$keys)) > 0, label = lab)
    }
    # it starts at the input ...
    first <- fr[[1]]$visible
    expect_identical(unlist(first$cols) %||% character(0),
                     as.character(unlist(p$before$cols)) %||% character(0), label = lab)
    expect_identical(norm_rows(first$rows), cells_of(p$before), label = lab)
    if (!p$kind %in% c("rowwise", "collapse", "unknown")) next

    # ... and ends at the output
    last <- fr[[length(fr)]]$visible
    expect_identical(unlist(last$cols) %||% character(0),
                     as.character(unlist(p$after$cols)) %||% character(0), label = lab)
    expect_identical(norm_rows(last$rows), cells_of(p$after), label = lab)

    b_ids <- vapply(p$before$rows, function(r) r$id, numeric(1))
    kept <- unique(unlist(lapply(p$after$rows, function(r) r$from)))
    if (p$kind == "rowwise") {
      gone_ids <- setdiff(b_ids, kept)
      gone_cols <- unlist(p$changes$dropped_cols)
      if (length(gone_ids) || length(gone_cols)) {
        expect_true(all(c("mark", "remove") %in% phases), label = lab)
        mark <- fr[[match("mark", phases)]]
        flagged <- unlist(mark$keys)[unlist(mark$states) == "drop"]
        expect_setequal(flagged %||% character(0),
                        if (length(gone_ids)) paste0("r", gone_ids) else character(0))
        expect_setequal(unlist(mark$colNames)[unlist(mark$colStates) == "drop"] %||% character(0),
                        gone_cols %||% character(0))
        # after removal: exactly the surviving rows and columns, input values
        rem <- fr[[match("remove", phases)]]$visible
        keep_pos <- which(b_ids %in% kept)
        keep_col <- which(!unlist(p$before$cols) %in% gone_cols)
        expect_identical(unlist(rem$cols) %||% character(0),
                         as.character(unlist(p$before$cols)[keep_col]) %||% character(0))
        truth <- lapply(cells_of(p$before)[keep_pos], function(r) r[keep_col])
        expect_identical(norm_rows(rem$rows), truth, label = lab)
      } else {
        expect_false(any(c("mark", "remove") %in% phases), label = lab)
      }
      expect_identical("reorder" %in% phases && isTRUE(p$changes$rows_reordered) ||
                         !isTRUE(p$changes$rows_reordered) || length(p$after$rows) < 2,
                       TRUE, label = lab)
      if ("reorder" %in% phases) {
        re <- fr[[match("reorder", phases)]]
        expect_identical(unlist(re$keys), unlist(fr[[length(fr)]]$keys), label = lab)
      }
      changes_cols <- length(p$changes$added_cols) || length(p$changes$modified_cols) ||
        length(p$changes$renamed) || isTRUE(p$changes$cols_reordered)
      expect_identical("columns" %in% phases, changes_cols, label = lab)
      expect_identical("group" %in% phases, isTRUE(p$changes$groups_changed), label = lab)
    } else if (p$kind == "collapse") {
      expect_true(all(c("group", "collapse") %in% phases), label = lab)
      grp <- fr[[match("group", phases)]]
      owner <- integer(0)
      for (j in seq_along(p$after$rows)) {
        for (id in unlist(p$after$rows[[j]]$from)) owner[paste0("r", id)] <- j
      }
      expect_identical(as.integer(unlist(grp$g)),
                       as.integer(unname(owner[unlist(grp$keys)])), label = lab)
      col <- fr[[match("collapse", phases)]]
      n_from <- vapply(p$after$rows, function(r) r$n_from, numeric(1))
      expect_identical(unlist(col$badges) %||% character(0),
                       paste(n_from, ifelse(n_from == 1, "row", "rows"))[seq_along(n_from)] %||% character(0),
                       label = lab)
    }
  }
}

# All checks at once.
expect_truthful <- function(anim, expected = NULL) {
  if (!is.null(expected)) expect_matches_dplyr(anim, expected)
  expect_faithful_diff(anim)
  expect_payload_matches_data(anim)
  expect_faithful_frames(anim)
  invisible(anim)
}

chrome_available <- function() {
  if (!requireNamespace("chromote", quietly = TRUE)) return(FALSE)
  path <- tryCatch(chromote::find_chrome(), error = function(e) NULL)
  !is.null(path) && nzchar(path) && file.exists(path)
}
