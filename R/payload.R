# =============================================================================
# R/payload.R -- capture -> the JSON the player receives
#
# Two jobs:
#   1. choose which rows and columns of each step to draw (large data cannot
#      be animated cell by cell, and should not be), always keeping the rows
#      and columns that tell the step's story;
#   2. write the step out as plain lists of strings. All formatting happens
#      here; the player never formats a number.
#
# The idea of sampling for the story comes from animatedplyr 0.1.0
# (project 165, R/sampling.R). That version sampled at random for each verb;
# this one is deterministic and driven by the diff, so the same pipeline
# always draws the same rows.
# =============================================================================

.interleave <- function(...) {
  xs <- list(...)
  n <- max(lengths(xs), 0L)
  if (n == 0L) return(integer(0))
  m <- vapply(xs, function(x) x[seq_len(n)], integer(n))
  out <- as.vector(t(matrix(m, nrow = n)))
  unique(out[!is.na(out)])
}

.pick_cols <- function(all, priority, n) {
  if (length(all) <= n) return(all)
  chosen <- utils::head(unique(c(intersect(priority, all), all)), n)
  all[all %in% chosen]
}

# Which rows/columns of `before` and `after` to draw for one step.
.choose_display <- function(before, after, d, max_rows, max_cols,
                            prefer = integer(0)) {
  nb <- nrow(before)
  na <- nrow(after)
  cols <- d$cols
  gvars <- union(d$groups$before$vars, d$groups$after$vars)

  # ---- rows ----
  if (d$kind == "rowwise") {
    origin <- d$origin
    dropped <- d$dropped_rows
    kept <- sort(unique(origin[!is.na(origin)]))
    n_drop <- if (length(kept)) {
      min(length(dropped), max(1L, as.integer(round(max_rows * 0.4))))
    } else {
      min(length(dropped), max_rows)
    }
    keep_cand <- unique(c(
      intersect(prefer, kept),
      .interleave(origin[utils::head(seq_len(na), max_rows)],
                  utils::head(kept, max_rows))
    ))
    keep_cand <- keep_cand[!is.na(keep_cand)]
    show_keep <- utils::head(keep_cand, max_rows - n_drop)
    drop_cand <- unique(c(intersect(prefer, dropped), dropped))
    show_drop <- utils::head(drop_cand, max_rows - length(show_keep))
    b_rows <- sort(c(show_keep, show_drop))
    a_rows <- which(origin %in% show_keep)
    new_rows <- utils::head(which(is.na(origin)), max(1L, max_rows %/% 2L))
    a_rows <- utils::head(sort(c(a_rows, new_rows)), 2L * max_rows)
  } else if (d$kind == "collapse") {
    n_groups <- min(na, max(2L, max_rows %/% 2L))
    a_rows <- seq_len(n_groups)
    per <- if (n_groups) max(1L, max_rows %/% n_groups) else 0L
    b_rows <- sort(unique(unlist(lapply(d$members[a_rows], utils::head, per))))
    if (is.null(b_rows)) b_rows <- integer(0)
  } else {
    b_rows <- utils::head(seq_len(nb), max_rows)
    a_rows <- utils::head(seq_len(na), max_rows)
  }

  # ---- columns ----
  nmb <- names(before)
  nma <- names(after)
  if (d$kind == "unknown") {
    b_cols <- utils::head(nmb, max_cols)
    a_cols <- utils::head(nma, max_cols)
  } else if (length(nmb) <= max_cols && length(nma) <= max_cols) {
    b_cols <- nmb
    a_cols <- nma
  } else if (d$kind == "collapse") {
    b_cols <- .pick_cols(nmb, c(d$keys, d$used), max_cols)
    a_cols <- .pick_cols(nma, c(d$keys, cols$added), max_cols)
  } else {
    side <- max(1L, max_cols %/% 2L)
    show_dropped <- utils::head(cols$dropped, side)
    show_added <- utils::head(cols$added, side)
    n_keep <- max(1L, max_cols - max(length(show_dropped), length(show_added)))
    survivors <- nmb[!nmb %in% cols$dropped]
    keep_b <- .pick_cols(survivors,
                         c(d$used, gvars, cols$modified, cols$renamed$from),
                         n_keep)
    to_after <- stats::setNames(keep_b, keep_b)
    hit <- match(keep_b, cols$renamed$from)
    to_after[!is.na(hit)] <- cols$renamed$to[hit[!is.na(hit)]]
    b_cols <- nmb[nmb %in% c(keep_b, show_dropped)]
    a_cols <- nma[nma %in% c(unname(to_after), show_added)]
  }
  list(b_rows = b_rows, a_rows = a_rows, b_cols = b_cols, a_cols = a_cols)
}

.group_ids <- function(df, rows) {
  if (!dplyr::is_grouped_df(df) || !length(rows)) return(NULL)
  dplyr::group_indices(df)[rows]
}

# A drawn table: column names, types, and rows of formatted strings.
.table_payload <- function(df, rows, cols, extra = NULL) {
  g <- .group_ids(df, rows)
  plain <- .plain_df(df, cols)
  cells <- lapply(cols, function(cn) {
    .fmt_cells(vctrs::vec_slice(plain[[cn]], rows))
  })
  row_list <- lapply(seq_along(rows), function(i) {
    c(list(id = rows[i],
           g = if (is.null(g)) NULL else g[i],
           cells = lapply(cells, function(col) col[i])),
      if (!is.null(extra)) extra(i))
  })
  list(
    cols = as.list(cols),
    types = lapply(cols, function(cn) .type_abbr(plain[[cn]])),
    rows = row_list,
    hidden_rows = nrow(df) - length(rows),
    hidden_cols = ncol(df) - length(cols)
  )
}

# The data set shown in the "Data" tab.
.inspect_payload <- function(df, n) {
  rows <- utils::head(seq_len(nrow(df)), n)
  plain <- .plain_df(df)
  cells <- lapply(names(plain), function(cn) {
    .fmt_cells(vctrs::vec_slice(plain[[cn]], rows))
  })
  list(
    cols = as.list(names(df)),
    types = lapply(names(plain), function(cn) .type_abbr(plain[[cn]])),
    rows = lapply(seq_along(rows), function(i) {
      lapply(cells, function(col) col[i])
    }),
    n_rows = nrow(df), n_cols = ncol(df),
    groups = as.list(dplyr::group_vars(df))
  )
}

.dims_payload <- function(df) as.list(dim(df))

# The other tables a step reads (a join's `y`, what bind_rows() appends).
# Rows that feed the output rows being drawn come first, so the two pictures
# agree with each other.
.others_payload <- function(d, a_rows, max_rows, max_cols) {
  lapply(d$others, function(o) {
    n <- nrow(o$data)
    linked <- d$other_origin[a_rows] - o$offset
    linked <- unique(linked[!is.na(linked) & linked >= 1L & linked <= n])
    rows <- sort(utils::head(unique(c(linked, seq_len(n))), max_rows))
    cols <- .pick_cols(names(o$data), o$keys$other, max_cols)
    state <- if (is.null(o$matched)) {
      NULL
    } else {
      ifelse(o$matched, "match", ifelse(o$used, "new", "unused"))
    }
    tab <- .table_payload(
      o$data, rows, cols,
      if (!is.null(state)) function(i) list(state = state[rows[i]]))
    list(code = o$code, dims = .dims_payload(o$data),
         keys = as.list(intersect(o$keys$other, cols)), table = tab)
  })
}

.step_payload <- function(step, env, max_rows, max_cols, prefer = integer(0)) {
  before <- step$input
  base <- list(index = step$index, verb = step$verb, code = step$code)

  if (!is.null(step$error) || isTRUE(step$skipped)) {
    rows <- utils::head(seq_len(nrow(before)), max_rows)
    cols <- utils::head(names(before), max_cols)
    return(list(payload = c(base, list(
      kind = if (isTRUE(step$skipped)) "skipped" else "error",
      error = step$error %||% "Not run, because an earlier step failed.",
      dims = list(before = .dims_payload(before), after = NULL),
      before = .table_payload(before, rows, cols)
    )), shown = integer(0)))
  }

  after <- step$output
  d <- step$diff
  disp <- .choose_display(before, after, d, max_rows, max_cols, prefer)
  args <- as.list(step$call)[-1]
  args <- args[!vapply(args, identical, logical(1), .PREV)]
  ctx <- list(verb = step$verb, code = step$code, call = step$call,
              args = args, before = before, after = after, diff = d,
              env = env, dot = step$dot)
  text <- .step_text(ctx)

  b_tab <- .table_payload(before, disp$b_rows, disp$b_cols)
  if (d$kind == "rowwise") {
    shown_drop <- intersect(disp$b_rows, d$dropped_rows)
    spec <- .verb_spec(step$verb)
    if (length(shown_drop) && is.function(spec$explain)) {
      why <- tryCatch(spec$explain(ctx, shown_drop), error = function(e) NULL)
      if (is.character(why) && length(why) == length(shown_drop)) {
        for (i in seq_along(b_tab$rows)) {
          k <- match(b_tab$rows[[i]]$id, shown_drop)
          if (!is.na(k) && !is.na(why[k])) b_tab$rows[[i]]$reason <- why[k]
        }
      }
    }
  }

  extra <- switch(
    d$kind,
    rowwise = function(i) {
      j <- disp$a_rows[i]
      o <- d$origin[j]
      mod <- Filter(function(cn) isTRUE(d$cols$changed[[cn]][j]),
                    intersect(d$cols$modified, disp$a_cols))
      list(from = if (is.na(o)) list() else list(o), mod = as.list(mod))
    },
    collapse = function(i) {
      m <- d$members[[disp$a_rows[i]]]
      list(from = as.list(intersect(m, disp$b_rows)), n_from = length(m))
    },
    NULL
  )
  a_tab <- .table_payload(after, disp$a_rows, disp$a_cols, extra)

  others <- if (length(d$others)) {
    .others_payload(d, disp$a_rows, max_rows, max_cols)
  }

  shown <- function(x) as.list(x)
  payload <- c(base, list(
    kind = d$kind,
    provenance = d$provenance,
    dims = list(before = .dims_payload(before), after = .dims_payload(after)),
    groups = list(before = as.list(d$groups$before$vars),
                  after = as.list(d$groups$after$vars)),
    before = b_tab,
    after = a_tab,
    others = others,
    changes = list(
      used = shown(intersect(d$used, disp$b_cols)),
      dropped_cols = shown(intersect(d$cols$dropped, disp$b_cols)),
      added_cols = shown(intersect(d$cols$added, disp$a_cols)),
      modified_cols = shown(intersect(d$cols$modified, disp$a_cols)),
      renamed = lapply(which(d$cols$renamed$to %in% disp$a_cols), function(k) {
        list(from = d$cols$renamed$from[k], to = d$cols$renamed$to[k])
      }),
      keys = shown(intersect(d$keys %||% character(0), disp$a_cols)),
      cols_reordered = isTRUE(d$cols$reordered),
      rows_reordered = isTRUE(d$rows_reordered),
      groups_changed = isTRUE(d$groups$changed),
      n_rows_dropped = length(d$dropped_rows),
      n_cols_dropped = length(d$cols$dropped),
      n_cols_added = length(d$cols$added)
    ),
    labels = text$labels,
    notes = as.list(text$notes)
  ))
  list(payload = payload, shown = disp$a_rows)
}

# The whole widget payload.
.build_payload <- function(cap, env, max_rows, max_cols, inspect_rows,
                           speed, autoplay) {
  src <- cap$source$data
  src_rows <- utils::head(seq_len(nrow(src)), max_rows)
  src_cols <- utils::head(names(src), max_cols)
  gtxt <- .grouping_text(.group_info(src))
  source <- list(
    index = 0L, verb = NULL, code = cap$source$code, kind = "source",
    dims = list(before = .dims_payload(src), after = .dims_payload(src)),
    groups = list(before = as.list(dplyr::group_vars(src)),
                  after = as.list(dplyr::group_vars(src))),
    before = .table_payload(src, src_rows, src_cols),
    labels = list(before = paste0(
      "Starting data: ", .dims_text(dim(src)),
      if (!is.null(gtxt)) paste0(", ", gtxt))),
    notes = if (length(cap$steps)) list() else list(paste0(
      "No transformations were captured. animate() sees the pipeline ",
      "written in the same expression; put it at the end of the pipe."))
  )

  steps <- vector("list", length(cap$steps))
  prefer <- src_rows
  for (i in seq_along(cap$steps)) {
    res <- .step_payload(cap$steps[[i]], env, max_rows, max_cols, prefer)
    steps[[i]] <- res$payload
    prefer <- res$shown
  }

  inspect <- c(
    list(.inspect_payload(src, inspect_rows)),
    lapply(cap$steps, function(s) {
      if (is.null(s$output)) NULL else .inspect_payload(s$output, inspect_rows)
    })
  )
  list(
    steps = c(list(source), steps),
    inspect = inspect,
    pipe = cap$pipe,
    options = list(speed = speed, autoplay = autoplay)
  )
}
