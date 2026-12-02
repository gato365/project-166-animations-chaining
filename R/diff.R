# =============================================================================
# R/diff.R -- verb-agnostic description of what one step did
#
# Nothing in this file knows what filter() or mutate() mean. A step is
# described by three things, all derived from the data frames on either side
# of it:
#
#   rows    where each output row came from      (provenance)
#   columns which were dropped / added / changed / renamed / moved
#   groups  whether the grouping changed
#
# The player builds its animation from that description, so any verb whose
# effect can be expressed this way is animated without verb-specific code.
# =============================================================================

.RID <- ".animate_row_id"

# ---- row provenance --------------------------------------------------------

# Strategy 1 -- replay the step on a copy of the input that carries a row-id
# column. If the id column survives and the rest of the result is identical
# to the real output, the ids say exactly where every output row came from.
.shadow_origin <- function(before, after, step, env, seed_before, seed_after) {
  if (.RID %in% names(before)) return(NULL)
  on.exit(.set_seed(seed_after), add = TRUE)
  .set_seed(seed_before)
  res <- tryCatch({
    shadow <- before
    shadow[[.RID]] <- seq_len(nrow(before))
    suppressWarnings(suppressMessages(.eval_step(step, shadow, env)))
  }, error = function(e) NULL)
  if (!is.data.frame(res) || !.RID %in% names(res)) return(NULL)
  ids <- res[[.RID]]
  if (!is.numeric(ids)) return(NULL)
  ok <- is.na(ids) | (ids >= 1 & ids <= nrow(before) & ids == round(ids))
  if (!all(ok)) return(NULL)
  same <- tryCatch({
    res[[.RID]] <- NULL
    .same_data(res, after)
  }, error = function(e) FALSE)
  if (!same) return(NULL)
  as.integer(ids)
}

# Strategy 2 -- same number of rows and every column the two frames share is
# untouched: the rows are the same rows.
.identity_origin <- function(before, after, hinted = FALSE) {
  if (nrow(before) != nrow(after)) return(NULL)
  if (hinted) return(seq_len(nrow(after)))
  shared <- intersect(names(before), names(after))
  if (!length(shared)) return(NULL)
  for (cn in shared) {
    if (!identical(before[[cn]], after[[cn]])) return(NULL)
  }
  seq_len(nrow(after))
}

.by_keys <- function(step, before) {
  args <- as.list(step$call)[-1]
  by <- args[[".by"]] %||% args[["by"]]
  if (is.null(by)) return(NULL)
  tryCatch(names(tidyselect::eval_select(by, dplyr::ungroup(before))),
           error = function(e) NULL)
}

# Strategy 3 -- many rows become one. Returns list(keys, members) where
# members[[j]] holds the input rows that feed output row j.
.collapse_members <- function(before, after, step, hinted = FALSE) {
  nb <- nrow(before)
  na <- nrow(after)
  if (inherits(before, "rowwise_df") && na == nb) {
    return(list(keys = intersect(dplyr::group_vars(before), names(after)),
                members = as.list(seq_len(nb))))
  }
  known <- dplyr::is_grouped_df(before)
  keys <- if (known) dplyr::group_vars(before) else .by_keys(step, before)
  if (!is.null(keys)) {
    known <- TRUE
    keys <- intersect(keys, names(after))
    # e.g. count(b) on data grouped by a: output rows are keyed by a AND b.
    wider <- union(keys, .infer_keys(before, after))
    if (length(wider) > length(keys) && nrow(after) > 0 &&
        isTRUE(tryCatch(vctrs::vec_duplicate_any(.plain_df(after, keys)),
                        error = function(e) FALSE))) {
      if (!vctrs::vec_duplicate_any(.plain_df(after, wider))) keys <- wider
    }
  } else {
    if (!hinted && na >= nb && !(na == 1L && nb == 1L)) return(NULL)
    keys <- .infer_keys(before, after)
  }

  if (!length(keys)) {
    # With no keys, "everything became one row" is only safe to claim for
    # verbs known to summarise.
    if (!hinted && !known) return(NULL)
    if (na == 1L) return(list(keys = character(0), members = list(seq_len(nb))))
    if (na == 0L && nb == 0L) return(list(keys = character(0), members = list()))
    return(NULL)
  }
  res <- tryCatch({
    bk <- .plain_df(before, keys)
    ak <- .plain_df(after, keys)
    first <- vctrs::vec_match(ak, ak)
    owner <- vctrs::vec_match(bk, ak)
    members <- lapply(first, function(j) which(owner == j))
    list(keys = keys, members = members,
         unique = !vctrs::vec_duplicate_any(ak))
  }, error = function(e) NULL)
  if (is.null(res)) return(NULL)
  if (!known && !hinted && !res$unique) return(NULL)
  res["unique"] <- NULL
  res
}

# Columns of `after` that look like grouping keys of `before`: shared by name,
# every output combination exists in the input, and combinations are unique.
.infer_keys <- function(before, after) {
  shared <- intersect(names(after), names(before))
  if (!length(shared)) return(character(0))
  ok <- vapply(shared, function(cn) {
    tryCatch(!anyNA(vctrs::vec_match(after[[cn]], before[[cn]])),
             error = function(e) FALSE)
  }, logical(1))
  keys <- shared[ok]
  while (length(keys)) {
    valid <- tryCatch({
      ak <- .plain_df(after, keys)
      !vctrs::vec_duplicate_any(ak) &&
        !anyNA(vctrs::vec_match(ak, .plain_df(before, keys)))
    }, error = function(e) FALSE)
    if (valid) break
    keys <- keys[-length(keys)]
  }
  keys
}

# Strategy 4 -- the output's columns all exist in the input, so match each
# output row to the earliest unused input row with the same values.
.content_origin <- function(before, after) {
  if (!ncol(after) || !all(names(after) %in% names(before))) return(NULL)
  tryCatch({
    cols <- names(after)
    b <- .plain_df(before, cols)
    a <- .plain_df(after, cols)
    nb <- nrow(b)
    gid <- vctrs::vec_group_id(vctrs::vec_rbind(b, a))
    gb <- gid[seq_len(nb)]
    ga <- gid[nb + seq_len(nrow(a))]
    occ <- function(g) as.integer(stats::ave(seq_along(g), g, FUN = seq_along))
    origin <- match(paste(ga, occ(ga)), paste(gb, occ(gb)))
    if (anyNA(origin)) NULL else origin
  }, error = function(e) NULL)
}

# ---- column changes --------------------------------------------------------

.changed_cells <- function(new, old) {
  tryCatch({
    eq <- vctrs::vec_equal(new, old, na_equal = TRUE)
    !eq
  }, error = function(e) rep(TRUE, vctrs::vec_size(new)))
}

.column_diff <- function(before, after, origin) {
  nb <- names(before)
  na <- names(after)
  dropped <- setdiff(nb, na)
  added <- setdiff(na, nb)
  kept <- intersect(nb, na)
  tracked <- !is.na(origin)
  src <- origin[tracked]

  renamed <- data.frame(from = character(0), to = character(0),
                        stringsAsFactors = FALSE)
  if (length(added) && length(dropped) && any(tracked)) {
    for (a in added) {
      new <- vctrs::vec_slice(after[[a]], tracked)
      for (d in setdiff(dropped, renamed$from)) {
        if (identical(new, vctrs::vec_slice(before[[d]], src))) {
          renamed[nrow(renamed) + 1L, ] <- list(d, a)
          break
        }
      }
    }
    added <- setdiff(added, renamed$to)
    dropped <- setdiff(dropped, renamed$from)
  }

  modified <- character(0)
  changed <- list()
  retyped <- character(0)
  for (cn in kept) {
    new <- vctrs::vec_slice(after[[cn]], tracked)
    old <- vctrs::vec_slice(before[[cn]], src)
    if (identical(new, old)) next
    modified <- c(modified, cn)
    cells <- rep(FALSE, nrow(after))
    cells[tracked] <- .changed_cells(new, old)
    changed[[cn]] <- cells
    if (!identical(class(new), class(old))) retyped <- c(retyped, cn)
  }

  # Did the surviving columns change their relative order?
  map <- stats::setNames(nb, nb)
  map[renamed$from] <- renamed$to
  survivors_before <- unname(map[nb[nb %in% c(kept, renamed$from)]])
  survivors_after <- na[na %in% survivors_before]
  list(dropped = dropped, added = added, kept = kept, modified = modified,
       renamed = renamed, retyped = retyped, changed = changed,
       reordered = !identical(survivors_before, survivors_after))
}

# ---- everything together ---------------------------------------------------

.used_columns <- function(step, before) {
  args <- as.list(step$call)[-1]
  vars <- unique(unlist(lapply(args, all.vars)))
  intersect(names(before), setdiff(vars, c(".animate_prev", ".")))
}

.group_info <- function(df) {
  list(vars = dplyr::group_vars(df), rowwise = inherits(df, "rowwise_df"),
       n = if (dplyr::is_grouped_df(df)) dplyr::n_groups(df) else NA_integer_)
}

.diff_step <- function(before, after, step, env,
                       seed_before = .get_seed(), seed_after = .get_seed()) {
  spec <- .verb_spec(step$verb)
  nb <- nrow(before)
  gb <- .group_info(before)
  ga <- .group_info(after)
  d <- list(
    kind = "unknown", provenance = "unknown",
    dims = list(before = dim(before), after = dim(after)),
    used = .used_columns(step, before),
    groups = list(before = gb, after = ga,
                  changed = !identical(gb$vars, ga$vars) ||
                    gb$rowwise != ga$rowwise)
  )

  origin <- NULL
  members <- NULL
  if (spec$rows == "collapse") {
    members <- .collapse_members(before, after, step, hinted = TRUE)
  } else {
    origin <- .shadow_origin(before, after, step, env, seed_before, seed_after)
    if (!is.null(origin)) {
      d$provenance <- "exact"
    } else {
      declared <- spec$rows == "preserved" && nrow(before) == nrow(after)
      origin <- .identity_origin(before, after, declared)
      if (is.null(origin)) origin <- .content_origin(before, after)
      if (is.null(origin)) members <- .collapse_members(before, after, step)
      if (!is.null(origin)) {
        d$provenance <- if (declared) "exact" else "inferred"
      }
    }
  }

  if (!is.null(members)) {
    d$kind <- "collapse"
    d$provenance <- "collapse"
    d$keys <- members$keys
    d$members <- members$members
    d$cols <- list(
      dropped = setdiff(names(before), names(after)),
      added = setdiff(names(after), members$keys),
      kept = members$keys, modified = character(0), retyped = character(0),
      renamed = data.frame(from = character(0), to = character(0)),
      changed = list(), reordered = FALSE
    )
  } else if (!is.null(origin)) {
    d$kind <- "rowwise"
    d$origin <- origin
    d$dropped_rows <- setdiff(seq_len(nb), origin)
    tracked <- origin[!is.na(origin)]
    d$new_rows <- which(is.na(origin))
    d$copied_rows <- which(duplicated(origin) & !is.na(origin))
    d$rows_reordered <- is.unsorted(tracked)
    d$cols <- .column_diff(before, after, origin)
  } else {
    d$cols <- list(
      dropped = setdiff(names(before), names(after)),
      added = setdiff(names(after), names(before)),
      kept = intersect(names(before), names(after)),
      modified = character(0), retyped = character(0),
      renamed = data.frame(from = character(0), to = character(0)),
      changed = list(), reordered = FALSE
    )
  }
  d$unchanged <- .same_data(before, after)
  d
}
