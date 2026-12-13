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
# A step may also read further tables (the `y` of a join, the other arguments
# of bind_rows()). Which arguments those are comes from the registry; what
# happened to their rows is again worked out from the data.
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

# ---- further input tables --------------------------------------------------

.OID <- ".animate_other_id"

# Find and evaluate the other tables a step reads. Returns NULL when there
# are none, otherwise list(call, tables, swapped): `call` is the step's call
# with each table replaced by a placeholder, so the step can be replayed
# without evaluating the user's expressions again.
.other_tables <- function(step, env) {
  spec <- .verb_spec(step$verb)
  if (is.null(spec$other)) return(NULL)
  fn <- tryCatch(eval(step$call[[1]], env), error = function(e) NULL)
  if (!is.function(fn) || is.primitive(fn)) return(NULL)
  call <- tryCatch(rlang::call_match(step$call, fn), error = function(e) NULL)
  if (is.null(call)) return(NULL)
  args <- as.list(call)[-1]
  nms <- rlang::names2(args)
  fmls <- names(formals(fn))
  is_prev <- vapply(args, function(a) {
    identical(a, .PREV) || (isTRUE(step$dot) && identical(a, quote(.)))
  }, logical(1))
  if (sum(is_prev) != 1L) return(NULL)
  in_dots <- !nms %in% setdiff(fmls, "...")
  wanted <- nms %in% c(setdiff(spec$other, "..."), fmls[1]) |
    (in_dots & "..." %in% spec$other)
  e <- new.env(parent = env)
  tables <- list()
  for (i in which(wanted & !is_prev)) {
    val <- tryCatch(eval(args[[i]], e), error = function(e) NULL)
    if (!is.data.frame(val)) next
    k <- length(tables) + 1L
    sym <- paste0(".animate_other_", k)
    tables[[k]] <- list(arg = nms[i], code = .deparse1(args[[i]]),
                        data = val, sym = sym)
    call[[i + 1L]] <- as.name(sym)
  }
  if (!length(tables)) return(NULL)
  list(call = call, tables = tables,
       swapped = !identical(nms[is_prev], fmls[1]) && !in_dots[is_prev])
}

.valid_ids <- function(ids, n) {
  is.numeric(ids) &&
    all(is.na(ids) | (ids >= 1 & ids <= n & ids == round(ids)))
}

# Strategy 1 for steps with other tables -- replay with a row-id column in
# the data and another in every other table (numbered consecutively across
# them). Returns list(origin, other): for each output row, the input row and
# the other-table row it came from. `other` is NULL when those ids do not
# reach the output (a filtering join); `matched` then says which rows found
# a partner, if the verb can tell.
.shadow_others <- function(before, after, step, others, env,
                           seed_before = .get_seed()) {
  if (any(c(.RID, .OID) %in% names(before))) return(NULL)
  shadow <- before
  shadow[[.RID]] <- seq_len(nrow(before))
  bind <- list()
  offset <- 0L
  for (tb in others$tables) {
    if (any(c(.RID, .OID) %in% names(tb$data))) return(NULL)
    tb$data[[.OID]] <- offset + seq_len(nrow(tb$data))
    offset <- offset + nrow(tb$data)
    bind[[tb$sym]] <- tb$data
  }
  # Second attempt with the step exactly as written and no ids in the other
  # tables, for verbs that use the argument's name or tuck the other table's
  # rows inside the output (nest_join does both).
  attempts <- list(
    function() .eval_step(list(call = others$call, dot = step$dot), shadow,
                          env, bind),
    function() {
      .set_seed(seed_before)
      .eval_step(step, shadow, env)
    }
  )
  for (attempt in attempts) {
    res <- tryCatch(suppressWarnings(suppressMessages(attempt())),
                    error = function(e) NULL)
    if (!is.data.frame(res) || !.RID %in% names(res)) return(NULL)
    ids <- res[[.RID]]
    oids <- res[[.OID]]
    if (!.valid_ids(ids, nrow(before))) return(NULL)
    if (!is.null(oids) && !.valid_ids(oids, offset)) return(NULL)
    same <- tryCatch({
      res[[.RID]] <- NULL
      res[[.OID]] <- NULL
      .same_data(res, after)
    }, error = function(e) FALSE)
    if (same) break
  }
  if (!same) return(NULL)
  out <- list(origin = as.integer(ids),
              other = if (is.null(oids)) NULL else as.integer(oids))
  matches <- .verb_spec(step$verb)$matches
  if (is.null(oids) && is.function(matches)) {
    out$matched <- tryCatch(
      matches(others$call, shadow, bind, env, step$dot)$other,
      error = function(e) NULL)
  }
  out
}

# Describe the other tables: what each one is, the columns rows were matched
# on, and for every row whether it found a partner in the data (`matched`)
# and whether it reached the output (`used`).
.describe_others <- function(others, track, before, step, env) {
  keys_fn <- .verb_spec(step$verb)$keys
  offset <- 0L
  lapply(others$tables, function(tb) {
    n <- nrow(tb$data)
    ids <- offset + seq_len(n)
    offset <<- offset + n
    out <- list(arg = tb$arg, code = tb$code, data = tb$data,
                offset = ids[1] - 1L, keys = NULL, matched = NULL, used = NULL)
    if (!n) out$offset <- offset
    if (is.function(keys_fn)) {
      out$keys <- tryCatch(
        keys_fn(others$call, before, tb$data, env, others$swapped),
        error = function(e) NULL)
    }
    if (!is.null(track$other)) {
      out$used <- ids %in% track$other
      out$matched <- ids %in% track$other[!is.na(track$origin)]
    } else if (!is.null(track$matched)) {
      out$used <- rep(FALSE, n)
      out$matched <- ids %in% track$matched
    }
    out
  })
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

  # Other tables are evaluated from the same random-number state the step
  # started in, and the replay carries on from there, as the real run did.
  others <- NULL
  track <- NULL
  if (!is.null(spec$other)) {
    .set_seed(seed_before)
    others <- .other_tables(step, env)
    if (!is.null(others)) {
      track <- .shadow_others(before, after, step, others, env, seed_before)
    }
    .set_seed(seed_after)
  }

  origin <- NULL
  members <- NULL
  if (spec$rows == "collapse") {
    members <- .collapse_members(before, after, step, hinted = TRUE)
  } else {
    origin <- track$origin %||%
      .shadow_origin(before, after, step, env, seed_before, seed_after)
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
  if (!is.null(others)) {
    d$others <- .describe_others(others, track, before, step, env)
    d$other_origin <- track$other
    keys <- d$others[[1]]$keys$main
    if (length(keys)) d$used <- union(keys, d$used)
  }
  d$unchanged <- .same_data(before, after)
  d
}
