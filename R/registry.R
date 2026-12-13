# =============================================================================
# R/registry.R -- what the package knows about individual verbs
#
# This is deliberately small. A verb entry can supply
#   rows      a hint for row tracking when it cannot be worked out from the
#             data alone ("preserved": rows in == rows out, "collapse": many
#             rows become one)
#   describe  wording for the animation's captions
#   explain   per-row reasons (why was this row dropped?)
# A verb with no entry still animates, using generic captions.
# =============================================================================

.registry <- new.env(parent = emptyenv())

#' Teach animate() about a verb
#'
#' [animate()] works out what a step did by comparing the data before and
#' after it, so most data-first functions animate without being registered.
#' Register a verb to improve its captions, or to help row tracking for verbs
#' whose effect cannot be recovered from the data alone.
#'
#' @param verb Function name, e.g. `"slice_max"`.
#' @param rows How the verb treats rows. `"auto"` (default) lets the diff
#'   engine work it out. `"preserved"` promises the output has the same rows
#'   in the same order as the input. `"collapse"` says groups of input rows
#'   become output rows, as in `summarise()`.
#' @param describe Optional `function(ctx)` returning a named list of
#'   captions that override the generic ones. Names are animation phases:
#'   `before`, `focus`, `mark`, `remove`, `reorder`, `columns`, `group`,
#'   `gather`, `collapse`, `after`. `ctx` is a list with `verb`, `code`,
#'   `call`, `args` (the unevaluated arguments), `before`, `after` and `diff`.
#' @param explain Optional `function(ctx, rows)` returning a character vector
#'   the same length as `rows`: a reason shown beside each of those input
#'   rows when it is removed (`NA` for none).
#' @param other Optional names of the arguments that hold further input
#'   tables, e.g. `"y"` for a join. Use `"..."` for a verb such as
#'   `bind_rows()` that takes all its tables in `...`; such a verb becomes a
#'   pipeline step with the first unnamed argument as its data. The other
#'   tables are drawn beside the data, and rows that come from them are
#'   traced to their source.
#'
#' @return The previous registration for `verb`, invisibly.
#' @export
#'
#' @examples
#' register_verb("slice_max", describe = function(ctx) {
#'   list(mark = "Keep only the rows with the largest values")
#' })
register_verb <- function(verb, rows = c("auto", "preserved", "collapse"),
                          describe = NULL, explain = NULL, other = NULL) {
  stopifnot(is.character(verb), length(verb) == 1L, nzchar(verb))
  rows <- match.arg(rows)
  if (!is.null(other) && !is.character(other)) {
    rlang::abort("`other` must be a character vector or NULL.")
  }
  if (!is.null(describe) && !is.function(describe)) {
    rlang::abort("`describe` must be a function or NULL.")
  }
  if (!is.null(explain) && !is.function(explain)) {
    rlang::abort("`explain` must be a function or NULL.")
  }
  old <- .registry[[verb]]
  .registry[[verb]] <- list(rows = rows, describe = describe,
                            explain = explain, other = other)
  invisible(old)
}

#' @rdname register_verb
#' @return `registered_verbs()` returns the names of all registered verbs.
#' @export
registered_verbs <- function() sort(ls(.registry))

.verb_spec <- function(verb) {
  (if (is.character(verb) && length(verb) == 1L) .registry[[verb]]) %||%
    list(rows = "auto", describe = NULL, explain = NULL, other = NULL)
}

# Internal extras for built-in verbs that combine tables:
#   keys     function(call, main, other, env, swapped) -> list(main, other,
#            text): the columns rows are matched on
#   matches  function(call, shadow, tables, env, dot) -> ids of the other
#            tables' rows that found a partner, for verbs whose output does
#            not contain those rows (semi_join, anti_join, nest_join)
.register_extra <- function(verb, ...) {
  .registry[[verb]] <- utils::modifyList(.registry[[verb]], list(...))
}

# ---- generic captions ------------------------------------------------------

.grouping_text <- function(g) {
  if (g$rowwise) return("rowwise")
  if (!length(g$vars)) return(NULL)
  paste0("grouped by ", paste(g$vars, collapse = ", "),
         " (", .plural(g$n, "group"), ")")
}

.default_labels <- function(ctx) {
  d <- ctx$diff
  nb <- d$dims$before
  na <- d$dims$after
  cols <- d$cols
  gtxt <- .grouping_text(d$groups$before)
  lab <- list(
    before = paste0("Input: ", .dims_text(nb),
                    if (!is.null(gtxt)) paste0(", ", gtxt)),
    after = paste0("Result: ", .dims_text(na),
                   if (!is.null(.grouping_text(d$groups$after)))
                     paste0(", ", .grouping_text(d$groups$after)))
  )
  if (length(d$used)) {
    lab$focus <- paste0("This step reads: ", .list_text(d$used))
  }

  col_bits <- c(
    if (length(cols$added)) paste0("new: ", .list_text(cols$added)),
    if (length(cols$modified)) paste0("changed: ", .list_text(cols$modified)),
    if (nrow(cols$renamed)) paste0(
      "renamed: ", .list_text(paste0(cols$renamed$from, " \u2192 ",
                                     cols$renamed$to))),
    if (cols$reordered) "columns reordered"
  )
  if (length(col_bits)) {
    lab$columns <- paste0("Columns \u2014 ", paste(col_bits, collapse = "; "))
  }

  if (d$kind == "rowwise") {
    n_drop <- length(d$dropped_rows)
    bits <- c(
      if (n_drop) paste0(.plural(n_drop, "row"), " of ",
                         format(nb[1], big.mark = ","), " will be removed"),
      if (length(cols$dropped)) paste0(
        .plural(length(cols$dropped), "column"), " will be removed: ",
        .list_text(cols$dropped))
    )
    if (length(bits)) {
      lab$mark <- paste(bits, collapse = "; ")
      lab$remove <- paste0("Removed. ", .dims_text(c(na[1], nb[2] - length(cols$dropped))),
                           " remain")
    }
    extra <- c(
      if (length(d$new_rows)) paste0(.plural(length(d$new_rows), "row"),
                                     " added"),
      if (length(d$copied_rows)) paste0(.plural(length(d$copied_rows), "row"),
                                        " are copies of other rows")
    )
    lab$reorder <- paste(c(if (d$rows_reordered) "Rows move into their new order",
                           extra), collapse = "; ")
    if (d$groups$changed) {
      lab$group <- if (length(d$groups$after$vars)) {
        paste0("Rows are now ", .grouping_text(d$groups$after),
               ". No values changed.")
      } else if (d$groups$after$rowwise) {
        "Each row is now its own group. No values changed."
      } else {
        "Grouping removed. No values changed."
      }
    }
  } else if (d$kind == "collapse") {
    by <- if (length(d$keys)) paste0(" by ", paste(d$keys, collapse = ", ")) else ""
    lab$group <- if (length(d$keys)) {
      paste0("Each row belongs to one group", by)
    } else {
      "All rows form a single group"
    }
    lab$gather <- "Rows of the same group gather together"
    lab$collapse <- paste0(
      format(nb[1], big.mark = ","), " rows collapse into ",
      .plural(na[1], "row"),
      if (length(cols$added)) paste0(", computing ", .list_text(cols$added)))
  } else {
    lab$after <- paste0(lab$after, " (row-by-row tracking unavailable)")
  }
  lab
}

.default_notes <- function(ctx) {
  d <- ctx$diff
  nb <- d$dims$before
  na <- d$dims$after
  notes <- character(0)
  if (isTRUE(d$unchanged)) {
    notes <- c(notes, "This step did not change the data.")
  } else if (nb[1] > 0 && na[1] == 0) {
    notes <- c(notes, "No rows remain after this step.")
  }
  if (nb[1] == 0) {
    notes <- c(notes, "The input has 0 rows.")
  }
  if (d$provenance == "inferred" && d$kind == "rowwise" &&
      length(d$dropped_rows) && .verb_spec(ctx$verb)$rows == "auto") {
    notes <- c(notes, paste0(
      "Rows were matched to their origin by comparing values, ",
      "so identical rows may be paired arbitrarily."))
  }
  if (d$kind == "unknown") {
    notes <- c(notes, paste0(
      "animate() could not track individual rows through ", ctx$verb,
      "(), so it shows the data before and after."))
  }
  if (length(d$cols$retyped)) {
    types <- vapply(d$cols$retyped, function(cn) {
      paste0(cn, " (", .type_abbr(ctx$before[[cn]]), " \u2192 ",
             .type_abbr(ctx$after[[cn]]), ")")
    }, character(1))
    notes <- c(notes, paste0("Type changed: ", .list_text(types)))
  }
  notes
}

# Merge generic captions with a verb's own.
.step_text <- function(ctx) {
  labels <- .default_labels(ctx)
  spec <- .verb_spec(ctx$verb)
  if (is.function(spec$describe)) {
    own <- tryCatch(spec$describe(ctx), error = function(e) NULL)
    if (is.list(own)) {
      own <- own[vapply(own, function(v) is.character(v) && length(v) == 1L,
                        logical(1))]
      labels[names(own)] <- own
    }
  }
  notes <- c(labels$note, .default_notes(ctx))
  labels$note <- NULL
  list(labels = labels, notes = as.character(notes))
}

# ---- built-in verbs --------------------------------------------------------

# Unnamed arguments of the call, minus the data placeholder.
.positional_args <- function(ctx) {
  args <- ctx$args
  args[rlang::names2(args) == ""]
}

.describe_filter <- function(ctx) {
  conds <- vapply(.positional_args(ctx), .deparse1, character(1))
  d <- ctx$diff
  n_drop <- length(d$dropped_rows)
  nb <- d$dims$before[1]
  out <- list(focus = paste0("Check every row: ",
                             paste(conds, collapse = "  AND  ")))
  if (n_drop) {
    out$mark <- paste0(.plural(n_drop, "row"), " of ",
                       format(nb, big.mark = ","),
                       " fail the condition (FALSE or NA) and will be dropped")
    out$remove <- paste0(.plural(nb - n_drop, "row"), " kept")
  } else if (nb > 0) {
    out$note <- "Every row satisfies the condition, so nothing is filtered out."
  }
  out
}

.explain_filter <- function(ctx, rows) {
  conds <- .positional_args(ctx)
  if (!length(conds) || !is.null(ctx$args[[".by"]])) {
    return(rep(NA_character_, length(rows)))
  }
  results <- lapply(conds, function(cond) {
    call <- rlang::call2("mutate", .PREV, .animate_cond = cond, .ns = "dplyr")
    val <- tryCatch(
      suppressWarnings(suppressMessages(
        .eval_step(list(call = call, dot = ctx$dot), ctx$before, ctx$env)
      ))[[".animate_cond"]],
      error = function(e) NULL)
    if (is.logical(val) && length(val) == nrow(ctx$before)) val[rows] else NULL
  })
  vapply(seq_along(rows), function(i) {
    why <- character(0)
    for (k in seq_along(conds)) {
      v <- results[[k]][i]
      if (is.null(results[[k]]) || isTRUE(v)) next
      why <- c(why, paste0(.deparse1(conds[[k]]), " is ",
                           if (is.na(v)) "NA" else "FALSE"))
    }
    if (length(why)) paste(why, collapse = "; ") else NA_character_
  }, character(1))
}

.describe_arrange <- function(ctx) {
  keys <- vapply(.positional_args(ctx), function(a) {
    if (rlang::is_call(a, "desc") && length(a) == 2L) {
      paste0(.deparse1(a[[2]]), " (descending)")
    } else {
      paste0(.deparse1(a), " (ascending)")
    }
  }, character(1))
  if (!length(keys)) return(list())
  out <- list(focus = paste0("Sort by ", paste(keys, collapse = ", then ")),
              reorder = "Rows move into sorted order. No rows are added or removed.")
  if (!isTRUE(ctx$diff$rows_reordered) && ctx$diff$dims$before[1] > 1) {
    out$note <- "The rows were already in this order."
  }
  out
}

.describe_mutate <- function(ctx) {
  named <- ctx$args[rlang::names2(ctx$args) != ""]
  named <- named[!startsWith(names(named), ".")]
  if (!length(named)) return(list())
  list(focus = paste0("Compute ", .list_text(
    paste0(names(named), " = ", vapply(named, .deparse1, character(1))), 3L)))
}

.describe_select <- function(ctx) {
  d <- ctx$diff
  list(focus = paste0("Keep ", .plural(d$dims$after[2], "column"), " of ",
                      d$dims$before[2]))
}

.describe_group_by <- function(ctx) {
  g <- ctx$diff$groups$after
  if (!length(g$vars)) return(list())
  list(
    focus = paste0("Group rows that share the same ",
                   paste(g$vars, collapse = " + ")),
    group = paste0(.plural(g$n, "group"), " formed. The data is unchanged: ",
                   "still ", .dims_text(ctx$diff$dims$after),
                   ". The next step will work group by group.")
  )
}

.describe_summarise <- function(ctx) {
  d <- ctx$diff
  named <- ctx$args[rlang::names2(ctx$args) != ""]
  named <- named[!startsWith(names(named), ".")]
  what <- if (length(named)) {
    .list_text(paste0(names(named), " = ",
                      vapply(named, .deparse1, character(1))), 3L)
  } else {
    "one row"
  }
  out <- list(collapse = paste0(
    "Each group collapses to one row: ", what, " (",
    format(d$dims$before[1], big.mark = ","), " rows \u2192 ",
    format(d$dims$after[1], big.mark = ","), ")"))
  if (length(d$keys)) {
    out$group <- paste0("Rows are split by ", paste(d$keys, collapse = " + "),
                        if (length(d$groups$before$vars))
                          ", the grouping set earlier by group_by()")
  }
  out
}

.describe_count <- function(ctx) {
  list(collapse = paste0(
    "Count the rows in each group (",
    format(ctx$diff$dims$before[1], big.mark = ","), " rows \u2192 ",
    .plural(ctx$diff$dims$after[1], "row"), ")"))
}

# ---- verbs that combine tables ---------------------------------------------

.short_code <- function(x, max = 30L) {
  if (nchar(x) > max) paste0(substr(x, 1L, max - 1L), "\u2026") else x
}

# The columns a join matches on. `swapped` is TRUE when the pipeline's data
# was passed as `y`, so that the other table is `x`.
.join_keys <- function(call, main, other, env, swapped = FALSE) {
  args <- as.list(call)[-1]
  xn <- if (swapped) names(other) else names(main)
  yn <- if (swapped) names(main) else names(other)
  cond <- NULL
  if (is.null(args[["by"]])) {
    kx <- ky <- intersect(xn, yn)
  } else {
    by <- tryCatch(eval(args[["by"]], env), error = function(e) NULL)
    if (is.null(by)) {
      kx <- ky <- intersect(xn, yn)
    } else if (is.character(by)) {
      ky <- unname(by)
      kx <- rlang::names2(by)
      kx[kx == ""] <- ky[kx == ""]
    } else if (inherits(by, "dplyr_join_by")) {
      kx <- by$x
      ky <- by$y
      cond <- by$condition
    } else if (is.list(by) && all(c("x", "y") %in% names(by))) {
      kx <- as.character(by$x)
      ky <- as.character(by$y)
    } else {
      return(NULL)
    }
  }
  if (length(kx) != length(ky)) return(NULL)
  cond <- cond %||% rep("==", length(kx))
  text <- ifelse(kx == ky & cond == "==", kx,
                 paste(kx, ifelse(cond == "==", "=", cond), ky))
  ok <- kx %in% xn & ky %in% yn
  list(main = unique(if (swapped) ky[ok] else kx[ok]),
       other = unique(if (swapped) kx[ok] else ky[ok]),
       text = paste(text, collapse = ", "))
}

# Which rows found a partner, for joins that do not carry the other table's
# rows into their output: replay the step as an inner join.
.join_matches <- function(call, shadow, tables, env, dot = FALSE) {
  args <- as.list(call)[-1]
  keep <- args[names(args) %in% c("x", "y", "by", "copy", "na_matches")]
  inner <- rlang::call2("inner_join", !!!keep, .ns = "dplyr")
  res <- suppressWarnings(suppressMessages(
    .eval_step(list(call = inner, dot = dot), shadow, env, tables)))
  list(main = unique(res[[.RID]]), other = unique(res[[.OID]]))
}

.describe_join <- function(ctx) {
  d <- ctx$diff
  o <- d$others[[1]]
  if (is.null(o)) return(list())
  verb <- ctx$verb
  nm <- .short_code(o$code)
  n_in <- d$dims$before[1]
  n_drop <- length(d$dropped_rows)
  n_new <- length(d$new_rows)
  n_copy <- length(d$copied_rows)
  out <- list()

  if (verb == "cross_join") {
    out$reorder <- paste0("Every row is paired with every row of ", nm, " (",
                          format(n_in, big.mark = ","), " \u00d7 ",
                          format(nrow(o$data), big.mark = ","), " = ",
                          .plural(d$dims$after[1], "row"), ")")
  } else {
    if (nzchar(o$keys$text %||% "")) {
      out$focus <- paste0("Look for each row's match in ", nm, " by ",
                          o$keys$text)
    }
    has <- if (verb == "anti_join") "have a match" else "have no match"
    if (n_drop) {
      out$mark <- paste0(.plural(n_drop, "row"), " of ",
                         format(n_in, big.mark = ","), " ",
                         if (n_drop == 1) sub("have", "has", has) else has,
                         " in ", nm, " and will be dropped")
      out$remove <- paste0(.plural(n_in - n_drop, "row"), " kept")
    } else if (n_in > 0 && verb %in% c("inner_join", "semi_join", "anti_join")) {
      out$note <- if (verb == "anti_join") {
        paste0("No row has a match in ", nm, ", so nothing is removed.")
      } else {
        paste0("Every row has a match in ", nm, ", so nothing is removed.")
      }
    }
    bits <- c(
      if (n_copy) paste0(
        .plural(n_copy, "row is a repeat", "rows are repeats"),
        ": a row appears once for each match in ", nm),
      if (n_new) paste0(
        .plural(n_new, "row", "rows"), " of ", nm,
        if (n_new == 1) " has" else " have",
        " no match here and ", if (n_new == 1) "is" else "are",
        " added as ", if (n_new == 1) "a new row" else "new rows")
    )
    if (length(bits)) out$reorder <- paste(bits, collapse = "; ")
  }

  if (length(d$cols$added) && !verb %in% c("semi_join", "anti_join")) {
    n_na <- if (is.null(d$other_origin)) 0L else {
      sum(!is.na(d$origin) & is.na(d$other_origin))
    }
    out$columns <- paste0(
      "Columns from ", nm, " are attached: ", .list_text(d$cols$added),
      if (n_na) paste0(" (NA for the ", .plural(n_na, "row"),
                       " with no match)"),
      if (nrow(d$cols$renamed)) paste0(
        "; renamed to tell the tables apart: ",
        .list_text(paste0(d$cols$renamed$from, " \u2192 ",
                          d$cols$renamed$to))))
  }
  out
}

.explain_join <- function(ctx, rows) {
  o <- ctx$diff$others[[1]]
  if (is.null(o)) return(rep(NA_character_, length(rows)))
  rep(paste0(if (ctx$verb == "anti_join") "has a match in " else "no match in ",
             .short_code(o$code, 20L)), length(rows))
}

.other_names <- function(d) {
  .list_text(vapply(d$others, function(o) .short_code(o$code), character(1)), 3L)
}

.describe_bind_rows <- function(ctx) {
  d <- ctx$diff
  if (!length(d$others)) return(list())
  n_new <- length(d$new_rows)
  out <- list(reorder = paste0(
    .plural(n_new, "row"), " from ", .other_names(d),
    if (n_new == 1) " is" else " are", " stacked underneath"))
  if (length(d$cols$added)) {
    out$columns <- paste0(
      "Columns are matched by name. Only in ", .other_names(d), ": ",
      .list_text(d$cols$added), " (NA for the rows above)")
  }
  out
}

.describe_bind_cols <- function(ctx) {
  d <- ctx$diff
  if (!length(d$others) || !length(d$cols$added)) return(list())
  list(columns = paste0(
    "Columns of ", .other_names(d), " are placed alongside, row by row: ",
    .list_text(d$cols$added)))
}

.register_builtin <- function() {
  register_verb("filter", describe = .describe_filter, explain = .explain_filter)
  register_verb("arrange", describe = .describe_arrange)
  register_verb("select", rows = "preserved", describe = .describe_select)
  register_verb("rename", rows = "preserved")
  register_verb("rename_with", rows = "preserved")
  register_verb("relocate", rows = "preserved")
  register_verb("mutate", rows = "preserved", describe = .describe_mutate)
  register_verb("transmute", rows = "preserved", describe = .describe_mutate)
  register_verb("group_by", rows = "preserved", describe = .describe_group_by)
  register_verb("ungroup", rows = "preserved")
  register_verb("rowwise", rows = "preserved")
  register_verb("summarise", rows = "collapse", describe = .describe_summarise)
  register_verb("summarize", rows = "collapse", describe = .describe_summarise)
  register_verb("reframe", rows = "collapse")
  register_verb("count", rows = "collapse", describe = .describe_count)
  register_verb("tally", rows = "collapse", describe = .describe_count)

  for (v in c("inner_join", "left_join", "right_join", "full_join",
              "semi_join", "anti_join", "cross_join", "nest_join")) {
    register_verb(v, describe = .describe_join, explain = .explain_join,
                  other = "y")
    if (v != "cross_join") .register_extra(v, keys = .join_keys)
  }
  for (v in c("semi_join", "anti_join", "nest_join")) {
    .register_extra(v, matches = .join_matches)
  }
  register_verb("bind_rows", describe = .describe_bind_rows, other = "...")
  register_verb("bind_cols", rows = "preserved",
                describe = .describe_bind_cols, other = "...")
}

.onLoad <- function(libname, pkgname) {
  .register_builtin()
}
