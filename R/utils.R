# =============================================================================
# R/utils.R -- small shared helpers
#
# .fmt_cells() and the "stringify in R, never format in JS" rule are carried
# over from animatedplyr 0.1.0 (project 165, R/utils.R).
# =============================================================================

`%||%` <- function(x, y) if (is.null(x)) y else x

# Format a vector for display. Returns a character vector the same length as
# `x`; missing values stay NA so the player can style them.
.fmt_cells <- function(x) {
  n <- vctrs::vec_size(x)
  if (n == 0L) return(character(0))
  out <- if (is.data.frame(x)) {
    rep(paste0("<df[,", ncol(x), "]>"), n)
  } else if (is.list(x)) {
    vapply(x, function(v) paste0("<", pillar::type_sum(v), ">"), character(1))
  } else if (is.numeric(x) && !is.factor(x) && is.null(attr(x, "class"))) {
    vapply(x, function(v) format(v, digits = 4, trim = TRUE,
                                 scientific = abs(v) >= 1e15 && is.finite(v)),
           character(1))
  } else {
    as.character(x)
  }
  out <- unname(out)
  na <- if (is.list(x) && !is.data.frame(x)) rep(FALSE, n) else is.na(x)
  if (is.data.frame(x)) na <- rep(FALSE, n)
  out[na] <- NA_character_
  out
}

.type_abbr <- function(x) {
  tryCatch(as.character(pillar::type_sum(x)), error = function(e) class(x)[1])
}

# One-line deparse that never truncates.
.deparse1 <- function(expr) {
  paste(trimws(deparse(expr, width.cutoff = 500L)), collapse = " ")
}

.plural <- function(n, one, many = paste0(one, "s")) {
  paste(format(n, big.mark = ","), if (n == 1) one else many)
}

.dims_text <- function(d) {
  paste0(format(d[1], big.mark = ","), " \u00d7 ", d[2])
}

.list_text <- function(x, max = 4L) {
  if (length(x) > max) {
    x <- c(x[seq_len(max)], paste0("+", length(x) - max, " more"))
  }
  paste(x, collapse = ", ")
}

# Global RNG state, so a step can be replayed with identical random draws.
.get_seed <- function() {
  if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) {
    get(".Random.seed", envir = globalenv())
  } else {
    NULL
  }
}

.set_seed <- function(seed) {
  if (is.null(seed)) {
    if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) {
      rm(".Random.seed", envir = globalenv())
    }
  } else {
    assign(".Random.seed", seed, envir = globalenv())
  }
  invisible(NULL)
}

# Are two data frames the same data (names, values, grouping)?
.same_data <- function(a, b) {
  if (!identical(names(a), names(b)) || nrow(a) != nrow(b)) return(FALSE)
  if (!identical(dplyr::group_vars(a), dplyr::group_vars(b))) return(FALSE)
  if (inherits(a, "rowwise_df") != inherits(b, "rowwise_df")) return(FALSE)
  for (i in seq_along(a)) {
    if (!identical(a[[i]], b[[i]])) return(FALSE)
  }
  TRUE
}

.plain_df <- function(df, cols = names(df)) {
  out <- as.data.frame(dplyr::ungroup(df))[, cols, drop = FALSE]
  attr(out, "row.names") <- .set_row_names(nrow(df))
  out
}
