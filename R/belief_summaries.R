#Function for creating a beliefs table: summarise 5-point Likert items (mean ± 95% CI) across one or more datasets
#'
#' @description
#' Computes per-item summaries for 5-point Likert responses in one or more
#' data frames. Text responses are recoded to numeric scores
#' (1 = "strongly disagree" … 5 = "strongly agree"); "Don't know"/DK variants
#' are treated as `NA`. For each selected column, the function returns
#' \code{n}, \code{mean}, \code{sd}, \code{se}, and a 95% t-interval
#' (\code{ci_lower}, \code{ci_upper}). Results from multiple datasets are
#' stacked with a \code{dataset} column.
#'
#' @param ... One to four data frames. `NULL`s are allowed and ignored.
#' @param .names Optional character vector of dataset names. Must have the same
#'   length as the number of non-`NULL` datasets passed via \code{...}. If
#'   omitted, names are inferred from argument names/expressions or generated as
#'   \code{"dataset1"}, \code{"dataset2"}, etc.
#' @param likert_cols Optional character vector of column names to analyse.
#'   If `NULL` (default), the function auto-selects all character or factor
#'   columns in each dataset.
#' @param map A named character-to-numeric mapping for Likert labels. The
#'   default is:
#'   \preformatted{
#'   c("strongly disagree" = 1,
#'     "disagree" = 2,
#'     "neither agree nor disagree" = 3,
#'     "agree" = 4,
#'     "strongly agree" = 5)
#'   }
#'   Matching is case-insensitive after trimming whitespace.
#' @param dk_values Character vector of values that should be treated as
#'   "Don't know" and recoded to `NA`. Matching is case-insensitive. Defaults to
#'   \code{c("dk", "don't know", "dont know", "don’t know")}.
#'
#' @details
#' The 95% confidence interval is computed as a t-interval:
#' \eqn{\bar{x} \pm t_{0.975,\,n-1}\,\mathrm{SE}}, where
#' \eqn{\mathrm{SE} = s / \sqrt{n}} and \eqn{s} is the sample standard
#' deviation of the recoded 1–5 scores. If \eqn{n \le 1}, \code{sd}, \code{se},
#' and CI bounds are returned as \code{NA}.
#'
#' If a dataset contains no qualifying Likert columns (per \code{likert_cols}
#' or auto-detection), it is skipped with a warning.
#'
#' @return
#' A data frame (or tibble if \pkg{dplyr} is installed) with one row per item
#' per dataset and the columns:
#' \itemize{
#'   \item \code{dataset} — dataset label
#'   \item \code{item} — column name
#'   \item \code{n}, \code{mean}, \code{sd}, \code{se}
#'   \item \code{ci_lower}, \code{ci_upper}
#' }
#'
#' @section Custom scales:
#' To support a different Likert scale (e.g., 7-point), pass a different
#' \code{map}, and optionally expand \code{dk_values}.
#'
#' @examples
#' df_belief <- data.frame(
#'   bears_easy_find = c("Strongly agree", "Disagree",
#'                       "Neither agree nor disagree", "Disagree"),
#'   bear_product_beneficial = c("Strongly disagree", NA, "Disagree", "Agree"),
#'   bears_important_heritage_vietnam = c("Strongly agree", "Strongly agree",
#'                                        "Agree", "Don't know")
#' )
#'
#' # Single dataset
#' belief_summaries(df_belief)
#'
#' # Multiple datasets with custom names
#' belief_summaries(df_belief, df_belief, .names = c("wave1", "wave2"))
#'
#' # Restrict to specific columns
#' belief_summaries(df_belief,
#'                  likert_cols = c("bears_easy_find", "bear_product_beneficial"))
#'
#' # Use a custom mapping (e.g., localized labels)
#' belief_summaries(
#'   df_belief,
#'   map = c("sd" = 1, "d" = 2, "n" = 3, "a" = 4, "sa" = 5),
#'   dk_values = c("dk", "don't know")
#' )
#'
#' @seealso \code{\link[stats]{qt}}, \code{\link[base]{table}}
#' @family survey summarizers
#' @export
belief_summaries <- function(..., .names = NULL, likert_cols = NULL,
                             map = c("strongly disagree" = 1,
                                     "disagree" = 2,
                                     "neither agree nor disagree" = 3,
                                     "agree" = 4,
                                     "strongly agree" = 5),
                             dk_values = c("dk", "don't know", "dont know", "don’t know")) {
  ## ---- collect inputs (ignore NULLs) ----
  dots <- Filter(Negate(is.null), list(...))
  n <- length(dots)
  if (n == 0) stop("Provide 1 to 4 datasets.")
  if (n > 4) stop("This function accepts at most 4 datasets.")

  ## ---- derive dataset names ----
  call_names <- sapply(substitute(list(...))[-1], deparse)
  arg_names  <- names(list(...))
  arg_names[is.null(arg_names)] <- ""
  nm <- arg_names
  nm[nm == "" | is.na(nm)] <- call_names[nm == "" | is.na(nm)]
  if (any(nm == "" | is.na(nm))) {
    idx <- which(nm == "" | is.na(nm))
    nm[idx] <- paste0("dataset", seq_along(idx))
  }
  nm <- nm[!sapply(list(...), is.null)]
  nm <- make.unique(nm)
  if (!is.null(.names)) {
    if (length(.names) != n) stop("Length of .names must equal number of datasets provided.")
    nm <- .names
  }

  ## ---- helpers: recode + per-column stats ----
  map_vals <- unname(map)
  names(map_vals) <- tolower(names(map))
  dk_vals_lc <- tolower(dk_values)

  recode_likert <- function(x) {
    z <- as.character(x)
    z_lower <- tolower(trimws(z))
    z_lower[z_lower %in% dk_vals_lc] <- NA_character_   # DK -> NA
    out <- rep(NA_real_, length(z_lower))
    matched <- z_lower %in% names(map_vals)
    out[matched] <- map_vals[z_lower[matched]]
    out
  }

  col_summ <- function(v) {
    v <- recode_likert(v)
    n <- sum(!is.na(v))
    m <- if (n) mean(v, na.rm = TRUE) else NA_real_
    s <- if (n > 1) sd(v, na.rm = TRUE) else NA_real_
    se <- if (n > 1) s / sqrt(n) else NA_real_
    tcrit <- if (n > 1) stats::qt(0.975, df = n - 1) else NA_real_
    data.frame(
      n = n,
      mean = m,
      sd = s,
      se = se,
      ci_lower = if (n > 1) m - tcrit * se else NA_real_,
      ci_upper = if (n > 1) m + tcrit * se else NA_real_
    )
  }

  ## ---- compute per-dataset, per-item, then bind ----
  out_list <- vector("list", n)
  for (i in seq_len(n)) {
    data_i <- dots[[i]]

    # choose columns for this dataset
    cols_i <- if (is.null(likert_cols)) {
      names(data_i)[vapply(data_i, \(x) is.character(x) || is.factor(x), logical(1))]
    } else {
      intersect(likert_cols, names(data_i))
    }
    if (!length(cols_i)) {
      warning(sprintf("No Likert columns found in dataset '%s'. Skipping.", nm[i]))
      next
    }

    pieces <- lapply(cols_i, function(col) {
      res <- col_summ(data_i[[col]])
      res$item <- col
      res$dataset <- nm[i]
      res
    })
    out_list[[i]] <- do.call(rbind, pieces)
  }

  # drop any NULL entries (if all columns skipped)
  out_list <- Filter(Negate(is.null), out_list)
  if (!length(out_list)) {
    stop("No results to return (no Likert columns found in any dataset).")
  }

  if (requireNamespace("dplyr", quietly = TRUE)) {
    out <- dplyr::bind_rows(out_list)
  } else {
    out <- do.call(rbind, out_list)
    rownames(out) <- NULL
  }

  # tidy column order
  out[, c("dataset", "item", "n", "mean", "sd", "se", "ci_lower", "ci_upper")]
}