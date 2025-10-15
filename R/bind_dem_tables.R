#Helper function for multiple datasets (for example, pre and post, control and treatment)
# Helper: bind results from up to 4 datasets
#' Title
#'
#' @param ... Up to four data frames (NULLs allowed ans ignored)
#' @param .names Optional character vector of dataset names.
#' @param .fun Function to apply to each dataset (default: `dem_table`).
#'
#' @returns A data.frame (or tibble if dplyr is available).
#'
#' @export
#' @examples
#' df1 <- data.frame(age = 20:24, gender = c(1,0,1,1,0))
#' df2 <- data.frame(age = 30:34, gender = c(0,1,0,1,1))
#' df3 <- data.frame(age = c(25, 40))  # missing gender on purpose
#' bind_dem_tables(df1, df2, df3, .names = c("cohort_A", "cohort_B", "pilot")) #use custom names

bind_dem_tables <- function(..., .names = NULL, .fun = dem_table) {
  # collect and drop NULLs so you can pass fewer than 4
  dots <- Filter(Negate(is.null), list(...))
  n <- length(dots)
  if (n == 0) stop("Provide 1 to 4 datasets.")
  if (n > 4) stop("This helper accepts at most 4 datasets.")
  
  # build names: prefer named args; else use the expressions you passed; else dataset1, ...
  call_names <- sapply(substitute(list(...))[-1], deparse)
  arg_names  <- names(list(...))
  arg_names[is.null(arg_names)] <- ""
  nm <- arg_names
  nm[nm == "" | is.na(nm)] <- call_names[nm == "" | is.na(nm)]
  if (any(nm == "" | is.na(nm))) {
    idx <- which(nm == "" | is.na(nm))
    nm[idx] <- paste0("dataset", seq_along(idx))
  }
  nm <- nm[!sapply(list(...), is.null)]          # drop names for NULLs
  nm <- make.unique(nm)
  
  # allow custom names override
  if (!is.null(.names)) {
    if (length(.names) != n) stop("Length of .names must equal number of datasets provided.")
    nm <- .names
  }

  # compute per-dataset summaries
  res_list <- vector("list", n)
  for (i in seq_len(n)) {
    out <- .fun(dots[[i]])
    if (!is.data.frame(out)) out <- as.data.frame(out, check.names = FALSE)
    out$dataset <- nm[i]
    res_list[[i]] <- out
  }

  # bind rows (use dplyr if available; else base R with column alignment)
  if (requireNamespace("dplyr", quietly = TRUE)) {
    out <- dplyr::bind_rows(res_list)
  } else {
    all_cols <- unique(unlist(lapply(res_list, names)))
    res_list <- lapply(res_list, function(df) {
      miss <- setdiff(all_cols, names(df))
      if (length(miss)) df[miss] <- NA
      df[all_cols]
    })
    out <- do.call(rbind, res_list)
    rownames(out) <- NULL
  }
  out
}
