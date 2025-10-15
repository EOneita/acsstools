#Helper function for multiple datasets (for example, pre and post, control and treatment)
# Helper: bind results from up to 4 datasets
#' Title
#'
#' @param ... Up to four data frames (NULLs allowed and ignored)
#' @param .names Optional character vector of dataset names.
#'
#' @returns A data.frame (or tibble if dplyr is installed) with one row per
#'   dataset and columns: mean_age, median_age, min_age, max_age, gender_ratio,
#'   education_mode, education_mode_prop, dataset.
#'
#' @export
#' @examples
#' df1 <- data.frame(age = 20:24, gender = c(1,0,1,1,0))
#' df2 <- data.frame(age = 30:34, gender = c(0,1,0,1,1))
#' df3 <- data.frame(age = c(25, 40))  # missing gender on purpose
#' dem_summaries(df1, df2, df3, .names = c("cohort_A", "cohort_B", "pilot")) #use custom names

dem_summaries <- function(..., .names = NULL) {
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
# helper: safe mode for character/factor vectors
mode_all <- function(x) {
  x <- as.character(x); x <- x[!is.na(x)]
  if (!length(x)) return(NA_character_)
  tab <- table(x)
  top <- names(tab)[tab == max(tab)]
  paste(top, collapse = ", ")
}

# helper: proportion for that mode
  mode_prop <- function(x) {
    x <- as.character(x)
    x <- x[!is.na(x)]
    if (!length(x)) return(NA_real_)
    tab <- table(x)
    as.numeric(max(tab)) / sum(tab)
  }

dem_table_inner <- function(data) {
    data.frame(
    mean_age = if ("age" %in% names(data)) mean(data$age, na.rm = TRUE) else NA,
    median_age = if ("age" %in% names(data)) median(data$age, na.rm = TRUE) else NA,
    min_age = if ("age" %in% names(data)) min(data$age, na.rm = TRUE) else NA,
    max_age = if ("age" %in% names(data)) max(data$age, na.rm = TRUE) else NA,
    gender_ratio = if ("gender" %in% names(data)) mean(data$gender, na.rm = TRUE) else NA,
    highest_education = if("education" %in% names(data)) mode_all(data$education) else NA_character_,
    highest_education_prop = if("education" %in% names(data)) mode_prop(data$education) else NA_real_,
    ethnicity = if("ethnicity" %in% names(data)) mode_all(data$ethnicity) else NA_character_,
    ethnicity_prop = if("ethnicity" %in% names(data)) mode_prop(data$ethnicity) else NA_real_,
    religion = if("religion" %in% names(data)) mode_all(data$religion) else NA_character_,
    religion_prop = if("religion" %in% names(data)) mode_prop(data$religion) else NA_real_,
    medicine_used = if("medicine_used" %in% names(data)) mode_all(data$medicine_used) else NA_character_,
    medicine_used_prop = if ("medicine_used" %in% names(data)) mode_prop(data$medicine_used) else NA_real_
    )
  }

  # compute per-dataset summaries
  res_list <- vector("list", n)
  for (i in seq_len(n)) {
    out <- dem_table_inner(dots[[i]])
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
