 #' Function that takes demographics from a dataset and creates a table
#'
#' @param data A dataset with specific column names: age, gender, education, ethnicity, religion, medicine_used
#'
#' @returns A tibble of calculated values
#'
#' @export
#' @examples
#' df <- data.frame(
#'   age = c(25, 30, 35, 40),
#'   gender = c(0, 1, 1, 0),
#'   education = factor(c("BA", "MA", "BA", NA)),
#'   ethnicity = factor(c("Kinh", "Kinh", "Thai", "Kinh")),
#'   religion = factor(c("Ancestor spirits", "Ancestor spirits", "Christian", "Christian")),
#'   medicine_used = factor(c("Western", "Western", "Animal-based", "Western"))
#' )
#' dem_table(df)

dem_table <- function(data) {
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

  out <- tibble::tibble(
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
  out
}
