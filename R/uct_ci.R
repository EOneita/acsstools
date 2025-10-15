#' This function calculates a confidence interval from two distributions.

#' This is especially useful if, for example, you are creating a confidence interval for unmatched count technique (UCT) estimates.
#' @param dataframe Input a two distribution dataframe
#' @keywords UCT confidence intervals
#' @export
#' @examples
#' df = data.frame(
#' treat = c("A", "A", "B", "B"),
#' y = c(1, 5, 2, 2))
#' uct_ci(df)


uct_ci <- function(df) {
  require(tidyverse)
  x1 <- df %>% dplyr::filter(treat == "A") %>%  summarize(x1 = mean(y))
  x2 <- df %>% dplyr::filter(treat == "B") %>%  summarize(x2 = mean(y))
  sd1 <- df %>% dplyr::filter(treat == "A") %>%  summarize(sd1 = sd(y))
  sd2 <- df %>% dplyr::filter(treat == "B") %>%  summarize(sd2 = sd(y))
  num1 <- df %>% dplyr::filter(treat == "A") %>%  summarize(num1 = n())
  num2 <- df %>% dplyr::filter(treat == "B") %>%  summarize(num2 = n())
  sd1s <- (sd1^2)/num1
  sd2s <- (sd2^2)/num1
  diff <- x1 - x2
  srs <- sqrt(sd1s + sd2s)
  me <- srs * 1.96
  upper.ci <- diff + me
  lower.ci <- diff - me
  newlist <- list(diff, lower.ci, upper.ci)
  return(newlist)
}