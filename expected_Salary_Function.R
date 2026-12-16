

#' NBA Salary Prediction and Surplus Value Calculation
#'
#' @description
#' Uses a fitted linear regression to calculate each player's expected salary
#' using their impact score, and computes the difference against their actual
#' salary, as well as the ratio of their expected salary to the actual salary.
#'
#' @param df Data Frame which contains the columns for impact score and salary
#' @param name2 Lm object fitted with salary as the response variable
#' and impact score as the as the explanatory variable
#'
#' @returns A data frame matching df with two new columns: expected salary,
#' salary difference, and salary ratio
#'
#' @details
#' This function applies a linear regression model that was made using impact
#' score as the predictor and salary as the response so that the same intercept
#' and slope are used across datasets. Expected salary is the value that the 
#' player is producing at using their box score metrics, and salary difference
#' and salary ratio are metrics for indicating the players that are producing 
#' more or less than they are paid.
#'
add_Expected_Salary <- function(df, model) {
  df |>
    mutate(
      expected_Salary = predict(model, newdata = df),
      salary_Diff = expected_Salary - salary,
      salary_Ratio = expected_Salary / salary
    )
}