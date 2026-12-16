calc_Impact <- function(df, b) {
  df |>
    mutate(
      z_PTS = (PTS - b$m_PTS) / b$s_PTS,
      z_TRB = (TRB - b$m_TRB) / b$s_TRB,
      z_AST = (AST - b$m_AST) / b$s_AST,
      impact_Score = (0.50 * z_PTS) + (0.25 * z_TRB) + (0.25 * z_AST)
    )
}

#' Basketball Impact Calculator
#'
#' @description
#' This function will take PPG, RPG, and APG, and use it to create a combined 
#' metric to measure overall impact
#'
#' @param df Data Frame that contains PPG, RPG, and APG
#' @param b Data Frame that contains baseline league averages and standard 
#' deviations for PTS, TRB, and AST
#'
#' @returns A matching data frame to df, but with new columns added for 
#' standardized PTS, TRB, AST, and a weighted total
#'
#' @details
#' This function standardized basketball boxscore statistics (PPG, TRB, AST) 
#' using pre-calculated mean and standard deviation values. The Z scores of the
#' three stats are calculated, and then added up to a total using the weights
#' 0.5 for PTS, and 0.25 for TRB and AST to make a composite score for impact.
#'
calc_Impact <- function(df, b) {
  df |>
    mutate(
      z_PTS = (PTS - b$m_PTS) / b$s_PTS,
      z_TRB = (TRB - b$m_TRB) / b$s_TRB,
      z_AST = (AST - b$m_AST) / b$s_AST,
      impact_Score = (0.50 * z_PTS) + (0.25 * z_TRB) + (0.25 * z_AST)
    )
}