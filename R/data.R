#' Simulated Data for Basic RI-CLPM
#'
#' A simulated dataset used to demonstrate the \code{fit_riclpm} function.
#' It contains longitudinal measurements of two variables (X and Y) across 5 time points.
#'
#' @format A data frame with 1000 observations and 10 variables:
#' \describe{
#'   \item{x1-x5}{Observed scores for variable X at time points 1 to 5.}
#'   \item{y1-y5}{Observed scores for variable Y at time points 1 to 5.}
#' }
#' @source Generated based on the simulation structure of RI-CLPM.
#' @usage data(riclpm_data)
"riclpm_data"

#' Simulated Data for RI-CLPM with Covariates (Z)
#'
#' A simulated dataset containing longitudinal measurements of two constructs (X and Y) 
#' over 5 time points, along with additional covariates (Z).
#' 
#' This dataset is derived from the example data provided by Jeroen D. Mulder.
#'
#' @format A data frame with 1000 rows (participants) and 12 variables:
#' \describe{
#'   \item{x1-x5}{Observed scores for construct X at time points 1 to 5.}
#'   \item{y1-y5}{Observed scores for construct Y at time points 1 to 5.}
#'   \item{z1}{Covariate 1 }
#'   \item{z2}{Covariate 2 }
#' }
#' 
#' @source \url{https://jeroendmulder.github.io/RI-CLPM/lavaan.html}
#' @usage data(riclpm_z_data)
"riclpm_z_data"