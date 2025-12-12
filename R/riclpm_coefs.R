#' Extract Path Coefficients from RI-CLPM and CLPM
#'
#' @description
#' Extracts and organizes core path coefficients from a `lavaan` object fitted via \code{\link{fit_riclpm}}.
#' 
#' This function automatically detects the model structure (RI-CLPM vs. CLPM) and returns a clean, 
#' publication-ready data frame containing estimates, standard errors, and significance levels.
#'
#' @details
#' The coefficients are extracted and sorted in the following logical order to facilitate interpretation:
#' \enumerate{
#'   \item **Random Intercepts** (Covariances and Variances; RI-CLPM only)
#'   \item **Cross-Lagged Paths** (X -> Y)
#'   \item **Cross-Lagged Paths** (Y -> X)
#'   \item **Autoregressive Paths** (X -> X)
#'   \item **Autoregressive Paths** (Y -> Y)
#'   \item **Concurrent Covariances** (Residuals)
#' }
#'
#' @param object A `lavaan` object returned by the \code{\link{fit_riclpm}} function. 
#'   \itemize{
#'     \item For **CLPM**, ensure the object retains the metadata attributes (`var_x`, `var_y`) attached by the fitting function.
#'   }
#' @param digits Integer. Number of decimal places for rounding results. Default is \code{3}.
#'
#' @return A \code{data.frame} with the following columns:
#' \itemize{
#'   \item \strong{Type}: The category of the path (e.g., "Cross-Lagged (X->Y)", "Autoregressive").
#'   \item \strong{Relation}: Visual representation of the path (e.g., \code{"X1 -> Y2"}). Internal prefixes like "wx" are removed.
#'   \item \strong{Est}: Unstandardized parameter estimate.
#'   \item \strong{SE}: Standard error of the estimate.
#'   \item \strong{Std}: Standardized estimate (`std.all` from lavaan).
#'   \item \strong{p}: P-value associated with the estimate.
#'   \item \strong{Sig}: Significance stars (\code{*} p<.05, \code{**} p<.01, \code{***} p<.001).
#' }
#'
#' @author 
#' Xiagang Song \cr
#' Shihezi University; East China University of Science and Technology, Department of Sociology \cr
#' Email: 18859197076@@163.com
#'
#' @importFrom lavaan parameterEstimates lavNames
#' @export
#' 
#' @examples
#' # 加载包
#' library(riclpm);library(lavaan)
#' # Assuming a dataset 'riclpm_data' with 5 time points
#' data(riclpm_data)
#' var_x_names <- paste0("X", 1:5)
#' var_y_names <- paste0("Y", 1:5)
#' 
#' # 1. Fit a model
#' result_default <- fit_riclpm(riclpm_data, var_x_names, var_y_names)
#' fitMeasures(result_default, c("chisq", "df", "pvalue", "cfi", "tli", "rmsea", "srmr"))
#' 
#' # 2. Extract coefficients table
#' results <- riclpm_coefs(result_default)
#' 
#' print(results)
#' # 3. 查看完整系数
#' summary(result_default, 
#'            fit.measures = TRUE,   # 显示拟合指标 (CFI, TLI, RMSEA, SRMR 等)
#'            standardized = TRUE,   # 显示标准化系数 (用于比较路径强度)
#'            rsquare = TRUE)        # 显示 R方 (解释率)
riclpm_coefs <- function(object, digits = 3) {
  
  fit <- object
  
  # 1. 识别模型类型
  meta_type  <- attr(fit, "model_type")
  # [修复] 必须在这里定义 meta_covs，否则后面会报错 "object not found"
  meta_covs  <- attr(fit, "covariates")
  
  if (is.null(meta_type)) {
    # 备用判断
    has_ri <- any(grepl("RI_", lavaan::lavNames(fit, "lv")))
    is_riclpm <- has_ri
  } else {
    is_riclpm <- identical(meta_type, "RI-CLPM")
  }
  
  # 2. 提取参数
  ests <- lavaan::parameterEstimates(fit, standardized = TRUE)
  
  # 3. 清洗变量名
  # 如果是 RI-CLPM, 变量是 lx1 -> 去除 l 变 x1
  # 如果是 CLPM, 变量是 x1 -> 不变
  clean_vars <- function(x) {
    x <- gsub("^l", "", x) 
    return(x)
  }
  
  # 4. 提取逻辑
  get_paths <- function(type_name, filter_expr) {
    sub_data <- subset(ests, eval(filter_expr))
    if (nrow(sub_data) == 0) return(NULL)
    
    lhs_clean <- clean_vars(sub_data$lhs)
    rhs_clean <- clean_vars(sub_data$rhs)
    
    relation_str <- ifelse(sub_data$op == "~",
                           paste0(rhs_clean, " -> ", lhs_clean),
                           paste0(lhs_clean, " <-> ", rhs_clean))
    
    out <- data.frame(
      Type    = type_name,
      Relation = relation_str,
      Est     = round(sub_data$est, digits),
      SE      = round(sub_data$se, digits),
      Std     = round(sub_data$std.all, digits),
      p       = round(sub_data$pvalue, digits),
      Sig     = ifelse(sub_data$pvalue < 0.001, "***",
                       ifelse(sub_data$pvalue < 0.01, "**",
                              ifelse(sub_data$pvalue < 0.05, "*", "")))
    )
    return(out)
  }
  
  # 5. 定义匹配前缀 (因为已经标准化，所以可以硬编码)
  if (is_riclpm) {
    p_x <- "^lx" # 潜变量 x
    p_y <- "^ly" # 潜变量 y
  } else {
    p_x <- "^x"  # 观测变量 x
    p_y <- "^y"  # 观测变量 y
  }
  
  # 6. 提取常规指标
  res_list <- list()
  
  if (is_riclpm) {
    res_list[[1]] <- get_paths("RI Covariance", quote(
      op == "~~" & ((lhs == "RI_x" & rhs == "RI_y") | (lhs == "RI_y" & rhs == "RI_x"))
    ))
    res_list[[2]] <- get_paths("RI Variance", quote(
      op == "~~" & grepl("RI_", lhs) & lhs == rhs
    ))
  }
  
  res_list[[3]] <- get_paths("Cross-Lagged (X->Y)", quote(
    op == "~" & grepl(p_y, lhs) & grepl(p_x, rhs)
  ))
  res_list[[4]] <- get_paths("Cross-Lagged (Y->X)", quote(
    op == "~" & grepl(p_x, lhs) & grepl(p_y, rhs)
  ))
  res_list[[5]] <- get_paths("Autoregressive (X)", quote(
    op == "~" & grepl(p_x, lhs) & grepl(p_x, rhs)
  ))
  res_list[[6]] <- get_paths("Autoregressive (Y)", quote(
    op == "~" & grepl(p_y, lhs) & grepl(p_y, rhs)
  ))
  res_list[[7]] <- get_paths("Concurrent Covariance", quote(
    op == "~~" & grepl(p_x, lhs) & grepl(p_y, rhs) & lhs != rhs
  ))
  
  # --- [新增] 7. 提取协变量路径 ---
  if (!is.null(meta_covs)) {
    # 构造正则匹配: 只要路径右边是协变量名之一
    # 例如: ^(gender|age)$
    p_covs <- paste0("^(", paste(meta_covs, collapse="|"), ")$")
    
    res_list[[8]] <- get_paths("Covariates Effects", quote(
      op == "~" & grepl(p_covs, rhs)
    ))
  }
  
  final_df <- do.call(rbind, res_list)
  if (is.null(final_df)) warning("No coefficients found.")
  rownames(final_df) <- NULL
  
  return(final_df)
}




























