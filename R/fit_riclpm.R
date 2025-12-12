#' Fit Random Intercept Cross-Lagged Panel Model (RI-CLPM) and Traditional CLPM
#'
#' @description
#' A flexible wrapper for the `lavaan` package to fit RI-CLPM and CLPM models.
#' 
#' This function simplifies the process by automatically handling data reshaping, 
#' variable standardization, and syntax generation. It supports both automatic model specification 
#' and manual extensions via custom syntax.
#'
#' @details
#' **1. Standardization Logic:**
#' Internally, this function renames user-supplied variables to a generic format:
#' \itemize{
#'   \item Observed X: \code{x1, x2, ..., xT}
#'   \item Observed Y: \code{y1, y2, ..., yT}
#'   \item Latent Within X (RI-CLPM): \code{lx1, lx2, ..., lxT}
#'   \item Latent Within Y (RI-CLPM): \code{ly1, ly2, ..., lyT}
#'   \item Random Intercepts: \code{RI_x}, \code{RI_y}
#' }
#' 
#' **2. Handling Covariates (Important):**
#' \itemize{
#'   \item Use the \code{covariates} argument to **preserve** columns in the dataset (prevent them from being dropped during cleaning).
#'   \item Use the \code{add} argument to **specify** the regression paths (e.g., \code{"RI_x ~ gender"}).
#'   \item You must refer to the **original names** for covariates, but **internal standardized names** (e.g., \code{RI_x}) for model variables.
#' }
#'
#' @param data A data frame in **wide format** (one row per participant).
#' @param var_x A character vector of column names for variable X (ordered by time).
#' @param var_y A character vector of column names for variable Y (ordered by time).
#' @param random_intercept Logical. 
#'   \itemize{
#'     \item \code{TRUE} (Default): Fits a **RI-CLPM** (separates stable between-person variance).
#'     \item \code{FALSE}: Fits a traditional **CLPM**.
#'   }
#' @param constrain_ar_x Logical. If \code{TRUE}, constrains autoregressive paths for X to be equal across time.
#' @param constrain_ar_y Logical. If \code{TRUE}, constrains autoregressive paths for Y to be equal across time.
#' @param constrain_cl_xy Logical. If \code{TRUE}, constrains cross-lagged paths (X -> Y) to be equal across time.
#' @param constrain_cl_yx Logical. If \code{TRUE}, constrains cross-lagged paths (Y -> X) to be equal across time.
#' @param constrain_cov Logical. If \code{TRUE}, constrains residual covariances to be equal across time.
#' @param covariates Character vector. Names of control variables (e.g., \code{c("gender", "age")}).
#'   **Note:** This only preserves the data. Use \code{add} to specify paths.
#' @param add Character string. Additional `lavaan` syntax to be appended to the model.
#'   Use internal names (e.g., \code{RI_x}) for model variables and original names for covariates.
#' @param missing Character. Missing data handling (e.g., \code{"listwise"}, \code{"fiml"}). Default is \code{"listwise"}.
#' @param estimator Character. Estimator to use (e.g., \code{"ML"}, \code{"MLR"}). Default is \code{"ML"}.
#' @param return_lavaan_syntax Logical. If \code{TRUE}, returns the generated syntax string instead of running the model.
#' @param ... Additional arguments passed to \code{\link[lavaan]{lavaan}}.
#'
#' @return A \code{lavaan} object with additional attributes:
#' \itemize{
#'   \item \code{var_x}, \code{var_y}: Standardized variable names used internally.
#'   \item \code{covariates}: Names of covariates preserved in the data.
#'   \item \code{model_type}: "RI-CLPM" or "CLPM".
#' }
#'
#' @author 
#' Xiagang Song \cr
#' Shihezi University; East China University of Science and Technology, Department of Sociology \cr
#' Email: 18859197076@@163.com
#'
#' @importFrom lavaan lavaan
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
#' # 1. Fit a basic RI-CLPM
#' result_default <- fit_riclpm(riclpm_data, var_x_names, var_y_names)
#' 
#' # 查看所有拟合指标
#' fitMeasures(result_default, c("chisq", "df", "pvalue", "cfi", "tli", "rmsea", "srmr"))
#' 
#' # 提取特定系数
#' print(riclpm_coefs(result_default))
#' 
#' # 查看完整结果
#' summary(result_default, 
#'            fit.measures = TRUE,   # 显示拟合指标 (CFI, TLI, RMSEA, SRMR 等)
#'            standardized = TRUE,   # 显示标准化系数 (用于比较路径强度)
#'            rsquare = TRUE)        # 显示 R方 (解释率)
#'            
#' # 2. Fit a constrained RI-CLPM with FIML
#' result_constrained <- fit_riclpm(
#'              data = riclpm_data, 
#'              var_x = var_x_names, 
#'              var_y = var_y_names,
#'              constrain_ar_x = TRUE,
#'              constrain_ar_y = TRUE,
#'              constrain_cl_xy = TRUE,
#'              constrain_cl_yx = TRUE
#'              )
#' # 3. compare model
#' anova(result_default, result_constrained)
#' 
#' # 4. 查看黑箱中的运行代码
#' syntax_check <- fit_riclpm(
#'              data = riclpm_data, 
#'              var_x = var_x_names, 
#'              var_y = var_y_names,
#'              return_lavaan_syntax = TRUE  # <--- 关键！不要运行，只看语法
#'              )
#'    print(syntax_check) 
#' 
#' # 5. (New) Fit with Covariates and Custom Syntax
#' data(riclpm_z_data) # Load data with covariates
#' var_x_z <- paste0("x", 1:5)
#' var_y_z <- paste0("y", 1:5)
#' 
#' # Define custom syntax to regress Random Intercepts on gender
#' # Note: Internal names RI_x/RI_y are used; 'gender' is the original column name
#' my_add <- "
#'    RI_x ~ z1
#'    RI_y ~ z1
#' "
#' 
#' fit_cov <- fit_riclpm(
#'    data = riclpm_z_data,
#'    var_x = var_x_z,
#'    var_y = var_y_z,
#'    covariates = "z1",     # Preserve 'z1' column
#'    add = my_add           # Inject custom regression
#' )
#' summary(fit_cov, standardized = TRUE)
#' print(riclpm_coefs(fit_cov))
fit_riclpm <- function(data, var_x, var_y, 
                       random_intercept = TRUE,
                       constrain_ar_x = FALSE, 
                       constrain_ar_y = FALSE,
                       constrain_cl_xy = FALSE, 
                       constrain_cl_yx = FALSE,
                       constrain_cov = FALSE,
                       covariates = NULL, # 用于保留控制变量数据
                       add = NULL,        # 用于添加自定义语法
                       missing = "listwise",
                       estimator = "ML",
                       return_lavaan_syntax = FALSE,
                       ...) {
  
  # =======================================================
  # 1. 数据准备与标准化 (调用辅助函数)
  # =======================================================
  # 这一步返回一个列表，包含处理好的数据和所有名称信息
  # 请确保您的包中已经有了 prepare_riclpm_data 这个辅助函数
  prep <- prepare_riclpm_data(data, var_x, var_y, covariates)
  
  # 解包 (Unpack) 变量供后续使用
  clean_data  <- prep$data
  x_std_names <- prep$x_names
  y_std_names <- prep$y_names
  cov_raw     <- prep$cov_names
  
  # =======================================================
  # 2. 生成基础语法
  # =======================================================
  syntax <- specify_riclpm_model(
    var_x = x_std_names,
    var_y = y_std_names,
    random_intercept = random_intercept,
    constrain_ar_x = constrain_ar_x,
    constrain_ar_y = constrain_ar_y,
    constrain_cl_xy = constrain_cl_xy,
    constrain_cl_yx = constrain_cl_yx,
    constrain_cov = constrain_cov,
    add = add  # 传入用户的自定义语法
  )
  
  # 3. 调试模式
  if (return_lavaan_syntax) {
    message("--- RICLPM Generated Syntax ---")
    cat(syntax)
    message("\n--- End of Syntax ---")
    return(invisible(syntax))
  }
  
  # 4. 运行模型
  fit <- tryCatch({
    lavaan::lavaan(
      model = syntax,
      data = clean_data,
      meanstructure = TRUE,
      int.ov.free = TRUE,
      missing = missing,     
      estimator = estimator, 
      warn = FALSE,
      ... 
    )
  }, error = function(e) {
    message("Error in lavaan execution:")
    message(e$message)
    return(NULL)
  })
  
  # 5. 附加元数据
  if (!is.null(fit)) {
    attr(fit, "var_x") <- x_std_names
    attr(fit, "var_y") <- y_std_names
    attr(fit, "covariates") <- cov_raw # 记录协变量名，riclpm_coefs 需要它
    attr(fit, "model_type") <- if(random_intercept) "RI-CLPM" else "CLPM"
  }
  
  return(fit)
}