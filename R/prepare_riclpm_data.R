#' Prepare Data and Arguments for RI-CLPM
#'
#' @description
#' Internal helper function to validate arguments, rename variables to standardized format
#' (x1...xn, y1...yn), and ensure numeric types.
#'
#' @author 
#' Xiagang Song \cr
#' Shihezi University; East China University of Science and Technology, Department of Sociology \cr
#' Email: 18859197076@@163.com
#' 
#' @param data Raw data frame.
#' @param var_x User specified X variable names.
#' @param var_y User specified Y variable names.
#' @param covariates User specified covariate names.
#'
#' @return A list containing:
#' \item{data}{The cleaned and renamed data frame.}
#' \item{x_names}{Standardized X names (x1...xn).}
#' \item{y_names}{Standardized Y names (y1...yn).}
#' \item{cov_names}{Processed covariate names (or NULL).}
#' @noRd
prepare_riclpm_data <- function(data, var_x, var_y, covariates = NULL) {
  # =======================================================
  # 1. 基础参数检查与清洗
  # =======================================================
  
  # --- 1.1 检查数据是否存在 ---
  # 如果用户没有提供 data 参数，停止运行并报错
  # call. = FALSE 用于隐藏不必要的错误堆栈信息，让提示更干净
  if (missing(data)) stop("Argument 'data' is missing.", call. = FALSE)
  
  # --- 1.2 规范化输入变量名 ---
  # 将用户输入的变量列表（可能是 list 或向量）统一转换为字符向量
  # unlist: 拍平结构；as.character: 确保是字符串格式
  var_x_raw <- as.character(unlist(var_x))
  var_y_raw <- as.character(unlist(var_y))
  
  # 处理协变量：如果用户没传 (NULL)，则保持 NULL；如果传了，转为字符向量
  cov_raw   <- if(!is.null(covariates)) as.character(unlist(covariates)) else NULL
  
  # --- 1.3 检查时间点一致性 ---
  # 交叉滞后模型要求 X 和 Y 的波次（时间点）数量必须相等
  # 例如：如果有 5 个 X 变量，也必须有 5 个 Y 变量
  if (length(var_x_raw) != length(var_y_raw)) {
    stop(paste0("Error: Length of var_x (", length(var_x_raw), ") must match var_y (", length(var_y_raw), ")."), call. = FALSE)
  }
  
  # =======================================================
  # 2. 数据标准化与重命名 (保留全量数据)
  # =======================================================
  
  # --- A. 复制数据 ---
  # 将原始数据赋值给新变量，遵循 R 的“写时复制”原则。
  # 这样做的目的是基于全量数据进行操作，防止后续修改影响原始对象，
  # 同时确保协变量、ID 等非模型变量不会丢失。
  data_clean <- data
  
  # --- B. 检查核心变量是否存在 ---
  # 只检查 var_x 和 var_y 是否在数据中。
  # 注：协变量不在这里强制检查，因为它们可能只在 add 参数的自定义语法中被引用。
  required_vars <- c(var_x_raw, var_y_raw)
  missing_vars <- setdiff(required_vars, names(data_clean))
  
  # 如果有缺失的变量，报错并列出具体缺失了哪些
  if (length(missing_vars) > 0) {
    stop("Variables not found in data: ", paste(missing_vars, collapse = ", "), call. = FALSE)
  }
  
  # --- C. 原地重命名 X 变量 ---
  # 遍历每一个 X 变量（例如 "Dep_T1", "Dep_T2"...）
  for (i in seq_along(var_x_raw)) {
    # match(): 在数据框的所有列名中，找到当前 X 变量所在的列索引位置
    idx <- match(var_x_raw[i], names(data_clean))
    
    # 将该列的名字修改为标准格式 "x1", "x2"...
    # 这种修改方式只会改变特定的列名，其他列（如协变量）保持原名不变
    names(data_clean)[idx] <- paste0("x", i)
  }
  
  # --- D. 原地重命名 Y 变量 ---
  # 逻辑同上，将 Y 变量（例如 "Anx_T1"...）修改为 "y1", "y2"...
  for (i in seq_along(var_y_raw)) {
    idx <- match(var_y_raw[i], names(data_clean))
    names(data_clean)[idx] <- paste0("y", i)
  }
  
  # --- E. 数据类型转换 (修复后的正确逻辑) ---
  
  # 1. 初始化和变量锁定
  n_waves     <- length(var_x_raw)
  x_std_names <- paste0("x", 1:n_waves)
  y_std_names <- paste0("y", 1:n_waves)
  
  # 锁定所有需要参与核心模型的列 (x1...xn, y1...yn)
  target_cols <- c(x_std_names, y_std_names)
  
  # ⚠️ 关键修复：创建包含所有需要处理的变量列表 (核心变量 + 协变量)
  all_model_cols <- c(target_cols, cov_raw) 
  
  # 遍历所有模型相关的列
  for (col in all_model_cols) {
    current_col <- data_clean[[col]]
    
    # --- 1. 处理核心变量 (x/y): 强制转数值 ---
    if (col %in% target_cols) {
      
      # 处理 haven_labelled 类型，并确保转换为数值型
      if (inherits(current_col, "haven_labelled")) {
        data_clean[[col]] <- as.numeric(haven::zap_labels(current_col))
      } else {
        data_clean[[col]] <- as.numeric(current_col)
      }
    }
    
    # --- 2. 强制处理协变量 (covariates): 因子清理和设置对比 ---
    else if (col %in% cov_raw) {
      
      # 检查是否为分类变量（已是 factor 或需转换的 haven_labelled）
      if (is.factor(current_col) || inherits(current_col, "haven_labelled")) {
        
        # A. 如果是 haven_labelled，先安全转换为 factor (保留标签)
        if (inherits(current_col, "haven_labelled")) {
          # ⚠️ 确保 haven::as_factor 已被正确调用
          current_col <- haven::as_factor(current_col)
        }
        
        # B. 核心逻辑：根据因子级别数量进行处理
        if (is.factor(current_col)) {
          
          # 第一步: 移除频数为0的标签 (清理数据)
          current_col      <- droplevels(current_col)
          n_levels_cleaned <- nlevels(current_col)
          
          if (n_levels_cleaned > 2) {
            
            # ----------------------------------------------------
            # 逻辑 1：因子级别大于 2 (N > 2)
            # ----------------------------------------------------
            
            # 打印通知
            warning(
              "Covariate '", col, "' has ", n_levels_cleaned, 
              " levels (", paste(levels(current_col), collapse = ", "),
              "). It is being converted to numeric (ordinal scores) as requested."
            )
            
            # 强制转换为数值型（底层整数 1, 2, 3...）
            current_col <- as.numeric(current_col)
            
          } 
        }
        
        # C. 赋值回数据框
        data_clean[[col]] <- current_col
      } 
    }
    # 如果变量是纯数值型（例如年龄），则保持不变
  }  
  
  # =======================================================
  # 3. 返回结果封装
  # =======================================================
  # 返回一个列表，包含处理后的数据框和相关的元数据
  return(list(
    data = data_clean,       # 已重命名且保留了协变量的完整数据
    x_names = x_std_names,   # 标准化的 X 变量名 (x1, x2...)
    y_names = y_std_names,   # 标准化的 Y 变量名 (y1, y2...)
    cov_names = cov_raw      # 原始协变量名 (用于后续提取系数时的匹配)
  ))

}