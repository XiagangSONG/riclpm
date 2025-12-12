#' 辅助函数
bt <- function(x) { return(x) }

#' 生成随机截距 (RI) 的语法
specify_ri_part <- function(var_list, ri_name) {
  # RI =~ 1*x1 + 1*x2 ...
  loadings <- paste0("1*", var_list, collapse = " + ")
  syntax <- paste0(ri_name, " =~ ", loadings, "\n")
  return(syntax)
}

#' 生成组内潜变量 (Within-Person) 定义
#' @param var_list 观测变量名 (x1, x2...)
#' @param w_prefix 前缀 (l)
specify_within_part <- function(var_list, w_prefix) {
  syntax <- ""
  # 生成 lx1, lx2...
  w_names <- paste0(w_prefix, var_list)
  
  for (i in seq_along(var_list)) {
    # 1. 定义: lx1 =~ 1*x1
    syntax <- paste0(syntax, w_names[i], " =~ 1*", var_list[i], "\n")
    # 2. 方差: lx1 ~~ lx1
    syntax <- paste0(syntax, w_names[i], " ~~ ", w_names[i], "\n")
  }
  
  # 3. 观测变量残差固定为 0: x1 ~~ 0*x1
  obs_resid <- paste0(var_list, " ~~ 0*", var_list, collapse = "\n")
  syntax <- paste0(syntax, obs_resid, "\n\n")
  
  return(syntax)
}

#' 生成 CLPM 的观测变量部分
specify_clpm_part <- function(var_list) {
  syntax <- ""
  # 方差: x1 ~~ x1
  vars <- paste0(var_list, " ~~ ", var_list, collapse = "\n")
  # 截距: x1 ~ 1
  ints <- paste0(var_list, " ~ 1", collapse = "\n")
  
  syntax <- paste0(syntax, vars, "\n", ints, "\n\n")
  return(syntax)
}

#' 生成滞后路径
specify_lagged_paths <- function(waves, x_names, y_names, 
                                 constrain_ar_x = FALSE, 
                                 constrain_ar_y = FALSE,
                                 constrain_cl_xy = FALSE, 
                                 constrain_cl_yx = FALSE) {
  syntax <- ""
  if (waves < 2) return("")
  
  for (t in 2:waves) {
    curr_x <- x_names[t]; prev_x <- x_names[t-1]
    curr_y <- y_names[t]; prev_y <- y_names[t-1]
    
    lbl_ar_x  <- if(constrain_ar_x)  "ar_x"  else paste0("ar_x_", t)
    lbl_ar_y  <- if(constrain_ar_y)  "ar_y"  else paste0("ar_y_", t)
    lbl_cl_xy <- if(constrain_cl_xy) "cl_xy" else paste0("cl_xy_", t) 
    lbl_cl_yx <- if(constrain_cl_yx) "cl_yx" else paste0("cl_yx_", t) 
    
    syntax <- paste0(syntax, 
                     curr_x, " ~ label('", lbl_ar_x, "')*", prev_x, " + label('", lbl_cl_yx, "')*", prev_y, "\n")
    
    syntax <- paste0(syntax, 
                     curr_y, " ~ label('", lbl_ar_y, "')*", prev_y, " + label('", lbl_cl_xy, "')*", prev_x, "\n")
  }
  return(syntax)
}
#' 生成同期协方差
specify_cov_paths <- function(waves, x_names, y_names, constrain_cov = FALSE) {
  syntax <- ""
  for (t in 1:waves) {
    curr_x <- x_names[t]
    curr_y <- y_names[t]
    lbl_cov <- if(constrain_cov) "cov_xy" else paste0("cov_xy_", t)
    
    syntax <- paste0(syntax, curr_x, " ~~ label('", lbl_cov, "')*", curr_y, "\n")
  }
  return(syntax)
}









