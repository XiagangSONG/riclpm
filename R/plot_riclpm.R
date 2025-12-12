#' Plot Path Diagrams for RI-CLPM and CLPM
#'
#' @description
#' Generates standardized, publication-ready path diagrams for models fitted with \code{\link{fit_riclpm}}.
#' 
#' This function simplifies the visualization of complex longitudinal models by automatically arranging nodes 
#' in a logical grid and applying consistent styling.
#'
#' @details
#' **1. Layout Logic (Smart Spacing):**
#' \itemize{
#'   \item **CLPM**: Standard two-row layout (X top, Y bottom).
#'   \item **RI-CLPM (Compact Mode)**: Automatically used when \code{show_covariates = FALSE} or no covariates exist.
#'     \itemize{
#'       \item **Left Column**: Random Intercepts (\code{RI_x}, \code{RI_y}).
#'       \item **Right Block**: Time-ordered variables (Observed -> Within -> Observed).
#'       \item *Spacing*: Optimized for compactness (1-2x spacer columns).
#'     }
#'   \item **RI-CLPM (Wide Mode)**: Automatically triggered when \code{show_covariates = TRUE}.
#'     \itemize{
#'       \item **Far Left**: Covariates (Control Variables).
#'       \item **Middle**: Random Intercepts.
#'       \item **Right**: Time-ordered variables.
#'       \item *Spacing*: Wide spacing (4x spacer columns) to prevent visual clutter.
#'       \item *Dynamic Height*: The layout automatically adjusts its height if there are more than 5 covariates.
#'     }
#' }
#' 
#' **2. Visual Logic (Scenario-Based):**
#' \itemize{
#'   \item **Measurement Model**: Hidden in \code{"simplified"} mode to focus on latent relations.
#'   \item **Covariate Paths**: Only regression paths (Cov -> Model) are shown. Internal correlations between covariates are hidden.
#'   \item **Core Dynamics**: AR paths are straight (blue), CL paths are crossed (red/green).
#' }
#'
#' @param object A `lavaan` object returned by \code{\link{fit_riclpm}}.
#' @param plot_type Character. 
#'   \itemize{
#'     \item \code{"basic"} (Default): Shows all variables (Observed + Latent).
#'     \item \code{"simplified"}: Hides observed variables to focus on between/within latent dynamics.
#'   }
#' @param standardized Logical. If \code{TRUE}, plots standardized coefficients.
#' @param edge_black Logical. If \code{TRUE}, converts all edges to black.
#' @param show_covariates Logical. If \code{TRUE}, draws the covariates and their paths. 
#'   \itemize{
#'     \item **Note**: Setting this to \code{TRUE} switches the layout to "Wide Mode".
#'     \item Default is \code{FALSE} (covariates are hidden to keep the plot clean).
#'   }
#' @param digits Integer. Number of decimal places.
#' @param label_cex Numeric. Font size for edge labels.
#' @param lab_x Character. Custom label for X.
#' @param lab_y Character. Custom label for Y.
#' @param ... Additional arguments passed to \code{\link[semPlot]{semPaths}}.
#'
#' @importFrom semPlot semPaths
#' @importFrom lavaan parameterEstimates standardizedSolution lavNames
#' @importFrom graphics plot
#' @author 
#' Xiagang Song \cr
#' Shihezi University; East China University of Science and Technology, Department of Sociology \cr
#' Email: 18859197076@@163.com
#' 
#' @export
#' 
#' @examples
#' # 1. Load package and prepare data
#' library(riclpm); library(lavaan)
#' data(riclpm_data)
#' var_x <- paste0("X", 1:5)
#' var_y <- paste0("Y", 1:5)
#' 
#' # =======================================================
#' # Scenario A: Random Intercept CLPM (RI-CLPM)
#' # =======================================================
#' # Fit the model
#' fit_ri <- fit_riclpm(riclpm_data, var_x, var_y, random_intercept = TRUE)
#' 
#' # Example A1: Default Plot
#' # - Shows full model (Basic view)
#' # - Default names: lx1/ly1 (Latent), x1/y1 (Observed)
#' # - Colored lines (Blue=AR, Red/Green=CL)
#' plot_riclpm(fit_ri)
#' 
#' # Example A2: Custom Labels (Renaming Constructs)
#' # - Replaces 'x' and 'lx' with "Dep" (e.g., lx1 -> Dep1)
#' # - Replaces 'y' and 'ly' with "Sleep" (e.g., ly1 -> Sleep1)
#' # - Shows standardized coefficients
#' plot_riclpm(fit_ri, lab_x = "Dep", lab_y = "Sleep", standardized = TRUE)
#' 
#' # Example A3: Publication Style (simple & B/W)
#' # - plot_type = "simple": Hides observed variables, focuses on Latent dynamics
#' # - edge_black = TRUE: Converts all lines to black
#' plot_riclpm(fit_ri, plot_type = "simplifed", edge_black = TRUE)
#' 
#' # =======================================================
#' # Scenario B: Traditional CLPM
#' # =======================================================
#' # Fit the model
#' fit_clpm <- fit_riclpm(riclpm_data, var_x, var_y, random_intercept = FALSE)
#' 
#' # Example B1: Standardized Full Plot
#' # - Note: Solid lines for concurrent correlations in CLPM
#' plot_riclpm(fit_clpm, standardized = TRUE)
#' 
#' # Example B2: Custom Labels for CLPM
#' # - Replaces generic 'x'/'y' with specific names (e.g., x1 -> Dep1)
#' plot_riclpm(fit_clpm, lab_x = "Dep", lab_y = "Sleep", standardized = TRUE)
plot_riclpm <- function(object, 
                        plot_type = c("basic", "simplified"), 
                        standardized = FALSE, 
                        edge_black = FALSE, 
                        show_covariates = FALSE, 
                        digits = 2, 
                        label_cex = 1, 
                        lab_x = NULL, 
                        lab_y = NULL, 
                        ...) {
  
  plot_type <- match.arg(plot_type)
  is_measurement_simplified <- (plot_type == "simplified")
  
  # ============================================================================
  # 1. 提取元数据 (Extract Metadata)
  # ============================================================================
  # 这一步负责从 lavaan 对象中提取模型结构信息，包括变量名、模型类型等。
  if (inherits(object, "lavaan")) {
    fit <- object
    m_type <- attr(fit, "model_type")
    var_x  <- attr(fit, "var_x")
    var_y  <- attr(fit, "var_y")
    
    covariates <- attr(fit, "covariates")
    if (is.null(covariates)) covariates <- character(0)
    
    # 容错：如果属性丢失，尝试自动推断
    if (is.null(m_type)) {
      has_ri <- any(grepl("RI_", lavaan::lavNames(fit, "lv")))
      m_type <- if (has_ri) "RI-CLPM" else "CLPM"
    }
  } else {
    stop("Input must be a lavaan object fitted by fit_riclpm().")
  }
  
  if (is.null(var_x) || is.null(var_y)) stop("Variables missing. Re-run fit_riclpm.")
  
  # ============================================================================
  # 2. 构建布局矩阵 (Build Layout Matrix) - 核心逻辑重构
  # ============================================================================
  layout_mat <- NULL
  n_cov <- length(covariates)
  
  # --- 策略：是否开启宽模式 ---
  use_wide_mode <- (n_cov > 0 && show_covariates)
  
  # 设置动态间距
  if (use_wide_mode) {
    gap_time  <- 4  # 宽模式：时间点间距大
    gap_block <- 4  # 宽模式：板块间距大
  } else {
    gap_time  <- 1  # 紧凑模式：时间点间距小
    gap_block <- 2  # 紧凑模式：板块间距适中
  }
  
  # 辅助函数：插入空白列
  interleave_spacers <- function(vec, n_spacers) {
    n <- length(vec)
    if (n < 2) return(vec)
    total_len <- n + (n - 1) * n_spacers
    res <- rep("", total_len)
    indices <- seq(1, total_len, by = n_spacers + 1)
    res[indices] <- vec
    return(res)
  }
  
  # 辅助函数：生成空白块
  make_spacer_block <- function(rows, cols) {
    if (cols < 1) return(NULL)
    matrix("", nrow = rows, ncol = cols)
  }
  
  # 构建基础行组件
  row_x_obs <- interleave_spacers(var_x, gap_time)
  row_y_obs <- interleave_spacers(var_y, gap_time)
  
  if (m_type == "CLPM") {
    # CLPM 简单布局 (上下结构)
    layout_mat <- rbind(row_x_obs, row_y_obs)
    if (use_wide_mode) {
      target_cols <- ncol(layout_mat)
      n_rows_cov <- ceiling(n_cov / target_cols)
      cov_mat <- matrix("", nrow=n_rows_cov, ncol=target_cols)
      for(i in 1:n_cov) {
        r <- ceiling(i/target_cols); c <- (i-1)%%target_cols + 1
        cov_mat[r,c] <- covariates[i]
      }
      layout_mat <- rbind(cov_mat, layout_mat)
    }
    
  } else {
    # --- RI-CLPM 布局 (左右结构) ---
    
    # 1. 准备变量名序列
    wx_names <- interleave_spacers(paste0("l", var_x), gap_time)
    wy_names <- interleave_spacers(paste0("l", var_y), gap_time)
    
    # 2. [核心升级] 动态计算总行数
    # RI-CLPM 主体部分固定占用 5 行
    n_rows_base <- 5
    # 如果开启宽模式，需要的总行数取 主体(5) 和 控制变量数量 的最大值
    n_rows_total <- if (use_wide_mode) max(n_rows_base, n_cov) else n_rows_base
    
    # 计算主体模型需要的垂直填充 (Padding)，使其垂直居中
    pad_top <- floor((n_rows_total - n_rows_base) / 2)
    pad_bot <- n_rows_total - n_rows_base - pad_top
    
    # 3. 构建右侧板块 (Time Series Block)
    n_cols_main <- length(row_x_obs)
    spacer_row  <- rep("", n_cols_main)
    
    # 核心 5 行结构
    core_right_block <- rbind(
      row_x_obs,   # Row 1
      wx_names,    # Row 2
      spacer_row,  # Row 3
      wy_names,    # Row 4
      row_y_obs    # Row 5
    )
    
    # 应用垂直填充
    right_block <- core_right_block
    if (n_rows_total > 5) {
      pad_mat_top <- matrix("", nrow = pad_top, ncol = n_cols_main)
      pad_mat_bot <- matrix("", nrow = pad_bot, ncol = n_cols_main)
      right_block <- rbind(pad_mat_top, core_right_block, pad_mat_bot)
    }
    
    # 4. 构建中间板块 (RI Column)
    col_ri <- rep("", n_rows_total)
    # RI 的位置相对于 5 行核心结构分别是第 2 行和第 4 行
    # 加上顶部填充量 pad_top 即可
    col_ri[2 + pad_top] <- "RI_x"
    col_ri[4 + pad_top] <- "RI_y"
    
    # 5. 构建间隔块
    spacer_mat <- make_spacer_block(n_rows_total, gap_block)
    
    # 6. 组合布局
    if (use_wide_mode) {
      # 构建左侧控制变量列
      col_cov <- rep("", n_rows_total)
      
      # 填充逻辑：
      if (n_cov <= n_rows_base) {
        # 情况 A: 变量少，优先为了美观填充在中间位置
        offset <- pad_top # 如果此时 pad_top > 0 (说明 n_cov < n_rows_base 应该不可能，除非逻辑有误，不过这里 pad_top 通常为0)
        # 修正：当 n_cov <= 5 时，n_rows_total = 5，pad_top = 0
        
        if (n_cov == 1) { col_cov[3] <- covariates[1] } 
        else if (n_cov == 2) { col_cov[2] <- covariates[1]; col_cov[4] <- covariates[2] } 
        else {
          # 3-5个：优先填 2, 4, 3, 1, 5
          fill_order <- c(2, 4, 3, 1, 5) 
          for(k in 1:n_cov) col_cov[fill_order[k]] <- covariates[k]
        }
      } else {
        # 情况 B: 变量多 (>5)，解除限制，从上到下或者居中填充
        # 由于我们已经让 n_rows_total = n_cov，这里直接填满即可
        # 为了美观，我们计算起始行，使其居中（虽然 n_rows_total == n_cov 时 start_row=1）
        start_row <- floor((n_rows_total - n_cov) / 2) + 1
        col_cov[start_row:(start_row + n_cov - 1)] <- covariates
      }
      
      layout_mat <- cbind(as.matrix(col_cov), spacer_mat, 
                          as.matrix(col_ri),  spacer_mat, 
                          right_block)
    } else {
      layout_mat <- cbind(as.matrix(col_ri), spacer_mat, 
                          right_block)
    }
  }
  
  # ============================================================================
  # 3. 计算并处理排除节点 (Calculate Exclusions)
  # ============================================================================
  # 这一步是防崩关键：找出模型里有、但布局里没位置的节点，放到“垃圾桶”里。
  
  vars_in_layout <- unique(as.vector(layout_mat))
  vars_in_layout <- vars_in_layout[vars_in_layout != ""]
  all_model_nodes <- c(lavaan::lavNames(fit, "ov"), lavaan::lavNames(fit, "lv"), "1")
  leftover_nodes <- setdiff(all_model_nodes, vars_in_layout)
  
  if (length(leftover_nodes) > 0) {
    n_cols_final <- ncol(layout_mat)
    n_trash_rows <- ceiling(length(leftover_nodes) / n_cols_final)
    trash_grid <- matrix("", nrow = n_trash_rows, ncol = n_cols_final)
    for (i in seq_along(leftover_nodes)) {
      r <- ceiling(i / n_cols_final)
      c <- (i - 1) %% n_cols_final + 1
      trash_grid[r, c] <- leftover_nodes[i]
    }
    layout_mat <- rbind(layout_mat, trash_grid)
  }
  
  # ============================================================================
  # 4. 准备绘图参数 (Prepare Parameters)
  # ============================================================================
  ptable <- lavaan::parameterEstimates(fit) 
  ptable$id <- paste0(ptable$lhs, ptable$op, ptable$rhs)
  
  if (standardized) {
    ptable_std <- lavaan::standardizedSolution(fit)
    ptable_std$id <- paste0(ptable_std$lhs, ptable_std$op, ptable_std$rhs)
    ptable$est_plot <- ptable_std$est.std[match(ptable$id, ptable_std$id)]
    if(all(is.na(ptable$est_plot))) ptable$est_plot <- ptable$est
  } else {
    ptable$est_plot <- ptable$est
  }
  
  # 生成图形对象
  p_obj <- semPlot::semPaths(
    object = fit, 
    layout = layout_mat,
    what = "path", 
    whatLabels = "no",
    DoNotPlot = TRUE,
    intercepts = FALSE, 
    residuals = FALSE,
    asize = 1.5,             
    edge.label.cex = label_cex, 
    edge.label.bg = "white",    # 强制白色背景，遮挡线条
    edge.label.color = "black", # 强制黑色文字
    nCharNodes = 0,
    fade = FALSE,
    mar = c(5, 3, 5, 3),        # 增加边距
    ...
  )
  
  # ============================================================================
  # 5. 节点样式定制 (Styling Nodes)
  # ============================================================================
  node_names_internal <- p_obj$graphAttributes$Nodes$names
  n_nodes <- length(node_names_internal)
  
  size_ri_w  <- 12; size_ri_h  <- 6    
  size_w_w   <- 8;  size_w_h   <- 4    
  size_obs_w <- 7;  size_obs_h <- 4    
  size_cov_w <- 6;  size_cov_h <- 4    
  
  for (j in 1:n_nodes) {
    nm <- node_names_internal[j]
    is_leftover <- nm %in% leftover_nodes
    
    if (is_leftover) {
      # 隐藏垃圾桶中的节点
      p_obj$graphAttributes$Nodes$width[j]  <- 0
      p_obj$graphAttributes$Nodes$height[j] <- 0
      p_obj$graphAttributes$Nodes$color[j]  <- NA
      p_obj$graphAttributes$Nodes$border.color[j] <- NA
      p_obj$graphAttributes$Nodes$labels[j] <- ""
      
    } else if (grepl("RI_", nm)) {
      p_obj$graphAttributes$Nodes$shape[j]  <- "ellipse"
      p_obj$graphAttributes$Nodes$width[j]  <- size_ri_w
      p_obj$graphAttributes$Nodes$height[j] <- size_ri_h
      
    } else if (grepl("^l", nm) && !grepl("RI_", nm)) {
      p_obj$graphAttributes$Nodes$shape[j]  <- "ellipse"
      p_obj$graphAttributes$Nodes$width[j]  <- size_w_w
      p_obj$graphAttributes$Nodes$height[j] <- size_w_h
      
    } else if (nm %in% covariates) {
      if (show_covariates) {
        p_obj$graphAttributes$Nodes$shape[j]  <- "rectangle"
        p_obj$graphAttributes$Nodes$width[j]  <- size_cov_w 
        p_obj$graphAttributes$Nodes$height[j] <- size_cov_h 
        p_obj$graphAttributes$Nodes$color[j]  <- "gray92"
      } else {
        # 理论上不会运行到这里，但保留作为兜底
        p_obj$graphAttributes$Nodes$width[j]  <- 0
        p_obj$graphAttributes$Nodes$height[j] <- 0
        p_obj$graphAttributes$Nodes$color[j]  <- NA
        p_obj$graphAttributes$Nodes$border.color[j] <- NA
        p_obj$graphAttributes$Nodes$labels[j] <- ""
      }
      
    } else {
      # 观测变量：在简化模式下需要隐藏
      if (m_type == "RI-CLPM" && is_measurement_simplified) {
        p_obj$graphAttributes$Nodes$width[j]  <- 0
        p_obj$graphAttributes$Nodes$height[j] <- 0
        p_obj$graphAttributes$Nodes$color[j]  <- NA
        p_obj$graphAttributes$Nodes$border.color[j] <- NA
        p_obj$graphAttributes$Nodes$labels[j] <- "" 
      } else {
        p_obj$graphAttributes$Nodes$shape[j]  <- "rectangle"
        p_obj$graphAttributes$Nodes$width[j]  <- size_obs_w
        p_obj$graphAttributes$Nodes$height[j] <- size_obs_h
      }
    }
  }
  
  # 标签替换
  current_labels <- p_obj$graphAttributes$Nodes$labels
  if (!is.null(lab_x)) {
    current_labels <- gsub("lx", lab_x, current_labels)
    current_labels <- gsub("^x", lab_x, current_labels)
    current_labels <- gsub("RI_x", paste0("RI_", lab_x), current_labels)
  }
  if (!is.null(lab_y)) {
    current_labels <- gsub("ly", lab_y, current_labels)
    current_labels <- gsub("^y", lab_y, current_labels)
    current_labels <- gsub("RI_y", paste0("RI_", lab_y), current_labels)
  }
  p_obj$graphAttributes$Nodes$labels <- current_labels
  
  # ============================================================================
  # 6. 连线样式定制 (Styling Edges)
  # ============================================================================
  # 转换为 list 以支持数学表达式（星号上标）
  p_obj$graphAttributes$Edges$labels <- as.list(p_obj$graphAttributes$Edges$labels)
  
  edges <- p_obj$Edgelist
  n_edges <- length(edges$from)
  if(is.null(p_obj$graphAttributes$Edges$edge.label.position)) {
    p_obj$graphAttributes$Edges$edge.label.position <- rep(0.5, n_edges)
  }
  
  for (i in 1:n_edges) {
    from <- node_names_internal[edges$from[i]]
    to   <- node_names_internal[edges$to[i]]
    row <- ptable[ptable$lhs == from & ptable$rhs == to, ][1, ]
    if (is.na(row$lhs)) row <- ptable[ptable$lhs == to & ptable$rhs == from, ][1, ] 
    
    if (!is.na(row$lhs)) {
      # A. 生成标签内容
      val <- row$est_plot
      p_val <- row$pvalue
      lbl <- sprintf(paste0("%.", digits, "f"), val)
      if (!is.na(val) && abs(val) < 1) lbl <- sub("0\\.", ".", lbl)
      lbl <- sub("-0\\.", "-.", lbl)
      sig_stars <- ""
      if (!is.na(p_val)) {
        if (p_val < 0.001) sig_stars <- "***"
        else if (p_val < 0.01) sig_stars <- "**"
        else if (p_val < 0.05) sig_stars <- "*"
      }
      
      if (sig_stars != "") {
        p_obj$graphAttributes$Edges$labels[[i]] <- substitute(paste(v)^s, list(v=lbl, s=sig_stars))
      } else {
        p_obj$graphAttributes$Edges$labels[[i]] <- lbl
      }
      
      # B. 设置线条颜色和样式
      lbl_code <- row$label
      col <- "gray60"; width <- 1.2; lty <- 1; curve <- 0; pos <- 0.5
      
      is_trash_edge <- (from %in% leftover_nodes || to %in% leftover_nodes)
      is_cov_internal <- (from %in% covariates && to %in% covariates) 
      is_cov_path <- (from %in% covariates && !to %in% covariates)    
      
      if (is_trash_edge || is_cov_internal) {
        # 1. 垃圾桶连线 / 控制变量内部相关 -> 隐身
        col <- "#00000000"
        p_obj$graphAttributes$Edges$labels[[i]] <- ""
        
      } else if (is_cov_path) {
        # 2. 控制变量回归路径
        if (use_wide_mode) {
          col <- "gray70"; width <- 1.0; lty <- 1; pos <- 0.2 
        } else {
          col <- "#00000000"
          p_obj$graphAttributes$Edges$labels[[i]] <- ""
        }
        
      } else if (m_type == "RI-CLPM" && is_measurement_simplified && grepl("^l|RI_", from) && !grepl("^l|RI_", to)) {
        # 3. 测量路径 (简化模式下隐身)
        col <- "#00000000"
        p_obj$graphAttributes$Edges$labels[[i]] <- ""
        
      } else {
        # 4. 核心路径
        if (!is.null(lbl_code) && nzchar(lbl_code)) {
          if (grepl("ar_x", lbl_code)) { 
            col <- "#1f77b4"; width <- 1.5; pos <- 0.5; curve <- 0 
          }
          else if (grepl("ar_y", lbl_code)) { 
            col <- "#ff7f0e"; width <- 1.5; pos <- 0.5; curve <- 0
          }
          else if (grepl("cl_xy", lbl_code)) { col <- "#d62728"; width <- 1.8; pos <- 0.2 }
          else if (grepl("cl_yx", lbl_code)) { col <- "#2ca02c"; width <- 1.8; pos <- 0.2 }
          else if (grepl("cov_xy", lbl_code)) { col <- "black"; width <- 1.5; curve <- -0.8; pos <- 0.5; lty <- 2 }
        }
        # 随机截距之间协方差线的曲率
        if (grepl("RI_", from) && grepl("RI_", to)) { 
          col <- "black"; lty <- 2; curve <- -1.0; width <- 1.5 
        }
        
        if (m_type == "RI-CLPM" && !is_measurement_simplified && grepl("^l|RI_", from) && !grepl("^l|RI_", to)) {
          col <- "gray80"; lty <- 3; width <- 1.2
          if (grepl("RI_", from)) pos <- 0.7 else pos <- 0.3
        }
      }
      
      if (edge_black && col != "#00000000" && !is.na(col)) col <- "black"
      
      p_obj$graphAttributes$Edges$color[i] <- col
      p_obj$graphAttributes$Edges$width[i] <- width
      p_obj$graphAttributes$Edges$lty[i]   <- lty
      p_obj$graphAttributes$Edges$curve[i] <- curve
      p_obj$graphAttributes$Edges$edge.label.position[i] <- pos
    }
  }
  
  plot(p_obj, edge.label.bg = "white")
}