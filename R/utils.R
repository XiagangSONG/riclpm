#' @importFrom magrittr %>%
#' @export
magrittr::`%>%`

# 消除 R CMD Check 对 dplyr 非标准评估的 Note
utils::globalVariables(c(
  "lhs", "op", "rhs", "label", "estimate", "std.all", "p.value", 
  "Type", "Estimate", "Std_Est", "P_Value", "Sig", 
  "ri_name", "w_prefix", "x_names", "y_names"
))


.onAttach <- function(libname, pkgname) {
  packageStartupMessage("❤️  欢迎使用天使霞刚精心打造的 RICLPM Package！")
  packageStartupMessage("🎉  祝您科研顺利，每次分析都有惊喜发现！")
}