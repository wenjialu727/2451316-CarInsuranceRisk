# ============================================================
# 00_paths.R
# 统一的项目根目录定位，供 01/02/03/04/05 及 app 调用。
#
# 设计意图：仓库克隆到任意路径都能直接运行，不依赖作者本机路径。
# 各脚本开头统一写法：
#   .args <- commandArgs(trailingOnly = FALSE)
#   .script <- sub("^--file=", "", grep("^--file=", .args, value = TRUE))
#   .code_dir <- if (length(.script)) dirname(.script) else "code"
#   source(file.path(.code_dir, "00_paths.R"))
#   root <- project_root()
# ============================================================

project_root <- function() {
  args <- commandArgs(trailingOnly = FALSE)
  file_arg <- grep("^--file=", args, value = TRUE)
  if (length(file_arg) == 1) {
    script_dir <- dirname(sub("^--file=", "", file_arg))
    return(normalizePath(file.path(script_dir, ".."), mustWork = TRUE))
  }
  if (dir.exists("code") && dir.exists("data")) {
    return(normalizePath("."))
  }
  stop("无法定位项目根目录：请用 Rscript code/xx.R 运行，或把工作目录设为项目根目录")
}
