#' @title 批量写入版权标志文件
#' @description 将 RStata 标识图片和版权声明 PDF 复制到指定文件夹及其所有子文件夹，
#'   常用于数据资料发布前的批量打标。
#' @param dir 目标文件夹路径。
#' @param logo RStata 标识图片路径，默认使用包内自带的 `rstata.png`。
#' @param license 版权声明 PDF 路径，默认使用包内自带的 `copyright.pdf`。
#' @details 两个标志文件均随包分发，不再依赖作者本机路径，因此可在任意机器上运行。
#'   若目标文件夹中已存在同名文件，会被覆盖。
#' @return 不可见地返回 `NULL`；副作用是向 `dir` 及其子文件夹写入两个文件。
#' @examples
#' \dontrun{
#' create_trade_marker(tempdir())
#' }
#' @seealso [generate_preview()]
#' @export
create_trade_marker <- function(dir,
                                logo = system.file("assets", "rstata.png", package = "rstatacreator"),
                                license = system.file("assets", "copyright.pdf", package = "rstatacreator")) {
  stopifnot(dir.exists(dir))
  copy_once <- function(target_dir) {
    file.copy(logo, file.path(target_dir, "rstata.png"), overwrite = TRUE)
    file.copy(license, file.path(target_dir, "\u7248\u6743\u58f0\u660e.pdf"), overwrite = TRUE)
  }
  copy_once(dir)
  lapply(fs::dir_ls(dir, recurse = TRUE, type = "directory"), copy_once)
  invisible(NULL)
}
