#' @title 创建 readme.txt 模板文件
#' @description 在当前工作目录生成一个 YAML 格式的 `readme.txt` 模板，
#'   并自动打开文本编辑器供填写。该文件供 [generate_preview()] 读取，
#'   用于批量生成封面、标题图和数据预览图。
#' @details 模板字段包括：`scheme`（light/dark）、`fulltitle`、`title`、`subtitle`、
#'   `titlepic`、`coverpic`、`data-preview` 和 `data-source`。
#' @return 不可见地返回 `NULL`；副作用是创建并打开 `readme.txt`。
#' @examples
#' \dontrun{
#' create_readme()
#' }
#' @seealso [generate_preview()]
#' @importFrom utils file.edit
#' @export
create_readme <- function(){
  writeLines("scheme:
fulltitle:
title:
subtitle:
titlepic:
coverpic:
-

data-preview:
-

data-source:
", "readme.txt")
  file.edit("readme.txt")
  message(paste0("\u5728 ", getwd(), " \u6587\u4ef6\u5939\u4e0b\u521b\u5efa\u4e86 readme.txt \u6587\u4ef6!"))
}
