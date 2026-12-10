#' @title 处理 Stata-Markdown 文件编译的后续程序
#' @description 读取 [code_split()] 生成的中间文件，把 Stata 日志与图片回填到 Markdown，
#'   输出 `.Rmd` 并在 pandoc 可用时编译为 HTML。
#' @param file 原始 `.smd` 文件名，默认 `main.smd`。
#' @param mdfile 拆分阶段生成的正文 RDS 文件，默认 `new_md_content.rds`。
#' @param codefile 拆分阶段生成的代码块 RDS 文件，默认 `code_blocks.rds`。
#' @param delete_pic 逻辑值，是否一并删除中间生成的图片，默认 `FALSE`（保留图片）。
#' @param pandoc_dir pandoc 所在目录，默认取自 `rmarkdown::find_pandoc()`。
#' @details 需要先运行 [code_split()] 生成本函数的输入文件。
#'   清理阶段只删除由本包生成、且带标记的文件，不会误删用户自己的图片或 HTML。
#' @return 不可见地返回 `NULL`；副作用是生成 `.Rmd`（及可能的 HTML）并清理中间文件。
#' @examples
#' \dontrun{
#' code_split("main.smd")
#' logfile_handel("main.smd")
#' }
#' @seealso [code_split()]
#' @import stringr
#' @import dplyr
#' @import fs
#' @import rmarkdown
#' @importFrom rmarkdown render
#' @importFrom tools file_path_sans_ext
#' @importFrom readr read_rds
#' @export
logfile_handel <- function(file = "main.smd",
                           mdfile = "new_md_content.rds",
                           codefile = "code_blocks.rds",
                           delete_pic = F,
                           pandoc_dir = rmarkdown::find_pandoc()$dir) {
  stopifnot(file.exists("logfile_blocks"))
  stopifnot(file.exists(mdfile))
  stopifnot(file.exists(codefile))
  read_rds(mdfile) -> new_md_content
  read_rds(codefile) -> code_blocks
  str_remove_all(code_blocks, "\\[\\[ROW_(\\d{1,})\\]\\]--") -> code_blocks

  for (i in seq_along(code_blocks)) {
    code_block <- code_blocks[i]
    new_md_content <- str_replace_all(new_md_content, stringr::fixed(code_block), paste0("[[CODE_BLOCK_", i, "]]"))
  }

  for(x in fs::dir_ls("logfile_blocks")) {
    readLines(x) %>%
      paste0(collapse = "\n") %>%
      str_replace_all("///(\\s*)\n> ", "/// \n\\. ") %>%
      str_remove_all("\n> ") %>%
      str_split_1("\\n") %>%
      as_tibble() %>%
      dplyr::filter(value != "" & value != ". " & value != ". log close") %>%
      mutate(value = if_else(str_detect(value, "^\\. "),
                             paste0(str_remove(value, "^\\. ")),
                             paste0("*> ", value))) %>%
      pull(value) %>%
      writeLines(x)
  }
  # add water mark
  lapply(fs::dir_ls("picture_blocks", regexp = "png"),
         rstatatools::addrswm)
  for (i in 1:length(code_blocks)) {
    asis_blocks <- ""
    picture_blocks <- ""
    logfile_blocks <- ""
    if (file.exists(paste0("asis_blocks/code_block", i, ".do"))) {
      asis_blocks <- paste0("```stata\n", str_trim(paste0(readLines(paste0("asis_blocks/code_block", i, ".do")), collapse = "\n")), "\n```")
    }
    if (file.exists(paste0("picture_blocks/tempsmddocpic", i, ".png"))) {
      picture_blocks <- paste0("![](", paste0("picture_blocks/tempsmddocpic", i, ".png"), ")")
    }
    if (!file.exists(paste0("asis_blocks/code_block", i, ".do"))) {
      logfile_blocks <- paste0("```stata\n", str_trim(paste0(readLines(paste0("logfile_blocks/tempsmddoclog", i, ".log")), collapse = "\n")), "\n```")
    }

    new_md_content <- str_replace(new_md_content, paste0("\\[\\[CODE_BLOCK_", i, "\\]\\]"), paste0(asis_blocks, "\n", logfile_blocks, "\n\n", picture_blocks))
  }
  writeLines(new_md_content, paste0(tools::file_path_sans_ext(basename(file)), ".Rmd"))
  try({
    if (rmarkdown::pandoc_available()) {
      rmarkdown::render(paste0(tools::file_path_sans_ext(basename(file)), ".Rmd"))
    }
    if (!rmarkdown::pandoc_available()) {
      message("\u5982\u679c\u6ca1\u6709\u751f\u6210\u5bf9\u5e94\u7684 html \u6587\u4ef6\uff0c\u9700\u8981\u4f7f\u7528 RStudio \u624b\u52a8\u7f16\u8bd1\uff01")
    }
  })
  # 只清理本包生成且带标记的中间文件；delete_pic = TRUE 时额外清理图片
  .rstata_smd_cleanup(delete_pic = delete_pic)
  invisible(NULL)
}
