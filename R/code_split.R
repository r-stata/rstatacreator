#' @title 拆分 Stata-Markdown 文件
#' @description 将 `.smd` 文件中的 Stata 代码块抽取为独立的 `.do` 文件，
#'   并生成供 [logfile_handel()] 使用的中间对象。
#' @param file 输入的 Stata-Markdown 文件路径，默认 `main.smd`。
#' @details 函数在当前目录创建 `asis_blocks`、`logfile_blocks`、`picture_blocks`
#'   三个目录（仅当不存在时创建），并写入 `temp_smd_dofile.do`、
#'   `new_md_content.rds`、`code_blocks.rds` 等中间文件。
#'   再次调用时只清理上一次由本包生成的带标记文件，不会删除用户自己的图片或 HTML。
#' @return 不可见地返回 `NULL`；主要副作用是在当前目录生成中间文件与目录。
#' @examples
#' \dontrun{
#' code_split("main.smd")
#' }
#' @seealso [logfile_handel()]
#' @import stringr
#' @import dplyr
#' @importFrom purrr map2
#' @importFrom readr write_rds
#' @export
code_split <- function(file = "main.smd"){
  # 只清理上一次由本包生成的中间文件，不碰用户文件
  .rstata_smd_cleanup(delete_pic = TRUE)
  md_content <- readLines(file)
  md_content %>%
    as_tibble() %>%
    mutate(value = paste0("[[ROW_", row_number(), "]]--", value)) %>%
    pull(value) -> md_content

  code_blocks <- str_extract_all(paste(md_content, collapse = "\n"), "```[\\s\\S]*?```")[[1]]
  output_dir <- "logfile_blocks"
  if (!dir.exists(output_dir)) {
    dir.create(output_dir)
  }
  picture_dir <- "picture_blocks"
  if (!dir.exists(picture_dir)) {
    dir.create(picture_dir)
  }
  asis_dir <- "asis_blocks"
  if (!dir.exists(asis_dir)) {
    dir.create(asis_dir)
  }
  # 给本包创建的目录打标记，供后续安全清理
  .rstata_smd_mark(c(output_dir, picture_dir, asis_dir))
  code_blocks[str_detect(code_blocks, "\\{stata")] -> code_blocks
  code_blocks %>%
    as_tibble() %>%
    mutate(rawid = row_number(),
           id = paste0("\n\n*- [[CODE_BLOCK_", row_number(), "]]")) %>%
    select(rawid, id, everything()) -> code_blocksdf
  code_blocksdf %>%
    filter(str_detect(value, "\\{stata asis\\}")) %>%
    mutate(value = str_remove_all(value, "```|\\{stata asis\\}(\\s*)\n"),
           value = str_remove_all(value, "\\[\\[ROW_(\\d{1,})\\]\\]--")) %>%
    mutate(res = map2(rawid, value, ~writeLines(.y, paste0(asis_dir, "/code_block", .x, ".do")))) -> tempres
  code_blocksdf %>%
    mutate(value = str_remove_all(value, "```|\\{stata\\}|\\{stata asis\\}"),
           value = paste0("set linesize 255\ncap graph close\ncap log close\nlog using logfile_blocks/tempsmddoclog", row_number(), ", replace text nomsg\n", value, "\nlog close\ncap graph export picture_blocks/tempsmddocpic", row_number(), ".png, replace width(4800)"),
           value = paste0(id, "\n", value),
           value = str_remove_all(value, "\\[\\[ROW_(\\d{1,})\\]\\]--")) %>%
    pull(value) %>%
    writeLines("temp_smd_dofile.do")
  new_md_content <- paste0(md_content, collapse = "\n")
  for (i in seq_along(code_blocks)) {
    code_block <- code_blocks[i]
    new_md_content <- str_replace_all(new_md_content, stringr::fixed(code_block), paste0("[[CODE_BLOCK_", i, "]]"))
  }
  new_md_content %>%
    str_remove_all("\\[\\[ROW_(\\d{1,})\\]\\]--") -> new_md_content
  new_md_content %>%
    write_rds("new_md_content.rds")
  code_blocks %>%
    write_rds("code_blocks.rds")
  .rstata_smd_record(c("temp_smd_dofile.do", "new_md_content.rds", "code_blocks.rds"))
  invisible(NULL)
}
