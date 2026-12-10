# 内部辅助：Stata-Markdown 工作流的中间文件安全清理
#
# 原则：只删除本包生成、且带有标记的文件；用户放入同一目录的 PNG / HTML / 其他文件
# 一律保留。目录只有在清空（仅剩标记文件）后才会被删除。

.rstata_smd_manifest <- ".rstata_smd_manifest"

# 清理上一次运行生成的中间文件
# delete_pic = TRUE 时同时清理 picture_blocks 中的图片
.rstata_smd_cleanup <- function(delete_pic = FALSE) {
  mf <- .rstata_smd_manifest
  if (file.exists(mf)) {
    files <- readLines(mf, warn = FALSE)
    files <- files[nzchar(files)]
    for (f in files) {
      if (file.exists(f)) file.remove(f)
    }
    file.remove(mf)
  }

  dirs <- c("asis_blocks", "logfile_blocks")
  if (isTRUE(delete_pic)) dirs <- c(dirs, "picture_blocks")

  for (d in dirs) {
    marker <- file.path(d, ".rstata_generated")
    if (!dir.exists(d) || !file.exists(marker)) next

    # 只删除本包生成的具体文件名，不做通配删除
    files <- list.files(d, full.names = TRUE, all.files = TRUE, no.. = TRUE)
    pattern <- paste0(
      "^code_block[0-9]+\\.do$",
      "|^tempsmddoclog[0-9]+\\.log$",
      "|^tempsmddocpic[0-9]+\\.png$"
    )
    for (f in files) {
      bn <- basename(f)
      if (bn == ".rstata_generated") next
      if (grepl(pattern, bn)) file.remove(f)
    }

    remain <- setdiff(list.files(d, all.files = TRUE, no.. = TRUE), ".rstata_generated")
    if (length(remain) == 0) {
      file.remove(marker)
      fs::dir_delete(d)
    }
  }
  invisible(NULL)
}

# 给本包创建的目录打标记
.rstata_smd_mark <- function(dirs) {
  for (d in dirs) {
    if (dir.exists(d)) {
      file.create(file.path(d, ".rstata_generated"), showWarnings = FALSE)
    }
  }
  invisible(NULL)
}

# 记录本次生成的固定文件名，供下次精确清理
.rstata_smd_record <- function(files) {
  writeLines(files, .rstata_smd_manifest, useBytes = TRUE)
  invisible(NULL)
}
