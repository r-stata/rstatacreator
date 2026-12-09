#' @title html_to_png: 将内嵌 HTML 渲染为 PNG（无 servr 依赖）
#' @description 内部辅助函数：把 HTML 中所有本地图片（src / background-image url）
#'              转成 base64 data URI，移除外部字体 URL，用带稳定性参数的无头
#'              Chrome 打印为 PDF 再转 PNG。彻底避开 servr 相对路径 404 卡死。
#' @param html HTML 字符串
#' @param html_file 临时 HTML 文件名
#' @param pdf_file 临时 PDF 文件名
#' @param output_file 输出 PNG 文件名
#' @param paperWidth 纸张宽度（英寸）
#' @param paperHeight 纸张高度（英寸）
#' @param dpi 输出分辨率
#' @keywords internal
#' @noRd
html_to_png <- function(html, html_file, pdf_file, output_file,
                        paperWidth = 16, paperHeight = 12, dpi = 300) {
  # 1. 本地图片（相对路径 / 绝对路径）转 base64 data URI
  urls <- unique(c(
    regmatches(html, gregexpr('src="[^"]+\\.(png|jpg|jpeg|gif)"', html, ignore.case = TRUE))[[1]],
    regmatches(html, gregexpr("url\\('?[^')]+\\.(png|jpg|jpeg|gif)'?\\)", html, ignore.case = TRUE))[[1]]
  ))
  # 提取纯路径部分
  paths <- character(0)
  for (u in urls) {
    m <- regmatches(u, regexpr('[^"\'()]+\\.(png|jpg|jpeg|gif)', u, ignore.case = TRUE))
    if (length(m) > 0 && m != "") paths <- c(paths, m)
  }
  paths <- unique(paths)
  for (p in paths) {
    if (grepl("^https?://", p)) next  # 网络图片交给 Chrome，不内嵌
    # 相对路径找不到时，回退到工作目录下的同名文件（create_coverpage 会把图片拷到 cwd）
    f <- if (file.exists(p)) p else if (file.exists(basename(p))) basename(p) else NA_character_
    if (is.na(f)) next
    ext <- tolower(tools::file_ext(f))
    mime <- switch(ext, jpg = "jpeg", jpeg = "jpeg", png = "png", gif = "gif", ext)
    b64 <- paste0("data:image/", mime, ";base64,", base64enc::base64encode(f))
    html <- gsub(p, b64, html, fixed = TRUE)
  }

  # 2. 去掉外部字体 @font-face，改用系统字体回退
  html <- gsub("@font-face\\s*\\{[^}]*\\}", "", html)
  html <- gsub("LXGWWenKai", "'LXGWWenKai','PingFang SC',sans-serif", html)

  # 3. 写 HTML → PDF → PNG，Chrome 加稳定性参数
  writeLines(html, html_file)
  on.exit(try(file.remove(html_file), silent = TRUE), add = TRUE)
  on.exit(try(file.remove(pdf_file), silent = TRUE), add = TRUE)
  pagedown::chrome_print(html_file, pdf_file,
    extra_args = c("--disable-dev-shm-usage", "--no-sandbox"),
    options = list(paperWidth = paperWidth, paperHeight = paperHeight))
  pdftools::pdf_convert(pdf_file, dpi = dpi, pages = 1, filenames = output_file)
  knitr::plot_crop(output_file)
  invisible(output_file)
}
