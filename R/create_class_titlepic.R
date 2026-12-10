#' @title 从 HTML 文件生成课程标题图（内部函数）
#' @description 读取用户提供的 HTML，内嵌包内字体与二维码后，
#'   分别按微信公众号与短书比例渲染标题图，并输出 PDF。
#' @param htmlfile HTML 文件路径。
#' @details 由于是内部函数，不导出到命名空间；渲染前会统一替换外链资源，避免联网。
#' @return 不可见地返回 `NULL`。
#' @keywords internal
#' @noRd
create_class_titlepic  <- function(htmlfile){
  stopifnot(length(tools::file_path_as_absolute(htmlfile)) == 1 & file.exists(tools::file_path_as_absolute(htmlfile)))

  clean_css <- '
  <style>
  * {
    text-shadow: none !important;
    box-shadow: none !important;
    outline: none !important;
    border: none !important;
  }
  </style>
  '

  html <- readLines(tools::file_path_as_absolute(htmlfile), warn = FALSE, encoding = "UTF-8")
  # 外链字体 / 二维码统一替换为包内资源的 base64 data URI，渲染时无需联网
  html <- embed_html_assets(paste(html, collapse = "\n"))
  # 插入 CSS 到 HTML
  if (grepl("</head>", html, fixed = TRUE)) {
    html <- sub("</head>", paste0(clean_css, "</head>"), html, fixed = TRUE)
  } else {
    html <- paste0(clean_css, html)
  }
  tmp <- tempfile(pattern = "rstata_classtitle_", fileext = ".html")
  tmppdf <- tempfile(pattern = "rstata_classtitle_", fileext = ".pdf")
  on.exit(try(file.remove(c(tmp, tmppdf)), silent = TRUE), add = TRUE)
  writeLines(html, tmp, useBytes = TRUE)

  # wechat
  servr::httd() -> p
  pagedown::chrome_print(tmp,
                         tmppdf,
                         options = list(paperWidth = 23.5, paperHeight = 10))
  p$stop_server()

  # 转换成 png 文件
  pdftools::pdf_convert(tmppdf,
                        dpi = 300,
                        filenames = paste0(str_remove(tools::file_path_as_absolute(htmlfile), basename(tools::file_path_as_absolute(htmlfile))), "wechat_titlepic.png"), pages = 1)

  # 去除边缘空白
  knitr::plot_crop(paste0(str_remove(tools::file_path_as_absolute(htmlfile), basename(tools::file_path_as_absolute(htmlfile))), "wechat_titlepic.png"))

  # duanshu
  servr::httd() -> p
  pagedown::chrome_print(tmp,
                         tmppdf,
                         options = list(paperWidth = 16, paperHeight = 9))
  p$stop_server()

  # 转换成 png 文件
  pdftools::pdf_convert(tmppdf,
                        dpi = 300,
                        filenames = paste0(str_remove(tools::file_path_as_absolute(htmlfile), basename(tools::file_path_as_absolute(htmlfile))), "duanshu_titlepic.png"), pages = 1)

  # 去除边缘空白
  knitr::plot_crop(paste0(str_remove(tools::file_path_as_absolute(htmlfile), basename(tools::file_path_as_absolute(htmlfile))), "duanshu_titlepic.png"))

  # 打印成 pdf
  servr::httd() -> p
  pagedown::chrome_print(tmp,
                         paste0(tools::file_path_sans_ext(tools::file_path_as_absolute(htmlfile)), ".pdf"),
                         options = list(paperWidth = 21.0/2.54, paperHeight = 29.7/2.54))
  p$stop_server()
}
