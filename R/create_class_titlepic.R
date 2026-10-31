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

  # 插入 CSS 到 HTML
  html <- readLines(tools::file_path_as_absolute(htmlfile), warn = FALSE, encoding = "UTF-8")
  html <- c(html[1], clean_css, html[-1])
  tmp <- tempfile(fileext = ".html")
  tmppdf <- tempfile(fileext = ".pdf")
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
