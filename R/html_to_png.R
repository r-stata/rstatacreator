#' @title html_to_png: 将内嵌 HTML 渲染为 PNG（无 servr 依赖）
#' @description 内部辅助函数：把 HTML 中所有本地图片（src / background-image url）
#'              转成 base64 data URI，将本地霞鹜文楷字体内嵌为 base64 @font-face
#'              （避免外部字体 URL 网络等待、以及系统字体族名不匹配导致回退），
#'              用带稳定性参数的无头 Chrome 打印为 PDF 再转 PNG。彻底避开 servr 相对路径 404 卡死。
#' @param html HTML 字符串
#' @param html_file 临时 HTML 文件名
#' @param pdf_file 临时 PDF 文件名
#' @param output_file 输出 PNG 文件名
#' @param paperWidth 纸张宽度（英寸）
#' @param paperHeight 纸张高度（英寸）
#' @param dpi 输出分辨率
#' @param font_file 可选：本地字体文件路径（ttf/otf）。为 NULL 时优先使用包内自带的
#'                  霞鹜文楷（`inst/fonts/LXGWWenKai-Regular.ttf`），再回退到系统字体目录；
#'                  也可通过 `options(rstatacreator.font_file = "...")` 全局指定。
#' @keywords internal
#' @noRd

# 已知在线静态资源 → 包内文件映射。渲染时统一替换为 base64 data URI，彻底离线。
.rstatacreator_asset_map <- function() {
  base <- "https://mdniceczx.oss-cn-beijing.aliyuncs.com/"
  rel <- c(
    "%E7%9F%AD%E4%B9%A6%E5%B9%B3%E5%8F%B0.png",
    "%E6%B7%B1%E8%89%B2%E8%83%8C%E6%99%AF%E5%BE%AE%E4%BF%A1%E5%85%AC%E4%BC%97%E5%8F%B7%E4%BA%8C%E7%BB%B4%E7%A0%81.png",
    "20230421232743.png",
    "20220925175906.png"
  )
  files <- c(
    "duanshu_qr.png",
    "wechat_qr_dark.png",
    "20230421232743.png",
    "20220925175906.png"
  )
  local_paths <- vapply(files, function(f) {
    system.file("assets", f, package = "rstatacreator")
  }, character(1))
  stats::setNames(local_paths, paste0(base, rel))
}

# 内部：把 HTML 中的外链字体 / 图片全部换成包内资源的 base64 data URI。
# 返回的 HTML 不含任何需要联网加载的静态资源。
embed_html_assets <- function(html, font_file = NULL) {
  # 1. 已知的在线资源（二维码、示例图）→ 包内本地路径
  asset_map <- .rstatacreator_asset_map()
  for (u in names(asset_map)) {
    local_path <- asset_map[[u]]
    if (nzchar(local_path) && file.exists(local_path)) {
      html <- gsub(u, local_path, html, fixed = TRUE)
    }
  }

  # 2. 本地图片（相对路径 / 绝对路径）→ base64 data URI
  urls <- unique(c(
    regmatches(html, gregexpr('src="[^"]+\\.(png|jpg|jpeg|gif)"', html, ignore.case = TRUE))[[1]],
    regmatches(html, gregexpr("url\\('?[^')]+\\.(png|jpg|jpeg|gif)'?\\)", html, ignore.case = TRUE))[[1]]
  ))
  paths <- character(0)
  for (u in urls) {
    m <- regmatches(u, regexpr('[^"\'()]+\\.(png|jpg|jpeg|gif)', u, ignore.case = TRUE))
    if (length(m) > 0 && m != "") paths <- c(paths, m)
  }
  paths <- unique(paths)
  for (p in paths) {
    if (grepl("^https?://", p)) next  # \u672a\u767b\u8bb0\u7684\u5728\u7ebf\u56fe\u7247\u4fdd\u6301\u539f\u6837\uff0c\u4ea4\u7531\u8c03\u7528\u65b9\u5904\u7406
    # 相对路径找不到时，回退到工作目录下的同名文件（兼容旧调用；当前输入图均使用绝对路径）
    f <- if (file.exists(p)) p else if (file.exists(basename(p))) basename(p) else NA_character_
    if (is.na(f)) next
    ext <- tolower(tools::file_ext(f))
    mime <- switch(ext, jpg = "jpeg", jpeg = "jpeg", png = "png", gif = "gif", ext)
    b64 <- paste0("data:image/", mime, ";base64,", base64enc::base64encode(f))
    html <- gsub(p, b64, html, fixed = TRUE)
  }

  # 3. 字体：删除所有 @font-face，统一注入包内霞鹜文楷的 base64 @font-face
  html <- gsub("@font-face\\s*\\{[^}]*\\}", "", html)

  # 优先级：options 指定 > 包内自带字体(inst/fonts) > 系统字体目录
  if (is.null(font_file)) font_file <- getOption("rstatacreator.font_file")
  if (is.null(font_file)) {
    pkg_font <- system.file("fonts", "LXGWWenKai-Regular.ttf", package = "rstatacreator")
    if (nzchar(pkg_font) && file.exists(pkg_font)) font_file <- pkg_font
  }
  if (is.null(font_file)) {
    candidates <- c(
      "~/Library/Fonts/LXGWWenKai-Regular.ttf",
      "/Library/Fonts/LXGWWenKai-Regular.ttf",
      "~/.local/share/fonts/LXGWWenKai-Regular.ttf",
      "~/.fonts/LXGWWenKai-Regular.ttf",
      "C:/Windows/Fonts/LXGWWenKai-Regular.ttf"
    )
    for (cf in candidates) {
      cf <- path.expand(cf)
      if (file.exists(cf)) { font_file <- cf; break }
    }
  }

  if (!is.null(font_file) && file.exists(font_file)) {
    ext <- tolower(tools::file_ext(font_file))
    fmt <- switch(ext, ttf = "truetype", otf = "opentype", woff = "woff", woff2 = "woff2", "truetype")
    mime <- switch(ext, ttf = "font/ttf", otf = "font/otf", woff = "font/woff", woff2 = "font/woff2", "font/ttf")
    fb64 <- base64enc::base64encode(font_file)
    face <- paste0(
      "@font-face{font-family:'LXGWWenKai';font-style:normal;font-weight:400;",
      "src:url(data:", mime, ";base64,", fb64, ") format('", fmt, "');}"
    )
    if (grepl("<style>", html, fixed = TRUE)) {
      html <- sub("<style>", paste0("<style>", face), html, fixed = TRUE)
    } else if (grepl("</head>", html, fixed = TRUE)) {
      html <- sub("</head>", paste0("<style>", face, "</style></head>"), html, fixed = TRUE)
    } else {
      html <- paste0("<style>", face, "</style>", html)
    }
  } else {
    # 找不到本地字体时，仅做安全回退（不再制造畸形嵌套引号）
    html <- gsub("'LXGWWenKai'", "'PingFang SC','Microsoft YaHei'", html)
    html <- gsub("LXGWWenKai", "PingFang SC", html)
  }

  html
}

html_to_png <- function(html, html_file, pdf_file, output_file,
                        paperWidth = 16, paperHeight = 12, dpi = 300,
                        font_file = NULL) {
  # 兜底：pdftools 不会展开 ~，所有输出路径统一在这里展开
  output_file <- path.expand(output_file)
  # 外链字体 / 图片全部换成包内资源的 base64 data URI
  html <- embed_html_assets(html, font_file)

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
