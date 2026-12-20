#' @title 生成数据预览图
#' @description 对数据框随机抽样若干行，生成带直方图或词云的表格式预览 PNG，
#'   常用于 RStata 数据中心的数据资料介绍页。
#' @param data 数据框或 tibble。
#' @param decimal_places 数值型变量保留的小数位数，默认 2。
#' @param output_file 输出 PNG 文件名，默认 `rstataoutput.png`。
#' @param slice 表格展示的最大行数，默认 20。
#' @param select 表格展示的最大列数，默认 12。
#' @param title 预览图标题，默认"数据概览"。
#' @param caption 表格标题文字。
#' @param fontsize 表格字号，默认 18。
#' @param addwm 逻辑值，是否添加 RStata 水印，默认 `FALSE`。
#' @param output_dir 输出目录，默认当前工作目录；目录不存在时自动创建。
#' @param data_source 数据来源说明，显示在表格底部。
#' @details 数值型变量画直方图，字符型变量画词云；两者均以 base64 内嵌到 HTML。
#'   表格字体使用包内霞鹜文楷，渲染过程不联网。
#'   渲染结束后只删除本次生成的 `rstatahist_*` 临时直方图，不会清理目录中其他 PNG。
#' @return 不可见地返回输出文件路径（`output_file`）。
#' @examples
#' \dontrun{
#' create_tablepre(mtcars, title = "mtcars 数据预览")
#' }
#' @seealso [generate_preview()]
#' @importFrom rstatatools addrswm
#' @importFrom knitr plot_crop
#' @importFrom htmlTable htmlTable
#' @importFrom ggwordcloud geom_text_wordcloud
#' @importFrom ggthemes theme_map
#' @import ggplot2
#' @import dplyr
#' @import stringr
#' @import magick
#' @export
create_tablepre <- function(data, decimal_places = 2,
                      output_file = "rstataoutput.png",
                      slice = 20, select = 12,
                      title = "\u6570\u636e\u6982\u89c8",
                      caption = "\u6570\u636e\u5904\u7406\uff1a\u5fae\u4fe1\u516c\u4f17\u53f7 RStata",
                      fontsize = 18, addwm = F,
                      data_source = "\u89c1\u4ecb\u7ecd", output_dir = ".") {
  output_dir <- path.expand(output_dir)
  allnames <- colnames(data)
  newselect <- ifelse(ncol(data) < 12, ncol(data), select)
  data <- dplyr::select(data, 1:newselect)
  # 检测数值型变量
  numeric_vars <- names(data)[sapply(data, is.numeric)]
  non_numeric_vars <- names(data)[!sapply(data, is.numeric)]
  subdata <- dplyr::slice_sample(data, n = ifelse(nrow(data) >= 20, 20, nrow(data)))
  dplyr::mutate_at(subdata, non_numeric_vars, as.character) -> subdata
  dplyr::mutate_at(data, non_numeric_vars, as.character) -> data

  # 清洗字符列：去 HTML 标签（gridtext 不支持 <a>/<pre> 等）、合并换行、截断超长文本
  # 避免 "gridtext has encountered a tag that isn't supported" 与
  # "variable names are limited to 10000 bytes" 两类报错
  clean_chr <- function(x) {
    x <- stringr::str_replace_all(x, "<[^>]*>", "")
    x <- stringr::str_replace_all(x, "[\r\n\t]+", " ")
    stringr::str_trunc(x, 60)
  }
  for (v in non_numeric_vars) {
    data[[v]] <- clean_chr(data[[v]])
    subdata[[v]] <- clean_chr(subdata[[v]])
  }

  # 保存直方图并生成 HTML 图像标签（图片 base64 内嵌，彻底避开 servr 相对路径 404 卡死）
  # hist_files 只记录本次生成的文件，清理时不会误删用户已有的 PNG
  hist_files <- character(0)
  histograms_html <- sapply(names(data), function(var) {
    try({
      filename <- tempfile(pattern = paste0("rstatahist_", var, "_"), fileext = ".png")
      hist_files <<- c(hist_files, filename)
      if (var %in% numeric_vars) {
        p <- ggplot(data, aes(x = !!sym(var))) +
          geom_histogram(fill = "#66c2a5", color = "#66c2a5") +
          ggthemes::theme_map()
        ggsave(filename, p, width = 3, height = 1)
      }
      if (var %in% non_numeric_vars) {
        p <- ggplot(subdata, aes(label = !!sym(var), size = sample(1:10, nrow(subdata), replace = T), color = !!sym(var))) +
          ggwordcloud::geom_text_wordcloud(family = getOption("rstatacreator.cnfont", "PingFang SC")) +
          scale_size_area(max_size = 10) +
          ggthemes::theme_map() +
          scale_color_manual(values = rep(c("#FED90FFF", "#424F46FF", "#D1B271FF", "#FB4122FF",
                                            "#ABC67DFF", "#0363C3FF", "#7A491EFF", "#000000FF", "#FC0209FF",
                                            "#46732EFF"), 4))
        ggsave(filename, p, width = 3, height = 1)
      }
      b64 <- base64enc::base64encode(filename)
      paste0('<img src="data:image/png;base64,', b64, '" width="150" height="50">')
    })
  })
  histograms_html[is.null(histograms_html)] <- ""

  # 格式化数值型变量的小数位数
  data_formatted <- dplyr::slice(data, 1:min(slice, nrow(data)))
  data_formatted[numeric_vars] <- lapply(data_formatted[numeric_vars], function(x) round(x, decimal_places))

  # 创建 HTML 表格（字体改为系统字体回退，不依赖外部字体 URL，避免无头 Chrome 等待网络）
  html_table <- htmlTable(
    rbind(
      c(histograms_html, rep("", length(non_numeric_vars))),  # \u7b2c\u4e00\u884c\uff1a\u76f4\u65b9\u56fe
      data_formatted                                         # \u5176\u4ed6\u884c\uff1a\u6570\u636e
    ),
    header = names(data_formatted),
    rnames = c("", seq_len(nrow(data_formatted))),
    caption = caption,
    tfoot = paste0("\u603b\u89c2\u6d4b\u503c\u6570\uff1a", nrow(data), "; \u603b\u53d8\u91cf\u6570\uff1a", ncol(data), "<br>\u9664\u4e86\u5c55\u793a\u7684\u53d8\u91cf\uff0c\u8fd8\u5305\u542b\u8fd9\u4e9b\u53d8\u91cf\uff1a",
                   paste0(allnames, collapse = "\u3001"), "<br> \u6570\u636e\u6765\u6e90\uff1a", data_source)
  )
  paste0("<!DOCTYPE html><html><head><meta charset='UTF-8'><title>Table with Histograms</title><style>",
         "table {width: 100%;border-collapse: collapse;font-family: 'LXGWWenKai', 'PingFang SC', sans-serif;font-size: ", fontsize, "px;}",
         "th, td {padding: 10px;text-align: left;border: 1px solid #ddd;}",
         "th {background-color: #fff5e3;color: #9b6e23;}",
         "tr:nth-child(even) {background-color: #f2f2f2;}",
         "tr:nth-child(odd) {background-color: #ffffff;}",
         "td:first-child {background-color: #d2af81; font-weight: bold;}",
         "h1 {font-family: 'LXGWWenKai', 'PingFang SC', sans-serif;text-align: center;}",
         "</style></head><body><h1> ", title, " </h1>",
         html_table, "</body></html>") -> html_table
  # 渲染为 PNG：走统一辅助函数，内嵌霞鹜文楷字体 + base64 图片 +
  # Chrome 稳定性参数，无需 servr 本地服务器。
  # 注意：必须在直方图 base64 内嵌到 HTML 之后再渲染。
  html_file <- tempfile(pattern = "rstata_table_", fileext = ".html")
  pdf_file <- tempfile(pattern = "rstata_table_", fileext = ".pdf")
  dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)
  out_file <- if (grepl("^(/|[A-Za-z]:)", output_file)) output_file else file.path(output_dir, output_file)
  html_to_png(html_table, html_file, pdf_file, out_file,
              paperWidth = 16, paperHeight = 12)

  # 只删除本次调用生成的直方图临时文件（已 base64 内嵌到 HTML），
  # 不扫描目录、不按通配删除，避免误删用户已有的 PNG
  lapply(hist_files[file.exists(hist_files)], file.remove)

  # 添加水印
  if (addwm == T) {
    rstatatools::addrswm(out_file)
  }

  # 添加白色边框

  # 读取图片
  img <- magick::image_read(out_file)

  # 添加 50 像素宽的白色边框
  img_with_border <- image_border(img, color = "white", geometry = "50x50")

  # 保存图片
  image_write(img_with_border, path = out_file)
  invisible(out_file)
}
