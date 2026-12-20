#' @title 为图片添加 RStata 风格边框
#' @description 将一张图片嵌入 RStata 风格的圆角边框版式，右上角带短书平台二维码，
#'   底部为学院标识与点状虚线。版式中的字体与二维码均取自包内资源，渲染过程不联网。
#' @param img 图片路径，或 http(s) 图片地址；为网址时会先下载到当前工作目录。
#' @param output_file 输出 PNG 文件名，默认为 `withborder_<原文件名>`。
#' @param title 边框内显示的标题。
#' @param subtitle 边框内显示的副标题。
#' @param caption 底部说明文字。当前版式未实际渲染该文字，保留参数以兼容旧调用。
#' @param addwm 逻辑值，是否添加 RStata 水印，默认 `FALSE`。
#' @param output_dir 输出目录，默认当前工作目录；目录不存在时自动创建。
#' @details 函数先用无头 Chrome 将 HTML 打印为 PDF，再转成 300 dpi 的 PNG。
#'   霞鹜文楷字体与二维码图片在渲染前被统一替换为 base64 data URI，
#'   因此不需要 `servr` 本地服务器，也不会访问外部网络。
#' @return 不可见地返回输出文件路径；主要副作用是在 `output_dir` 中生成 PNG。
#' @examples
#' \dontrun{
#' img <- system.file("assets", "20230421232743.png", package = "rstatacreator")
#' add_picborder(img, title = "示例标题", subtitle = "示例副标题")
#' }
#' @seealso [create_titlepic()]、[create_coverpage()]
#' @importFrom utils download.file
#' @importFrom rstatatools addrswm
#' @export
add_picborder <- function(img = system.file("assets", "20230421232743.png", package = "rstatacreator"), output_file = paste0("withborder_", basename(img)),
                         title = "\u6807\u9898",
                         subtitle = "\u526f\u6807\u9898",
                         caption = "\u6570\u636e\u6765\u6e90",
                         addwm = F, output_dir = ".") {
  output_dir <- path.expand(output_dir)
  # 输入图片：网址下载到临时文件，本地路径直接使用，不再复制到工作目录
  if (!grepl("^https?://", img)) img <- path.expand(img)
  if (grepl("^https?://", img)) {
    img_url <- img
    img <- tempfile(pattern = "rstata_input_", fileext = ".png")
    download.file(img_url, img, quiet = TRUE)
    on.exit(try(file.remove(img), silent = TRUE), add = TRUE)
  }
  qr_path <- system.file("assets", "duanshu_qr.png", package = "rstatacreator")
  htmlstr <- paste0("<!DOCTYPE html><html lang=\"zh-CN\"><head><meta charset=\"UTF-8\"><meta name=\"viewport\"content=\"width=device-width, initial-scale=1.0\"><title>RStata\u56fe\u8868\u8fb9\u6846</title><style>body{font-family:LXGWWenKai;display:flex;justify-content:center;align-items:center;height:100vh;margin:0;background-color:#ffffff}.box{width: 400px;background-color: #ffffff;border-color: #f0f0f0;border-width: 3px;border-style: solid;border-radius: 15px;padding: 20px;position: relative;}.title{font-size:24px;font-weight:bold;margin-bottom:10px}.subtitle{font-size:16px;color:#666666;margin-bottom:30px}.qr-code{position:absolute;top:20px;right:20px;width:80px;height:80px;background-color:#e0e0e0;border-radius:10px}.imageraw {width: auto;height: auto;}.image{width: auto;height: auto;vertical-align: center;border-radius: 5px;border-color: #f0f0f0;border-width: 1px;border-style: solid;background-color: #ffffff;max-width: 100%;}.imageqr {width: auto;height: auto;vertical-align: center;border-radius: 0px;border-color: #ffffff;border-width: 1px;border-style: solid;max-width: 100%;}.footer{font-size:14px;color:#888888;margin-bottom:10px}.footer:last-child{margin-bottom:0}.bottom-text{text-align:right;horizontal-align:center;font-size:12px;color:#aaaaaa;align-items:stretch;display:flex;margin-top:10px}.dashed-line{flex-grow:1;border-top:3px dotted#cccccc;margin-right:10px;margin-top:5px}</style></head><body><div class=\"box\"><div class=\"title\">", title, "</div><div class=\"subtitle\">", subtitle, "</div><div class=\"qr-code\"><img class=\"imageqr\"src=\"", qr_path, "\"/></div><div class=\"imageraw\"><img class=\"image\"src=\"", img, "\"/></div><div class=\"bottom-text\"><div class=\"dashed-line\"></div><span style=\"color:#f05c3b\">R</span><span style=\"color:#fed439\">S</span><span style=\"color:#fd7446\">ta</span><span style=\"color:#71d0f5\">ta</span><span style=\"color:#8a9197\">&nbsp;\u5b66\u9662</span></div><div class=\"footer\">\u6570\u636e\u6765\u6e90\uff1a", caption, "</div></div></body></html>")
  # 渲染为 PNG：HTML/PDF 用唯一临时文件名，由 html_to_png 内部清理，不碰用户文件
  html_file <- tempfile(pattern = "rstata_border_", fileext = ".html")
  pdf_file <- tempfile(pattern = "rstata_border_", fileext = ".pdf")
  dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)
  out_file <- if (grepl("^(/|[A-Za-z]:)", output_file)) output_file else file.path(output_dir, output_file)
  html_to_png(htmlstr, html_file, pdf_file, out_file,
              paperWidth = 16, paperHeight = 12)

  # 添加水印
  if (addwm == T) {
    rstatatools::addrswm(out_file)
  }
  invisible(out_file)
}
