#' @title 创建白底风格的推文标题图
#' @description 以用户提供的图片为主体，生成带 RStata 学院标识、短书二维码和标题文字的
#'   白底标题图，常用于微信公众号推文和数据资料封面。版式资源全部来自包内。
#' @param img 图片路径，或 http(s) 图片地址；为网址时会先下载到当前工作目录。
#'   默认使用包内自带的示例图。
#' @param title 右侧显示的推文标题。
#' @param output_file 输出 PNG 文件名，默认为 `titlepic_<原文件名>`。
#' @param addwm 逻辑值，是否添加 RStata 水印，默认 `FALSE`。
#' @param output_dir 输出目录，默认当前工作目录；目录不存在时自动创建。
#' @details 函数会先裁掉图片边缘空白，并读取左下角像素颜色作为内容区背景色，
#'   再以 HTML 版式渲染。二维码与霞鹜文楷字体以内联 base64 形式嵌入 HTML，
#'   无需联网，也不依赖 `servr` 本地服务器。
#' @return 不可见地返回输出文件路径（`output_file`）。
#' @examples
#' \dontrun{
#' img <- system.file("assets", "20230421232743.png", package = "rstatacreator")
#' create_titlepic(img, title = "数字经济与城市创新")
#' }
#' @seealso [create_titlepic_dark()]、`add_picborder()`、`extract_edge_colors()`
#' @importFrom utils download.file
#' @importFrom rstatatools addrswm
#' @importFrom knitr plot_crop
#' @import magick
#' @export
create_titlepic <- function(img = system.file("assets", "20230421232743.png", package = "rstatacreator"), title = "\u63a8\u6587\u6807\u9898", output_file = paste0("titlepic_", basename(img)), addwm = F, output_dir = ".") {
  output_dir <- path.expand(output_dir)
  # 输入图片：网址下载到临时文件，本地路径直接使用，不再复制到工作目录
  if (!grepl("^https?://", img)) img <- path.expand(img)
  if (grepl("^https?://", img)) {
    img_url <- img
    img <- tempfile(pattern = "rstata_input_", fileext = ".png")
    download.file(img_url, img, quiet = TRUE)
    on.exit(try(file.remove(img), silent = TRUE), add = TRUE)
  }
  # 创建 crop 临时文件：唯一文件名，避免覆盖或误删用户已有文件
  cropped <- tempfile(pattern = "rstata_cropped_", fileext = ".png")
  on.exit(try(file.remove(cropped), silent = TRUE), add = TRUE)
  file.copy(img, cropped, overwrite = TRUE)
  knitr::plot_crop(cropped)
  extract_edge_colors(img) -> colorlist
  qr_path <- system.file("assets", "duanshu_qr.png", package = "rstatacreator")
  htmlstr <- paste0("<!DOCTYPE html><html lang=\"zh-CN\"><head><meta charset=\"UTF-8\"><meta name=\"viewport\"content=\"width=device-width, initial-scale=1.0\"><title>\u793a\u4f8b\u9875\u9762</title><style>.container{width:fit-content;margin:0 auto;padding:10px;border:0px solid#fff;font-family: LXGWWenKai;}.content{display:flex;width:fit-content;margin:0 auto;padding:10px;border:4px solid#DCDCDC;min-height:500px;height:500px;background-color:", substr(colorlist$bottom_left, 1, 7), ";}.left{flex:2.35;margin:10px;position:relative}.left::after{content:'';position:absolute;top:0;right:-20px;width:4px;height:100%;background-color:#DCDCDC}.left img{width:auto;height:480px;aspect-ratio:attr(width)/attr(height);display:block;margin:0 auto}.right{flex:1;display:flex;flex-direction:column;width:225px;max-width:225px}.right-top{text-align:right;font-size:18px;margin-bottom:10px;margin-left:30px;margin-top:10px;margin-right:10px;color:#585858;height:30px;}.right-middle{font-size:30px;margin-bottom:5px;text-align:right;margin-left:20px;margin-right:10px;margin-top:160px}.right-bottom img{width:180px;height:auto;display:block;margin-left:auto;margin-right:0px}.right-bottom-text{text-align:right;font-size:18px;margin-top:10px;margin-right:10px;margin-bottom:10px}.dotted-line{width:100%;border-bottom:6px dotted#DCDCDC;margin-top:30px}</style></head><body><div class=\"container\"><!--\u5185\u5bb9\u533a\u57df--><div class=\"content\"><div class=\"left\"><img class=\"image\"src=\"", cropped, "\"/></div><div class=\"right\"><div class=\"right-top\">", title, "</div><div class=\"right-middle\"><span style=\"color:#f05c3b\">R</span><span style=\"color:#fed439\">S</span><span style=\"color:#fd7446\">ta</span><span style=\"color:#71d0f5\">ta</span><span style=\"color:#8a9197\">&nbsp;\u5b66\u9662</span></div><div class=\"right-bottom\"><img class=\"imageqr\"src=\"", qr_path, "\"/><div class=\"right-bottom-text\"style=\"color:#f05c3b\">\U0001f446\u626b\u7801\u8fdb\u5165<br>RStata\u5b66\u9662\uff5e</div></div></div></div><!--\u70b9\u72b6\u865a\u7ebf--><div class=\"dotted-line\"></div></div></body></html>")
  # HTML/PDF 用唯一临时文件名，由 html_to_png 内部清理
  html_file <- tempfile(pattern = "rstata_titlepic_", fileext = ".html")
  pdf_file <- tempfile(pattern = "rstata_titlepic_", fileext = ".pdf")
  dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)
  out_file <- if (grepl("^(/|[A-Za-z]:)", output_file)) output_file else file.path(output_dir, output_file)
  html_to_png(htmlstr, html_file, pdf_file, out_file)

  # 添加水印
  if (addwm == T) {
    rstatatools::addrswm(out_file)
  }
  invisible(out_file)
}
