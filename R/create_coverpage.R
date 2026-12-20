#' @title 创建 RStata 推文封面图
#' @description 一次生成两种比例的封面：微信公众号用 2.35:1，短书平台用 16:9。
#'   图片会被排成网格，并以第一张图作为模糊背景层。
#' @param img 图片路径字符向量，最多 3 张；超过 3 张会报错。
#' @param title 封面主标题，仅在传入 1 张图片时显示。
#' @param subtitle 封面副标题，仅在传入 1 张图片时显示。
#' @param background 背景图路径，默认取 `img[1]`；用于生成模糊背景层。
#' @param addwm 逻辑值，是否添加 RStata 水印，默认 `FALSE`。
#' @param output_file 输出 PNG 基本名，函数自动加上 `wechat_` 与 `duanshu_` 前缀。
#' @param output_dir 输出目录，默认当前工作目录；目录不存在时自动创建。
#' @details 字体与图片在渲染前统一转为 base64 data URI，无需联网或本地服务器。
#'   生成的两张 PNG 直接写入 `output_dir`。
#' @return 不可见地返回 `NULL`；主要副作用是生成两张封面 PNG。
#' @examples
#' \dontrun{
#' img <- system.file("assets", "20230421232743.png", package = "rstatacreator")
#' create_coverpage(img, title = "数字经济", subtitle = "城市创新网络")
#' }
#' @seealso [create_titlepic()]、[create_titlepic_dark()]
#' @importFrom rstatatools addrswm
#' @import magick
#' @export
create_coverpage <- function(img = NULL, title = NULL,
                             subtitle = NULL, background = img[1],
                             addwm = F,
                             output_file = "title.png",
                             output_dir = "."){
  stopifnot(length(img) <= 3)
  classtab <- c("one", "two", "three")
  output_dir <- path.expand(output_dir)

  # 输入图片：网址下载到临时文件，本地路径直接使用，不再复制到工作目录
  first_img <- img[1]
  img <- vapply(img, function(f) {
    if (grepl("^https?://", f)) {
      tf <- tempfile(pattern = "rstata_input_", fileext = ".png")
      download.file(f, tf, quiet = TRUE)
      tf
    } else {
      path.expand(f)
    }
  }, character(1))
  if (identical(background, first_img)) background <- img[1]
  if (!grepl("^https?://", background)) background <- path.expand(background)
  if (grepl("^https?://", background)) {
    bg_url <- background
    background <- tempfile(pattern = "rstata_bg_", fileext = ".png")
    download.file(bg_url, background, quiet = TRUE)
  }

  text <- ifelse(length(img) == 1, paste0("<div class=\"text\"><h1>", title, "</h1><p>", subtitle, "</p></div>"), "")
  imgtext <- paste0(paste0("<div class=\"image-wrapper\"><img src=\"", img, "\"></div>"), collapse = "")
  for (c in c("wechat", "duanshu")) {
    classtab2 <- c("wechat" = 2.35, "duanshu" = 1.7778)
    htmlstr <- paste0("<!DOCTYPE html><html lang=\"zh-CN\"><head><meta charset=\"UTF-8\"><meta name=\"viewport\"content=\"width=device-width, initial-scale=1.0\"><style>@media print{.text {flex: 1;text-align: center;padding-right: 20px;justify-content: center;align-items: center;color: #f0f0f0;filter: drop-shadow(1px 1px 1px rgba(0,0,0,0.8));text-shadow: 1px 1px 1px rgba(0,0,0,0.8);}}*{margin:0;padding:0;box-sizing:border-box}body{padding:20px;background:#ffffff;background-color: transparent !important;font-family:LXGWWenKai}.container{width:100%;max-width:800px;margin:20px auto;background:#fff;overflow:hidden}.aspect-ratio-box{position:relative;width:100%;padding-top:calc(100%/", classtab2[c], ");overflow:hidden}.backdrop-layer{position:absolute;top:0;left:0;width:100%;height:100%;z-index:1;display:grid;gap:10px;padding:10px}.backdrop-image{position:absolute;top:-50px;left:-50px;right:-50px;bottom:-50px;background-size:cover;background-position:center;filter:blur(30px)brightness(0.9);z-index:1}.image-grid{position:absolute;top:0;left:0;width:100%;height:100%;padding:10px;display:grid;gap:10px;z-index:2}.image-wrapper{width:100%;height:100%;display:flex;justify-content:center;align-items:center;background:rgba(255,255,255,0.1);border-radius:4px;overflow:hidden}.image-wrapper img{max-width:100%;max-height:100%;object-fit:contain;transition:transform 0.3s ease}.image-grid.one{display: grid;grid-template-columns:1fr 1fr;gap:10px;align-items:center;}.image-grid.two{grid-template-columns:1fr 1fr}.image-grid.three{grid-template-columns:repeat(3,1fr)}.image-grid.four{grid-template-columns:repeat(2,1fr);grid-template-rows:repeat(2,1fr)}.image-grid.five{grid-template-columns:repeat(3,1fr);grid-template-rows:repeat(2,1fr)}.image-grid.five.image-wrapper:first-child{grid-column:span 2;grid-row:span 2}.image-grid.six{grid-template-columns:repeat(3,1fr);grid-template-rows:repeat(2,1fr)}.text{flex:1;text-align:center;padding-right:20px;justify-content:center;align-items:center;color:#f0f0f0;text-shadow: -1px -1px 1px rgba(0,0,0,0),1px 1px 1px rgba(0,0,0,0.8)!important}</style></head><body><div class=\"container\"><div class=\"aspect-ratio-box\"><div class=\"backdrop-layer\"><div class=\"backdrop-image\"style=\"background-image: url('", background, "');\"></div></div><div class=\"image-grid ", classtab[length(img)], "\">", text,  imgtext, "</div></div></div></body></html>")

    # 渲染为 PNG：HTML/PDF 用唯一临时文件名，由 html_to_png 内部清理
    dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)
    name <- paste0(c, "_", output_file)
    out_file <- if (grepl("^(/|[A-Za-z]:)", name)) name else file.path(output_dir, name)
    html_to_png(htmlstr,
                tempfile(pattern = paste0(c, "_rstata_cover_"), fileext = ".html"),
                tempfile(pattern = paste0(c, "_rstata_cover_"), fileext = ".pdf"),
                out_file,
                paperWidth = 23.5, paperHeight = 10)

    # 添加水印
    if (addwm == T) {
      rstatatools::addrswm(out_file)
    }
  }
}
