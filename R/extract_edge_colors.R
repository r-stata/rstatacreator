#' @title 提取图片四角边缘颜色
#' @description 读取图片左上、右上、左下、右下四个角的像素颜色，
#'   供标题图版式自动匹配图片主色调。
#' @param image_path 图片路径。
#' @param edge_width 取样边缘区域的宽高（像素），默认 1。
#' @details 取样区域由 `magick::geometry_area()` 定义，返回的是区域左上角像素颜色。
#' @return 一个包含 `top_left`、`top_right`、`bottom_left`、`bottom_right`
#'   四个颜色值的列表，每个元素为 R 颜色字符串。
#' @examples
#' \dontrun{
#' img <- system.file("assets", "20230421232743.png", package = "rstatacreator")
#' extract_edge_colors(img)
#' }
#' @seealso [create_titlepic()]、[create_titlepic_dark()]
#' @import magick
#' @importFrom grDevices as.raster
#' @export
extract_edge_colors <- function(image_path, edge_width = 1) {
  # 读取图片
  img <- image_read(image_path)

  # 获取图片的宽度和高度
  info <- image_info(img)
  width <- info$width
  height <- info$height

  # 提取左上角的颜色
  top_left <- image_crop(img, geometry_area(edge_width, edge_width, 0, 0))
  top_left_color <- as.raster(top_left)[1, 1]  # \u83b7\u53d6\u7b2c\u4e00\u4e2a\u50cf\u7d20\u7684\u989c\u8272

  # 提取右上角的颜色
  top_right <- image_crop(img, geometry_area(edge_width, edge_width, width - edge_width, 0))
  top_right_color <- as.raster(top_right)[1, 1]

  # 提取左下角的颜色
  bottom_left <- image_crop(img, geometry_area(edge_width, edge_width, 0, height - edge_width))
  bottom_left_color <- as.raster(bottom_left)[1, 1]

  # 提取右下角的颜色
  bottom_right <- image_crop(img, geometry_area(edge_width, edge_width, width - edge_width, height - edge_width))
  bottom_right_color <- as.raster(bottom_right)[1, 1]

  # 将颜色组成列表
  edge_colors <- list(
    top_left = top_left_color,
    top_right = top_right_color,
    bottom_left = bottom_left_color,
    bottom_right = bottom_right_color
  )

  return(edge_colors)
}
