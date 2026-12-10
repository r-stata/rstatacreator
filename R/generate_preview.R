#' @title 批量生成数据资料预览图
#' @description 读取文件夹中的 `readme.txt`（YAML 格式），据此批量生成封面图、
#'   标题图和数据预览图，并写入版权标记。
#' @param dir 数据资料文件夹路径，需包含 `readme.txt`。
#' @param addwm 逻辑值，是否为预览图添加 RStata 水印，默认 `FALSE`。
#' @param decimal_places 数据预览表中数值保留的小数位数，默认 0。
#' @details 生成结果保存在 `<dir>/Preview/` 中，已存在的文件会被跳过。
#'   数据文件支持 `.dta`、`.xlsx`/`.xls`、`.csv`、`.rds`；大体积 `.dta` 会通过
#'   Python 读取。`readme.txt` 的 `scheme` 字段决定使用白底还是暗色标题图。
#' @return 不可见地返回 `NULL`；副作用是在 `Preview` 子目录写入多张 PNG。
#' @examples
#' \dontrun{
#' generate_preview("path/to/datafolder")
#' }
#' @seealso [create_readme()]、[create_coverpage()]、[create_tablepre()]、`create_trade_marker()`
#' @importFrom haven read_dta
#' @importFrom readxl read_excel
#' @importFrom readr read_csv
#' @importFrom readr read_rds
#' @importFrom tools file_ext
#' @importFrom tools file_path_sans_ext
#' @importFrom rstatatools addrswm
#' @importFrom reticulate py_run_string
#' @importFrom dplyr as_tibble
#' @export
generate_preview <- function(dir, addwm = F, decimal_places = 0) {
  stopifnot(file.exists(paste0(dir, "/readme.txt")))
  yaml::read_yaml(paste0(dir, "/readme.txt")) -> lst

  # 添加水印
  if (addwm == T & !file.exists(paste0(dir, "/test.txt"))) {
    lapply(fs::dir_ls(dir, regexp = "png", recurse = T), rstatatools::addrswm, mode = lst$scheme) -> tempres
    writeLines("\u6c34\u5370\u5df2\u6dfb\u52a0\uff01", paste0(dir, "/test.txt"))
  }

  # 创建文件夹保存
  dir.create(paste0(dir, "/Preview"), showWarnings = FALSE, recursive = TRUE)

  # 创建封面图
  if (!file.exists(paste0(dir, "/Preview/duanshu_title.png"))) {
    create_coverpage(img = paste0(dir, "/", lst$coverpic),
                     title = lst$title,
                     subtitle = lst$subtitle)

    # 拷贝到目标文件夹
    file.copy("wechat_title.png", paste0(dir, "/Preview/wechat_title.png"), overwrite = T)
    file.copy("duanshu_title.png", paste0(dir, "/Preview/duanshu_title.png"), overwrite = T)
  }

  # 创建标题图
  if(!file.exists(paste0(dir, "/Preview/titlepic.png"))) {
    if (lst$scheme == "light") {
      create_titlepic(img = paste0(dir, "/", lst$titlepic), title = lst$fulltitle)
    }
    if (lst$scheme == "dark") {
      create_titlepic_dark(img = paste0(dir, "/", lst$titlepic), title = lst$fulltitle)
    }

    file.copy(paste0("titlepic_", basename(lst$titlepic)), paste0(dir, "/Preview/titlepic.png"), overwrite = T)
  }

  # 创建数据预览图
  for(datapath in lst$`data-preview`) {
    if (!file.exists(paste0(dir, "/Preview/\u6570\u636e\u9884\u89c8_", tools::file_path_sans_ext(basename(datapath)), ".png"))) {
      if (tools::file_ext(datapath) == "dta") {
        if (file.size(paste0(dir, "/", datapath)) <= 1024000000) {
          haven::read_dta(paste0(dir, "/", datapath)) -> mydata
        }
        if (file.size(paste0(dir, "/", datapath)) > 1024000000) {
          reticulate::py_run_string(paste0("import pandas as pd
data = pd.read_stata('", paste0(dir, "/", datapath), "')
for _c in data.columns:
    dt = data[_c].dtype
    if pd.api.types.is_datetime64_any_dtype(dt):
        data[_c] = data[_c].dt.strftime('%Y-%m-%d').fillna('').astype('object')
    elif not pd.api.types.is_numeric_dtype(dt):
        data[_c] = data[_c].astype('object')
")) -> py
          as_tibble(py$data) -> mydata
        }
      }
      if (tools::file_ext(datapath) %in% c("xlsx", "xls")) {
        readxl::read_excel(paste0(dir, "/", datapath)) -> mydata
      }
      if (tools::file_ext(datapath) == "csv") {
        readr::read_csv(paste0(dir, "/", datapath)) -> mydata
      }
      if (tools::file_ext(datapath) == "rds") {
        readr::read_rds(paste0(dir, "/", datapath)) -> mydata
      }
      create_tablepre(mydata, title = tools::file_path_sans_ext(basename(datapath)),
                      data_source = lst$`data-source`, decimal_places = decimal_places,
                      output_file = paste0(tools::file_path_sans_ext(basename(datapath)), ".png"), addwm = T)
      file.copy(paste0(tools::file_path_sans_ext(basename(datapath)), ".png"), paste0(dir, "/Preview/\u6570\u636e\u9884\u89c8_", tools::file_path_sans_ext(basename(datapath)), ".png"), overwrite = T)
    }
  }

  # 添加 RStata 标记
  create_trade_marker(dir)
}
