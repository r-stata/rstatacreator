#' @title 批量生成数据资料预览图
#' @description 读取文件夹中的 `readme.txt`（YAML 格式），据此批量生成封面图、
#'   标题图和数据预览图，并写入版权标记。
#' @param dir 数据资料文件夹路径，需包含 `readme.txt`。
#' @param addwm 逻辑值，是否为预览图添加 RStata 水印，默认 `FALSE`。
#' @param decimal_places 数据预览表中数值保留的小数位数，默认 0。
#' @details 生成结果直接写入 `<dir>/Preview/`，不经过复制；已存在的文件会被跳过。
#'   输入图片也直接在原路径读取，不会复制到工作目录。
#'   数据文件支持 `.dta`、`.xlsx`/`.xls`、`.csv`、`.rds`、`.parquet`；大体积 `.dta` 会通过
#'   Python 读取，`.parquet` 优先使用 `arrow` 读取，未安装 `arrow` 时回退到
#'   Python 的 `pandas`/`pyarrow`。`readme.txt` 的 `scheme` 字段决定使用白底还是暗色标题图。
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
  dir <- path.expand(dir)
  stopifnot(file.exists(paste0(dir, "/readme.txt")))
  yaml::read_yaml(paste0(dir, "/readme.txt")) -> lst

  # 添加水印
  if (addwm == T & !file.exists(paste0(dir, "/test.txt"))) {
    lapply(fs::dir_ls(dir, regexp = "png", recurse = T), rstatatools::addrswm, mode = lst$scheme) -> tempres
    writeLines("\u6c34\u5370\u5df2\u6dfb\u52a0\uff01", paste0(dir, "/test.txt"))
  }

  # 目标文件夹：图片直接生成在这里，不再先生成到工作目录再复制
  preview_dir <- file.path(dir, "Preview")
  dir.create(preview_dir, showWarnings = FALSE, recursive = TRUE)

  # 创建封面图
  if (!file.exists(file.path(preview_dir, "duanshu_title.png"))) {
    create_coverpage(img = file.path(dir, lst$coverpic),
                     title = lst$title,
                     subtitle = lst$subtitle,
                     output_file = "title.png",
                     output_dir = preview_dir)
  }

  # 创建标题图
  if (!file.exists(file.path(preview_dir, "titlepic.png"))) {
    if (lst$scheme == "light") {
      create_titlepic(img = file.path(dir, lst$titlepic), title = lst$fulltitle,
                      output_file = "titlepic.png", output_dir = preview_dir)
    }
    if (lst$scheme == "dark") {
      create_titlepic_dark(img = file.path(dir, lst$titlepic), title = lst$fulltitle,
                           output_file = "titlepic.png", output_dir = preview_dir)
    }
  }

  # 创建数据预览图
  for(datapath in lst$`data-preview`) {
    out_name <- paste0("\u6570\u636e\u9884\u89c8_", tools::file_path_sans_ext(basename(datapath)), ".png")
    if (!file.exists(file.path(preview_dir, out_name))) {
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
      if (tolower(tools::file_ext(datapath)) == "parquet") {
        read_parquet_preview(paste0(dir, "/", datapath)) -> mydata
      }
      create_tablepre(mydata, title = tools::file_path_sans_ext(basename(datapath)),
                      data_source = lst$`data-source`, decimal_places = decimal_places,
                      output_file = out_name, output_dir = preview_dir, addwm = T)
    }
  }

  # 添加 RStata 标记
  create_trade_marker(dir)
}

# 读取 parquet 文件供预览使用：优先 arrow，未安装时回退到 reticulate 调用 pandas
read_parquet_preview <- function(path) {
  if (requireNamespace("arrow", quietly = TRUE)) {
    arrow::read_parquet(path, as_data_frame = TRUE) -> mydata
  } else {
    reticulate::py_run_string(paste0("import pandas as pd
data = pd.read_parquet('", path, "')
for _c in data.columns:
    dt = data[_c].dtype
    if pd.api.types.is_datetime64_any_dtype(dt):
        data[_c] = data[_c].dt.strftime('%Y-%m-%d').fillna('').astype('object')
    elif not pd.api.types.is_numeric_dtype(dt):
        data[_c] = data[_c].astype('object')
")) -> py
    dplyr::as_tibble(py$data) -> mydata
  }

  # 预览表按列绘制直方图/词云，列表型列先拼接为字符，避免字符串清洗报错
  list_cols <- names(mydata)[vapply(mydata, is.list, logical(1))]
  for (v in list_cols) {
    mydata[[v]] <- vapply(mydata[[v]], function(x) paste0(x, collapse = ", "), character(1))
  }
  # integer64 转为普通数值型，避免 round() 无对应方法
  if (requireNamespace("bit64", quietly = TRUE)) {
    int64_cols <- names(mydata)[vapply(mydata, inherits, logical(1), "integer64")]
    for (v in int64_cols) {
      mydata[[v]] <- as.numeric(mydata[[v]])
    }
  }
  dplyr::as_tibble(mydata)
}
