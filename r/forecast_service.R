suppressPackageStartupMessages({
  library(jsonlite)
  library(readxl)
  library(dplyr)
  library(lubridate)
  library(zoo)
  library(tidyr)
  library(forecast)
})

args <- commandArgs(trailingOnly = TRUE)
mode <- args[[1]]
input_path <- args[[2]]

if (length(args) >= 6) {
  original_name <- args[[3]]
  forecast_days_arg <- args[[4]]
  adjustments_json <- args[[5]]
  output_path <- args[[6]]
} else if (length(args) == 5) {
  original_name <- ""
  forecast_days_arg <- args[[3]]
  adjustments_json <- args[[4]]
  output_path <- args[[5]]
} else {
  stop("Invalid arguments passed to forecast_service.R")
}

target_col <- "Order Sales(Amazon SC)"
selected_spec <- list(
  model = "ets",
  label = "ets_AAA",
  ets_model = "AAA",
  damped = FALSE,
  use_boxcox = FALSE
)

write_result <- function(payload, status = 0) {
  writeLines(
    jsonlite::toJSON(payload, auto_unbox = TRUE, pretty = TRUE, null = "null", na = "null"),
    con = output_path
  )
  quit(save = "no", status = status)
}

fail <- function(summary, details, error_type = "validation_error", status = 1) {
  write_result(
    list(
      ok = FALSE,
      errorType = error_type,
      summary = summary,
      details = as.list(details)
    ),
    status = status
  )
}

get_excel_extensions <- function() {
  c("xlsx", "xls")
}

get_extension <- function(file_name) {
  tolower(tools::file_ext(file_name))
}

validate_extension <- function(file_path, original_name = "") {
  ext <- get_extension(original_name)
  if (ext == "") {
    ext <- get_extension(file_path)
  }
  if (!ext %in% c(get_excel_extensions(), "csv")) {
    fail(
      "輸入的檔案不合規範",
      c("僅支援 .xlsx、.xls、.csv"),
      error_type = "invalid_file_type"
    )
  }
  ext
}

read_input_raw <- function(file_path, original_name = "") {
  ext <- validate_extension(file_path, original_name)
  if (ext %in% get_excel_extensions()) {
    readxl::read_excel(file_path, sheet = 1, col_names = TRUE, .name_repair = "minimal")
  } else {
    read.csv(file_path, check.names = FALSE, stringsAsFactors = FALSE)
  }
}

format_cell_ref <- function(col_name, row_index) {
  paste0("欄位「", col_name, "」第 ", row_index, " 列")
}

prepare_data_strict <- function(file_path, original_name = "") {
  raw_df <- read_input_raw(file_path, original_name)
  names(raw_df) <- trimws(names(raw_df))

  required_cols <- c("Date", target_col)
  missing_cols <- setdiff(required_cols, names(raw_df))
  if (length(missing_cols) > 0) {
    fail(
      "欄位名稱錯誤",
      c(
        paste0("缺少欄位：", paste(missing_cols, collapse = "、")),
        paste0("欄位名稱應為：", paste(required_cols, collapse = "、"))
      ),
      error_type = "missing_columns"
    )
  }

  raw_preview <- raw_df %>% head(5)
  raw_date <- raw_df[["Date"]]
  raw_value <- raw_df[[target_col]]

  date_values <- tryCatch(as.Date(raw_date), error = function(e) rep(as.Date(NA), length(raw_date)))
  bad_date_idx <- which(is.na(date_values) & !is.na(raw_date) & trimws(as.character(raw_date)) != "")
  if (length(bad_date_idx) > 0) {
    idx <- bad_date_idx[[1]]
    fail(
      "日期格式錯誤",
      c(
        paste0(format_cell_ref("Date", idx + 1), " 格式錯誤，值為：", as.character(raw_date[[idx]])),
        "日期欄位應可被 R 的 as.Date() 正確解析"
      ),
      error_type = "invalid_date"
    )
  }

  numeric_values <- suppressWarnings(as.numeric(raw_value))
  bad_numeric_idx <- which(is.na(numeric_values) & !is.na(raw_value) & trimws(as.character(raw_value)) != "")
  if (length(bad_numeric_idx) > 0) {
    idx <- bad_numeric_idx[[1]]
    fail(
      "數值格式錯誤",
      c(
        paste0(format_cell_ref(target_col, idx + 1), " 不是數字，值為：", as.character(raw_value[[idx]])),
        paste0("欄位「", target_col, "」必須為數字")
      ),
      error_type = "invalid_numeric"
    )
  }

  cleaned_df <- tibble(
    Date = date_values,
    value = numeric_values
  ) %>%
    filter(!is.na(Date)) %>%
    arrange(Date) %>%
    complete(Date = seq(min(Date), max(Date), by = "day")) %>%
    arrange(Date) %>%
    mutate(value = zoo::na.approx(value, x = Date, na.rm = FALSE, rule = 2))

  if (nrow(cleaned_df) < 30) {
    fail(
      "資料筆數不足",
      c("至少需要 30 筆以上有效日期資料才能建立預測"),
      error_type = "insufficient_data"
    )
  }

  list(
    raw_df = raw_df,
    preview = raw_preview,
    cleaned_df = cleaned_df
  )
}

safe_forecast <- function(expr, h) {
  out <- tryCatch(expr, error = function(e) rep(NA_real_, h))
  if (length(out) != h || anyNA(out) || any(!is.finite(out))) {
    fail(
      "預測計算失敗",
      c("模型無法產生完整預測結果，請檢查輸入資料"),
      error_type = "forecast_error"
    )
  }
  pmax(as.numeric(out), 0)
}

ets_forecast <- function(train_df, future_dates, model = "AAA", damped = FALSE, use_boxcox = FALSE) {
  h <- length(future_dates)
  y_ts <- ts(train_df$value, frequency = 7)
  lambda <- if (use_boxcox) 0 else NULL
  fit <- forecast::ets(
    y_ts,
    model = model,
    damped = damped,
    lambda = lambda,
    biasadj = FALSE
  )
  as.numeric(forecast::forecast(fit, h = h)$mean)
}

apply_adjustments <- function(forecast_df, adjustments) {
  if (length(adjustments) == 0) {
    return(forecast_df)
  }

  used_adjustments <- list()
  for (i in seq_along(adjustments)) {
    adj <- adjustments[[i]]
    start_date_value <- trimws(as.character(adj$startDate %||% adj$start_date %||% ""))
    end_date_value <- trimws(as.character(adj$endDate %||% adj$end_date %||% ""))
    multiplier_raw <- trimws(as.character(adj$multiplier %||% ""))

    if (start_date_value == "" && end_date_value == "" && multiplier_raw == "") {
      next
    }

    if (start_date_value == "" || end_date_value == "" || multiplier_raw == "") {
      fail(
        paste0("第 ", i, " 組特殊調整未填完整"),
        c(paste0("第 ", i, " 組需同時輸入開始日、結束日與乘數")),
        error_type = "invalid_adjustment"
      )
    }

    start_date <- as.Date(start_date_value)
    if (is.na(start_date)) {
      fail(
        paste0("第 ", i, " 組開始日格式錯誤"),
        c(paste0("開始日值為：", start_date_value)),
        error_type = "invalid_adjustment"
      )
    }

    end_date <- as.Date(end_date_value)
    if (is.na(end_date)) {
      fail(
        paste0("第 ", i, " 組結束日格式錯誤"),
        c(paste0("結束日值為：", end_date_value)),
        error_type = "invalid_adjustment"
      )
    }

    if (end_date < start_date) {
      fail(
        paste0("第 ", i, " 組日期區間錯誤"),
        c(
          paste0("開始日：", as.character(start_date)),
          paste0("結束日：", as.character(end_date)),
          "結束日不得早於開始日"
        ),
        error_type = "invalid_adjustment"
      )
    }

    multiplier <- suppressWarnings(as.numeric(multiplier_raw))
    if (is.na(multiplier)) {
      fail(
        paste0("第 ", i, " 組乘數不是數字"),
        c(paste0("乘數值為：", multiplier_raw)),
        error_type = "invalid_adjustment"
      )
    }

    if (multiplier == 0) {
      fail(
        paste0("第 ", i, " 組乘數不得為 0"),
        c("請輸入大於 0 或小於 0 的非零數值"),
        error_type = "invalid_adjustment"
      )
    }

    hit_idx <- which(forecast_df$Date >= start_date & forecast_df$Date <= end_date)
    if (length(hit_idx) == 0) {
      fail(
        paste0("第 ", i, " 組調整區間不在預測區間內"),
        c(
          paste0("調整區間：", as.character(start_date), " 到 ", as.character(end_date)),
          paste0("目前預測區間：", as.character(min(forecast_df$Date)), " 到 ", as.character(max(forecast_df$Date)))
        ),
        error_type = "invalid_adjustment"
      )
    }

    forecast_df$forecast[hit_idx] <- round(forecast_df$forecast[hit_idx] * multiplier, 2)
    used_adjustments[[length(used_adjustments) + 1]] <- list(
      startDate = as.character(start_date),
      endDate = as.character(end_date),
      multiplier = multiplier
    )
  }

  attr(forecast_df, "used_adjustments") <- used_adjustments
  forecast_df
}

`%||%` <- function(x, y) {
  if (is.null(x)) y else x
}

forecast_days <- suppressWarnings(as.integer(forecast_days_arg))
adjustments <- tryCatch(jsonlite::fromJSON(adjustments_json, simplifyVector = FALSE), error = function(e) list())

prepared <- prepare_data_strict(input_path, original_name)
preview_records <- jsonlite::toJSON(prepared$preview, dataframe = "rows", auto_unbox = TRUE, na = "null")
preview_records <- jsonlite::fromJSON(preview_records, simplifyVector = FALSE)

if (mode == "preview") {
  write_result(
    list(
      ok = TRUE,
      summary = "檔案檢查通過",
      fileInfo = list(
        firstSheetOnly = TRUE,
        acceptedFormats = c(".xlsx", ".xls", ".csv")
      ),
      previewColumns = names(prepared$raw_df),
      previewRows = preview_records,
      dataRange = list(
        start = as.character(min(prepared$cleaned_df$Date)),
        end = as.character(max(prepared$cleaned_df$Date)),
        rowCount = nrow(prepared$cleaned_df)
      )
    )
  )
}

if (is.na(forecast_days) || forecast_days <= 0) {
  fail(
    "預測天數錯誤",
    c("預測天數必須為大於 0 的整數"),
    error_type = "invalid_forecast_days"
  )
}

last_date <- max(prepared$cleaned_df$Date)
future_dates <- seq(last_date + days(1), by = "day", length.out = forecast_days)

base_forecast <- safe_forecast(
  ets_forecast(
    train_df = prepared$cleaned_df,
    future_dates = future_dates,
    model = selected_spec$ets_model,
    damped = selected_spec$damped,
    use_boxcox = selected_spec$use_boxcox
  ),
  forecast_days
)

forecast_df <- tibble(
  Date = future_dates,
  forecast = round(base_forecast, 2)
)

forecast_df <- apply_adjustments(forecast_df, adjustments)
used_adjustments <- attr(forecast_df, "used_adjustments") %||% list()

download_csv <- paste(
  paste(c("Date", "Forecast"), collapse = ","),
  paste(paste(as.character(forecast_df$Date), forecast_df$forecast, sep = ","), collapse = "\n"),
  sep = "\n"
)

write_result(
  list(
    ok = TRUE,
    summary = "預測完成",
    modelInfo = list(
      model = selected_spec$model,
      label = selected_spec$label,
      logic = "沿用既有 R 邏輯：trim 欄位名 -> Date/as.numeric -> 補齊日頻 -> na.approx -> ETS AAA"
    ),
    previewColumns = names(prepared$raw_df),
    previewRows = preview_records,
    forecastRows = lapply(seq_len(nrow(forecast_df)), function(i) {
      list(
        Date = as.character(forecast_df$Date[[i]]),
        Forecast = forecast_df$forecast[[i]]
      )
    }),
    adjustmentsApplied = used_adjustments,
    download = list(
      fileName = "sales_forecast.csv",
      csv = download_csv
    )
  )
)
