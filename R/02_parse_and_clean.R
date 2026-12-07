# ============================================================================
# R/02_parse_and_clean.R
# Парсинг, стандартизация и очистка сырых OSINT-данных (v3.1)
# ============================================================================

#' @importFrom dplyr filter mutate bind_rows distinct count summarise
#'   arrange group_by n n_distinct first case_when if_else coalesce
#' @importFrom tibble tibble
#' @importFrom purrr map_dfr
#' @importFrom stringr str_replace_all str_squish str_trunc str_extract
#'   str_detect str_length str_to_lower str_trim
#' @importFrom lubridate parse_date_time
#' @importFrom fs dir_ls path
#' @importFrom readr write_rds write_csv
#' @importFrom digest digest
#' @importFrom cli cli_h1 cli_h2 cli_alert_info cli_alert_warning
#'   cli_alert_success cli_abort
#' @keywords internal
"_PACKAGE"

# --------------------------------------------------------------------------
# Вспомогательные функции (не экспортируются)
# --------------------------------------------------------------------------

#' Безопасное извлечение колонки с приведением типа
#' @noRd
safe_col <- function(df, col_name, type = "character") {
  if (col_name %in% names(df)) {
    switch(type,
           "character" = as.character(df[[col_name]]),
           "Date"      = as.Date(df[[col_name]]),
           "POSIXct"   = as.POSIXct(df[[col_name]]),
           as.character(df[[col_name]])
    )
  } else {
    switch(type,
           "character" = rep(NA_character_, nrow(df)),
           "Date"      = as.Date(rep(NA_character_, nrow(df))),
           "POSIXct"   = as.POSIXct(rep(NA_character_, nrow(df)))
    )
  }
}

#' Очистка HTML-текста
#' @noRd
clean_text <- function(x) {
  if (is.null(x) || length(x) == 0) return(character(0))
  x |>
    as.character() |>
    stringr::str_replace_all("<[^>]+>", " ") |>
    stringr::str_replace_all("\u00A0", " ") |>
    stringr::str_replace_all("&amp;", "&") |>
    stringr::str_replace_all("&quot;", "\"") |>
    stringr::str_replace_all("&#39;", "'") |>
    stringr::str_squish() |>
    stringr::str_trunc(2000)
}

#' Парсинг дат из различных форматов
#' @noRd
parse_date_robust <- function(x) {
  if (is.null(x) || length(x) == 0) return(as.POSIXct(NA, tz = "UTC"))
  x <- as.character(x)
  x <- stringr::str_trunc(x, 100)
  x <- stringr::str_squish(x)
  n <- length(x)
  result <- as.POSIXct(rep(NA_real_, n), origin = "1970-01-01", tz = "UTC")
  pending <- is.na(result) & !is.na(x) & stringr::str_length(x) > 0
  
  if (any(pending)) {
    iso <- stringr::str_extract(x[pending], "\\d{4}-\\d{2}-\\d{2}")
    parsed <- as.POSIXct(iso, format = "%Y-%m-%d", tz = "UTC")
    idx <- which(pending)
    ok <- !is.na(parsed)
    result[idx[ok]] <- parsed[ok]
    pending[idx[ok]] <- FALSE
  }
  
  if (any(pending)) {
    gdelt <- stringr::str_extract(x[pending], "\\d{8}T\\d{6}Z?")
    parsed <- as.POSIXct(gdelt, format = "%Y%m%dT%H%M%S", tz = "UTC")
    idx <- which(pending)
    ok <- !is.na(parsed)
    result[idx[ok]] <- parsed[ok]
    pending[idx[ok]] <- FALSE
  }
  
  if (any(pending)) {
    rfc <- x[pending]
    cleaned <- stringr::str_replace(rfc, "^[A-Za-z]{3},?\\s+", "")
    cleaned <- stringr::str_replace(cleaned, "\\s+[+-]\\d{4}\\s*$", "")
    cleaned <- stringr::str_replace(cleaned, "\\s+(GMT|UTC|EST|EDT|CST|PST|PDT|CEST|BST)\\s*$", "")
    parsed <- as.POSIXct(stringr::str_squish(cleaned), format = "%d %b %Y %H:%M:%S", tz = "UTC")
    idx <- which(pending)
    ok <- !is.na(parsed)
    result[idx[ok]] <- parsed[ok]
    pending[idx[ok]] <- FALSE
  }
  
  if (any(pending)) {
    parsed <- as.POSIXct(x[pending], format = "%b %d, %Y", tz = "UTC")
    idx <- which(pending)
    ok <- !is.na(parsed)
    result[idx[ok]] <- parsed[ok]
    pending[idx[ok]] <- FALSE
    parsed <- as.POSIXct(x[pending], format = "%B %d, %Y", tz = "UTC")
    idx <- which(pending)
    ok <- !is.na(parsed)
    result[idx[ok]] <- parsed[ok]
    pending[idx[ok]] <- FALSE
  }
  
  if (any(pending)) {
    parsed <- as.POSIXct(x[pending], format = "%d/%m/%Y", tz = "UTC")
    idx <- which(pending)
    ok <- !is.na(parsed)
    result[idx[ok]] <- parsed[ok]
    pending[idx[ok]] <- FALSE
  }
  
  if (any(pending)) {
    lub_parsed <- tryCatch({
      lubridate::parse_date_time(
        x[pending],
        orders = c("ymd", "Ymd", "dmy", "mdy", "ymd HMS", "dmy HMS"),
        quiet = TRUE, tz = "UTC"
      )
    }, error = function(e) as.POSIXct(rep(NA, sum(pending)), tz = "UTC"),
    warning = function(w) as.POSIXct(rep(NA, sum(pending)), tz = "UTC"))
    idx <- which(pending)
    ok <- !is.na(lub_parsed)
    result[idx[ok]] <- lub_parsed[ok]
  }
  
  result
}

#' Извлечение даты из URL
#' @noRd
extract_date_from_url <- function(urls) {
  if (is.null(urls) || length(urls) == 0) return(as.POSIXct(NA, tz = "UTC"))
  urls <- as.character(urls)
  d1 <- stringr::str_extract(urls, "\\d{4}[/\\-]\\d{2}[/\\-]\\d{2}")
  r1 <- as.POSIXct(stringr::str_replace_all(d1, "/", "-"), format = "%Y-%m-%d", tz = "UTC")
  d2 <- stringr::str_extract(urls, "\\d{8}")
  r2 <- as.POSIXct(d2, format = "%Y%m%d", tz = "UTC")
  d3 <- stringr::str_extract(urls, "\\d{4}[/\\-]\\d{2}(?![/\\-]\\d)")
  r3 <- as.POSIXct(paste0(stringr::str_replace_all(d3, "/", "-"), "-01"),
                   format = "%Y-%m-%d", tz = "UTC")
  result <- r1
  na_mask <- is.na(result) & !is.na(r2)
  result[na_mask] <- r2[na_mask]
  na_mask <- is.na(result) & !is.na(r3)
  result[na_mask] <- r3[na_mask]
  result
}

#' MD5-хэш заголовка для дедупликации
#' @noRd
title_hash <- function(x) {
  if (is.null(x) || length(x) == 0) return(character(0))
  x |>
    as.character() |>
    stringr::str_to_lower() |>
    stringr::str_squish() |>
    stringr::str_replace_all("[^a-z0-9а-яё ]", "") |>
    vapply(digest::digest, algo = "md5", FUN.VALUE = character(1))
}

#' Эвристическая категоризация источника
#' @noRd
infer_category <- function(raw_source, source_type, query_pattern) {
  n <- length(raw_source)
  category <- rep("mixed", n)
  category[raw_source == "NASA"] <- "space"
  
  rss_mask <- raw_source == "RSS"
  if (any(rss_mask)) {
    st <- tolower(source_type[rss_mask])
    category[rss_mask] <- dplyr::case_when(
      stringr::str_detect(st, "hacker|bleeping|krebs|darkreading|securityweek|therecord|threatpost|cyberscoop") ~ "cyber",
      stringr::str_detect(st, "controlglobal|ics") ~ "ics",
      TRUE ~ "space"
    )
  }
  
  gdelt_mask <- raw_source == "GDELT"
  if (any(gdelt_mask)) {
    qp <- tolower(query_pattern[gdelt_mask])
    category[gdelt_mask] <- dplyr::case_when(
      stringr::str_detect(qp, "cyber|hack|breach") ~ "cyber",
      stringr::str_detect(qp, "jamming|spoofing|interference") ~ "space",
      stringr::str_detect(qp, "supply.chain|counterfeit") ~ "supply_chain",
      TRUE ~ "mixed"
    )
  }
  
  cisa_mask <- raw_source == "CISA"
  if (any(cisa_mask)) {
    st <- tolower(source_type[cisa_mask])
    category[cisa_mask] <- dplyr::case_when(
      stringr::str_detect(st, "ics") ~ "ics",
      stringr::str_detect(st, "kev") ~ "cyber",
      TRUE ~ "mixed"
    )
  }
  
  category
}

#' Логирование количества записей по источникам
#' @noRd
log_source_counts <- function(corpus, stage) {
  counts <- corpus |> dplyr::count(raw_source)
  n_rss   <- if ("RSS"   %in% counts$raw_source) counts$n[counts$raw_source == "RSS"]   else 0
  n_gdelt <- if ("GDELT" %in% counts$raw_source) counts$n[counts$raw_source == "GDELT"] else 0
  n_cisa  <- if ("CISA"  %in% counts$raw_source) counts$n[counts$raw_source == "CISA"]  else 0
  n_nasa  <- if ("NASA"  %in% counts$raw_source) counts$n[counts$raw_source == "NASA"]  else 0
  cli::cli_alert_info("{stage}: RSS={n_rss} | GDELT={n_gdelt} | CISA={n_cisa} | NASA={n_nasa} | Total={nrow(corpus)}")
  invisible(counts)
}

#' Пустой корпус (заглушка)
#' @noRd
empty_corpus <- function() {
  tibble::tibble(
    raw_source      = character(),
    source_type     = character(),
    query_pattern   = character(),
    category        = character(),
    title           = character(),
    source_url      = character(),
    published_date  = as.POSIXct(character()),
    description     = character(),
    snapshot_date   = as.Date(character()),
    title_hash      = character()
  )
}

#' Загрузчик RSS
#' @noRd
load_rss <- function(path_in) {
  files <- fs::dir_ls(fs::path(path_in, "rss"), regexp = "\\.rds$")
if (length(files) == 0) {
  cli::cli_alert_warning("RSS: файлы не найдены")
  return(empty_corpus())
}
cli::cli_alert_info("RSS: найдено {length(files)} файлов")

all_rss <- purrr::map_dfr(files, ~ {
  df <- readr::read_rds(.x)
  url_col <- if ("url" %in% names(df)) "url" else "link"
  date_col <- if ("pub_date" %in% names(df)) "pub_date" else
    if ("item_pubDate" %in% names(df)) "item_pubDate" else "pub_date"
  tibble::tibble(
    raw_source      = "RSS",
    source_type     = safe_col(df, "source_feed"),
    query_pattern   = NA_character_,
    title           = safe_col(df, "title"),
    source_url      = safe_col(df, url_col),
    published_date  = safe_col(df, date_col),
    description     = safe_col(df, "description"),
    snapshot_date   = as.Date(safe_col(df, "snapshot_date"))
  )
})

n_before <- nrow(all_rss)
all_rss <- all_rss |> dplyr::distinct(source_url, .keep_all = TRUE)
n_removed <- n_before - nrow(all_rss)
if (n_removed > 0) {
  cli::cli_alert_success("RSS: удалено {n_removed} дубликатов по URL (внутри источника)")
} else {
  cli::cli_alert_info("RSS: дубликатов по URL не найдено")
}
all_rss
}

#' Загрузчик GDELT
#' @noRd
load_gdelt <- function(path_in) {
  files <- fs::dir_ls(fs::path(path_in, "gdelt"), regexp = "\\.rds$")
if (length(files) == 0) {
  cli::cli_alert_warning("GDELT: файлы не найдены")
  return(empty_corpus())
}
cli::cli_alert_info("GDELT: найдено {length(files)} файлов")

all_gdelt <- purrr::map_dfr(files, ~ {
  df <- readr::read_rds(.x)
  tibble::tibble(
    raw_source      = "GDELT",
    source_type     = safe_col(df, "source"),
    query_pattern   = safe_col(df, "query"),
    title           = safe_col(df, "title"),
    source_url      = safe_col(df, "url"),
    published_date  = safe_col(df, "date"),
    description     = paste0("[GDELT] lang=", safe_col(df, "language"),
                             "; country=", safe_col(df, "country")),
    snapshot_date   = as.Date(safe_col(df, "snapshot"))
  )
})

n_before <- nrow(all_gdelt)
all_gdelt <- all_gdelt |> dplyr::distinct(source_url, .keep_all = TRUE)
n_removed <- n_before - nrow(all_gdelt)
if (n_removed > 0) {
  cli::cli_alert_success("GDELT: удалено {n_removed} дубликатов по URL (внутри источника)")
} else {
  cli::cli_alert_info("GDELT: дубликатов по URL не найдено")
}
all_gdelt
}

#' Загрузчик CISA
#' @noRd
load_cisa <- function(path_in) {
  files <- fs::dir_ls(fs::path(path_in, "cisa"), regexp = "\\.rds$")
if (length(files) == 0) {
  cli::cli_alert_warning("CISA: файлы не найдены в {path_in}/cisa")
  return(empty_corpus())
}
cli::cli_alert_info("CISA: найдено {length(files)} файлов для обработки")

all_cisa <- purrr::map_dfr(files, ~ {
  df <- readr::read_rds(.x)
  cli::cli_alert_info("CISA: {basename(.x)} - {nrow(df)} строк")
  tibble::tibble(
    raw_source      = "CISA",
    source_type     = safe_col(df, "feed_source"),
    query_pattern   = NA_character_,
    title           = safe_col(df, "title"),
    source_url      = safe_col(df, "url"),
    published_date  = safe_col(df, "pub_date"),
    description     = safe_col(df, "description"),
    snapshot_date   = as.Date(safe_col(df, "snapshot"))
  )
})

n_before <- nrow(all_cisa)
all_cisa <- all_cisa |> dplyr::distinct(source_url, .keep_all = TRUE)
cli::cli_alert_success("CISA: удалено {n_before - nrow(all_cisa)} дубликатов по URL")
all_cisa
}

#' Загрузчик NASA
#' @noRd
load_nasa <- function(path_in) {
  files <- fs::dir_ls(fs::path(path_in, "nasa"), regexp = "\\.rds$")
if (length(files) == 0) {
  cli::cli_alert_warning("NASA: файлы не найдены в {path_in}/nasa")
  return(empty_corpus())
}
cli::cli_alert_info("NASA: найдено {length(files)} файлов для обработки")

all_nasa <- purrr::map_dfr(files, ~ {
  df <- readr::read_rds(.x)
  cli::cli_alert_info("NASA: {basename(.x)} - {nrow(df)} строк")
  tibble::tibble(
    raw_source      = "NASA",
    source_type     = safe_col(df, "feed_source"),
    query_pattern   = NA_character_,
    title           = safe_col(df, "title"),
    source_url      = safe_col(df, "url"),
    published_date  = safe_col(df, "pub_date"),
    description     = safe_col(df, "description"),
    snapshot_date   = as.Date(safe_col(df, "snapshot"))
  )
})

n_before <- nrow(all_nasa)
all_nasa <- all_nasa |> dplyr::distinct(source_url, .keep_all = TRUE)
cli::cli_alert_success("NASA: удалено {n_before - nrow(all_nasa)} дубликатов по URL")
all_nasa
}

# --------------------------------------------------------------------------
# Главная функция пайплайна
# --------------------------------------------------------------------------

#' Парсинг, стандартизация и очистка сырых OSINT-данных
#'
#' Загружает сырые данные из \code{path_in}/rss/, gdelt/, cisa/, nasa/,
#' очищает текст, парсит даты, дедуплицирует и сохраняет корпус.
#'
#' @param path_in корневой каталог с сырыми данными.
#'   По умолчанию — \code{file.path(tempdir(), "spacecyber_raw")}.
#' @param path_out каталог для сохранения очищенного корпуса.
#'   По умолчанию — \code{file.path(tempdir(), "spacecyber_processed")}.
#' @return data.frame с очищенным корпусом (невидимо).
#' @export
#' @examplesIf interactive()
#' # После запуска collect_osint():
#' corpus <- parse_and_clean()
#' nrow(corpus)
parse_and_clean <- function(path_in = file.path(tempdir(), "spacecyber_raw"),
                            path_out = file.path(tempdir(), "spacecyber_processed")) {
  cli::cli_h1("Пайплайн очистки и стандартизации OSINT-корпуса (v3.1)")
  
  dir.create(path_out, recursive = TRUE, showWarnings = FALSE)
  
  # Шаг 1. Загрузка с дедупликацией внутри источников
  cli::cli_h2("1. Загрузка сырых данных (с дедупликацией внутри источников)")
  df_rss   <- load_rss(path_in)
  df_gdelt <- load_gdelt(path_in)
  df_cisa  <- load_cisa(path_in)
  df_nasa  <- load_nasa(path_in)
  
  corpus <- dplyr::bind_rows(df_rss, df_gdelt, df_cisa, df_nasa)
  cli::cli_alert_info("Всего записей после загрузки: {nrow(corpus)}")
  log_source_counts(corpus, "После загрузки")
  
  if (nrow(corpus) == 0) {
    cli::cli_abort("Корпус пуст. Проверьте, что шаг 01 отработал корректно.")
  }
  
  # Шаг 2. Очистка текста
  cli::cli_h2("2. Очистка текста")
  corpus <- corpus |>
    dplyr::mutate(
      title       = clean_text(title),
      description = clean_text(description),
      source_url  = stringr::str_trim(source_url)
    )
  
  # Шаг 3. Парсинг дат
  cli::cli_h2("3. Парсинг дат")
  corpus <- corpus |>
    dplyr::mutate(published_date = parse_date_robust(published_date))
  
  na_dates <- corpus |> dplyr::filter(is.na(published_date) & !is.na(title))
  if (nrow(na_dates) > 0) {
    cli::cli_alert_warning("Не распарсилось {nrow(na_dates)} дат")
  }
  
  # Шаг 3.1. Дозаполнение дат из URL
  cli::cli_h2("3.1. Дозаполнение дат из URL")
  n_before_na <- sum(is.na(corpus$published_date))
  corpus <- corpus |>
    dplyr::mutate(
      published_date = dplyr::if_else(
        is.na(published_date),
        extract_date_from_url(source_url),
        published_date
      )
    )
  n_after_na <- sum(is.na(corpus$published_date))
  cli::cli_alert_success("Восстановлено дат из URL: {n_before_na - n_after_na}")
  cli::cli_alert_info("Осталось NA дат: {n_after_na}/{nrow(corpus)} ({round(100*n_after_na/nrow(corpus),1)}%)")
  
  na_by_source <- corpus |>
    dplyr::group_by(raw_source) |>
    dplyr::summarise(
      total = dplyr::n(),
      with_date = sum(!is.na(published_date)),
      pct_with = round(100 * with_date / total, 1),
      .groups = "drop"
    )
  cli::cli_alert_info("Покрытие дат по источникам:")
  print(na_by_source)
  
  # Шаг 4. Эвристическая категоризация
  cli::cli_h2("4. Эвристическая категоризация")
  corpus <- corpus |>
    dplyr::mutate(category = infer_category(raw_source, source_type, query_pattern))
  
  # Шаг 5. Хэш заголовка
  cli::cli_h2("5. Вычисление хэшей заголовков")
  corpus <- corpus |>
    dplyr::mutate(title_hash = title_hash(title))
  
  # Шаг 6. Фильтрация мусора
  cli::cli_h2("6. Фильтрация некорректных записей")
  initial_count <- nrow(corpus)
  corpus <- corpus |>
    dplyr::filter(
      !is.na(source_url),
      !is.na(title),
      stringr::str_length(title) > 5,
      !stringr::str_detect(source_url, stringr::regex("example\\.com|test\\.com|localhost", ignore_case = TRUE))
    )
  cli::cli_alert_success("Удалено некорректных: {initial_count - nrow(corpus)}")
  
  # Шаг 7. Дедупликация между источниками
  cli::cli_h2("7. Дедупликация между источниками")
  n_before_url <- nrow(corpus)
  corpus <- corpus |> dplyr::distinct(source_url, .keep_all = TRUE)
  cli::cli_alert_success("Дубликатов по URL (между источниками): {n_before_url - nrow(corpus)}")
  
  n_before_hash <- nrow(corpus)
  corpus <- corpus |> dplyr::distinct(title_hash, snapshot_date, .keep_all = TRUE)
  cli::cli_alert_success("Семантических дубликатов: {n_before_hash - nrow(corpus)}")
  
  # Шаг 8. Сортировка
  corpus <- corpus |> dplyr::arrange(dplyr::desc(published_date), raw_source)
  
  # Шаг 9. Сохранение
  cli::cli_h2("8. Сохранение корпуса")
  rds_path <- file.path(path_out, "corpus_mentions_v1.rds")
  readr::write_rds(corpus, rds_path)
  cli::cli_alert_success("RDS -> {rds_path}")
  
  csv_path <- file.path(path_out, "corpus_mentions_v1.csv")
  readr::write_csv(corpus, csv_path)
  cli::cli_alert_success("CSV -> {csv_path}")
  
  if (requireNamespace("arrow", quietly = TRUE)) {
    parquet_path <- file.path(path_out, "corpus_mentions_v1.parquet")
    arrow::write_parquet(corpus, parquet_path)
    cli::cli_alert_success("Parquet -> {parquet_path}")
  }
  
  # Шаг 10. Финальная сводка
  cli::cli_h1("Сводка по источникам")
  by_source <- corpus |>
    dplyr::group_by(raw_source) |>
    dplyr::summarise(
      records    = dplyr::n(),
      with_date  = sum(!is.na(published_date)),
      pct_date   = round(100 * with_date / records, 1),
      categories = paste(sort(unique(category)), collapse = ", "),
      .groups    = "drop"
    )
  print(by_source)
  
  cli::cli_h1("Временной диапазон")
  date_range <- corpus |>
    dplyr::summarise(
      min_date = format(min(published_date, na.rm = TRUE), "%Y-%m-%d"),
      max_date = format(max(published_date, na.rm = TRUE), "%Y-%m-%d")
    )
  print(date_range)
  
  cli::cli_alert_success("Пайплайн завершён. Файлы в: {path_out}")
  invisible(corpus)
}
