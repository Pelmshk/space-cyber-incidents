# ============================================================================
# R/05_export_db.R
# Экспорт верифицированной базы инцидентов в SQLite, Parquet и CSV
# ============================================================================

#' @importFrom dplyr select mutate rename_with row_number everything
#' @importFrom stringr str_replace_all str_to_lower
#' @importFrom tidyr separate_rows
#' @importFrom DBI dbConnect dbDisconnect dbWriteTable dbListTables dbListFields
#' @importFrom RSQLite SQLite
#' @importFrom arrow write_parquet
#' @importFrom readr write_csv
#' @importFrom cli cli_h1 cli_h2 cli_alert_info cli_alert_success
#' @keywords internal
"_PACKAGE"

# --------------------------------------------------------------------------
# Главная функция пайплайна
# --------------------------------------------------------------------------

#' Экспорт верифицированных инцидентов в SQLite, Parquet и CSV
#'
#' Нормализует схему данных и экспортирует в три формата.
#'
#' @param path_in каталог с файлом \code{incidents_verified_v1.rds}.
#'   По умолчанию — \code{file.path(tempdir(), "spacecyber_processed")}.
#' @param path_out каталог для сохранения экспортов.
#'   По умолчанию — \code{file.path(tempdir(), "spacecyber_output")}.
#' @return list с путями к созданным файлам (невидимо).
#' @export
#' @examplesIf interactive()
#' # После verify_merge_label():
#' result <- verify_merge_label(corpus)
#' export_db()
export_db <- function(path_in = file.path(tempdir(), "spacecyber_processed"),
                      path_out = file.path(tempdir(), "spacecyber_output")) {
  dir.create(path_out, recursive = TRUE, showWarnings = FALSE)
  
  input_file <- file.path(path_in, "incidents_verified_v1.rds")
  if (!file.exists(input_file)) {
    cli::cli_abort("Файл верифицированных инцидентов не найден: {input_file}. Запустите verify_merge_label().")
  }
  
  db <- readr::read_rds(input_file)
  cli::cli_alert_info("Загружено {nrow(db)} верифицированных инцидентов")
  
  # 1. Подготовка схемы данных
  cli::cli_h2("1. Нормализация схемы для БД")
  db_sql <- db |>
    dplyr::rename_with(~ stringr::str_replace_all(.x, " ", "_")) |>
    dplyr::rename_with(~ stringr::str_to_lower(.x)) |>
    dplyr::mutate(
      incident_id = dplyr::row_number(),
      first_seen  = as.character(first_seen)
    ) |>
    dplyr::select(incident_id, dplyr::everything())
  
  # 2. Экспорт в SQLite
  cli::cli_h2("2. Экспорт в SQLite")
  db_path <- file.path(path_out, "space_cyber_db.sqlite")
  if (file.exists(db_path)) file.remove(db_path)
  
  con <- DBI::dbConnect(RSQLite::SQLite(), dbname = db_path)
  DBI::dbWriteTable(con, "incidents", db_sql, overwrite = TRUE)
  
  # Таблица источников (нормализация)
  sources_tbl <- db_sql |>
    dplyr::select(incident_id, sources_list, n_sources) |>
    tidyr::separate_rows(sources_list, sep = ", ") |>
    dplyr::distinct()
  DBI::dbWriteTable(con, "incident_sources", sources_tbl, overwrite = TRUE)
  DBI::dbDisconnect(con)
  
  cli::cli_alert_success("База данных создана: {db_path}")
  
  # 3. Экспорт в Parquet
  cli::cli_h2("3. Экспорт в Parquet")
  parquet_path <- file.path(path_out, "space_cyber_db.parquet")
  db_parquet <- db_sql |>
    dplyr::mutate(first_seen = as.Date(first_seen))
  arrow::write_parquet(db_parquet, parquet_path)
  cli::cli_alert_success("Parquet файл создан: {parquet_path}")
  
  # 4. Экспорт в CSV
  cli::cli_h2("4. Экспорт в CSV")
  csv_path <- file.path(path_out, "space_cyber_db.csv")
  readr::write_csv(db_parquet, csv_path)
  cli::cli_alert_success("CSV файл создан: {csv_path}")
  
  # 5. Валидация
  cli::cli_h2("5. Валидация")
  cli::cli_h1("Схема базы данных (SQLite)")
  con <- DBI::dbConnect(RSQLite::SQLite(), dbname = db_path)
  tables <- DBI::dbListTables(con)
  for (tbl in tables) {
    cli::cli_alert_info("Таблица: {tbl}")
    print(DBI::dbListFields(con, tbl))
  }
  DBI::dbDisconnect(con)
  
  cli::cli_alert_success("Экспорт завершён. Файлы в директории: {path_out}")
  
  invisible(list(
    sqlite  = db_path,
    parquet = parquet_path,
    csv     = csv_path
  ))
}
