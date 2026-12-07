#' Верифицированные инциденты ИБ в космических системах
#'
#' @format Data frame с колонками: id, date, segment, actor,
#'   attack_type, source_url, confidence.
#' @source OSINT-агрегаторы; сборка — data-raw/01_build_datasets.R.
"incidents_verified"

#' Сырые кандидаты после сбора
#' @format Data frame.
"incidents_raw"

#' Очищенный корпус
#' @format Data frame.
"incidents_clean"
