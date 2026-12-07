# ============================================================================
# R/03_verify_merge_label.R
# Комбинированная верификация + категории целей (v15)
# ============================================================================

#' @importFrom dplyr filter mutate bind_rows distinct count summarise
#'   arrange group_by n n_distinct first case_when if_else coalesce
#'   select
#' @importFrom tibble tibble
#' @importFrom purrr map_chr map2_chr
#' @importFrom stringr str_detect str_extract_all str_to_upper str_to_lower
#'   str_length str_c str_squish regex
#' @importFrom lubridate years
#' @importFrom httr2 request req_headers req_timeout req_perform req_error
#'   resp_status resp_body_html
#' @importFrom rvest html_elements html_text2
#' @importFrom readr write_rds
#' @importFrom cli cli_h1 cli_h2 cli_alert_info cli_alert_warning
#'   cli_alert_success
#' @keywords internal
"_PACKAGE"

# --------------------------------------------------------------------------
# 0. Константы пакета (экспортируются)
# --------------------------------------------------------------------------

#' Паттерны шумовых упоминаний для фильтрации
#'
#' Вектор регулярных выражений для удаления нерелевантных записей.
#'
#' @format Character vector.
#' @export
#' @examples
#' length(spacecyberincidents::NOISE_PATTERNS)
NOISE_PATTERNS <- c(
  "drone", "uav", "quadcopter", "wingcopter",
  "robot", "armed robot", "battlebot",
  "report.*released", "report.*publish", "white paper",
  "proposal", "budget", "funding.*propos",
  "conference", "summit", "event.*announc",
  "job opening", "career opportunity", "hiring",
  "product launch", "new feature", "update available"
)

#' Словарь целей (targets) для классификации
#'
#' Вектор названий компаний, систем, организаций и общих терминов.
#'
#' @format Character vector.
#' @export
#' @examples
#' length(spacecyberincidents::TARGETS_DICT)
TARGETS_DICT <- c(
  "Viasat", "Starlink", "Iridium", "Inmarsat", "Intelsat", "SES", "OneWeb",
  "GPS", "GLONASS", "Galileo", "BeiDou", "GNSS",
  "SpaceX", "Thales", "Airbus", "Boeing", "Lockheed", "Northrop",
  "NASA", "Roscosmos", "ESA", "ISRO", "CNSA", "JAXA",
  "Raytheon", "L3Harris", "Arianespace", "Blue Origin", "ULA",
  "Orion", "JWST", "Hubble", "Artemis", "ISS",
  "Satellite", "Spacecraft", "Payload", "Transponder", "Uplink", "Downlink",
  "Ground Station", "Earth Station", "Control Center",
  "Network", "Telecom", "ISP", "Infrastructure", "Critical Infrastructure",
  "Data Center", "Server", "Control System",
  "Signal", "Communication", "Broadcast",
  "Maritime", "Aviation", "Shipping", "Ship", "Vessel", "Port",
  "Aircraft", "Plane", "Flight", "Airport",
  "Military", "Defense", "Government", "NATO",
  "Army", "Navy", "Air Force", "Marines",
  "Ministry", "Agency", "Department",
  "Ukraine", "Russia", "China", "Iran", "North Korea", "Syria",
  "Europe", "Asia", "Africa", "America",
  "Energy", "Finance", "Healthcare", "Banking", "Insurance",
  "Telecommunications", "Utilities", "Transport",
  "Operator", "Provider", "Carrier", "Service",
  "Company", "Firm", "Corporation", "Organization",
  "System", "Platform", "Application",
  "Data", "Information", "Database",
  "User", "Customer", "Client", "Subscriber"
)

#' Категории целей (таксономия на русском)
#'
#' Именованный список с категориями целей и соответствующими паттернами.
#'
#' @format Named list of character vectors.
#' @export
#' @examples
#' names(spacecyberincidents::TARGET_CATEGORIES)
TARGET_CATEGORIES <- list(
  "Компания" = c(
    "Viasat", "Starlink", "Iridium", "Inmarsat", "Intelsat", "SES", "OneWeb",
    "SpaceX", "Thales", "Airbus", "Boeing", "Lockheed", "Northrop",
    "Raytheon", "L3Harris", "Arianespace", "Blue Origin", "ULA"
  ),
  "Навигационная система" = c(
    "GPS", "GLONASS", "Galileo", "BeiDou", "GNSS"
  ),
  "Космическое агентство" = c(
    "NASA", "Roscosmos", "ESA", "ISRO", "CNSA", "JAXA"
  ),
  "Космический аппарат / Миссия" = c(
    "Orion", "JWST", "Hubble", "Artemis", "ISS",
    "Satellite", "Spacecraft", "Payload", "Transponder", "Uplink", "Downlink"
  ),
  "Наземная инфраструктура" = c(
    "Ground Station", "Earth Station", "Control Center",
    "Network", "Telecom", "ISP", "Infrastructure", "Critical Infrastructure",
    "Data Center", "Server", "Control System"
  ),
  "Геополитическая цель" = c(
    "Ukraine", "Russia", "China", "Iran", "North Korea", "Syria",
    "Military", "Defense", "Government", "NATO",
    "Army", "Navy", "Air Force", "Marines",
    "Ministry", "Agency", "Department",
    "Europe", "Asia", "Africa", "America"
  ),
  "Отрасль" = c(
    "Maritime", "Aviation", "Shipping", "Energy", "Finance", "Healthcare",
    "Banking", "Insurance", "Telecommunications", "Utilities", "Transport",
    "Ship", "Vessel", "Port", "Aircraft", "Plane", "Flight", "Airport"
  ),
  "Общий термин" = c(
    "Operator", "Provider", "Carrier", "Service",
    "Company", "Firm", "Corporation", "Organization",
    "System", "Platform", "Application",
    "Data", "Information", "Database",
    "User", "Customer", "Client", "Subscriber",
    "Signal", "Communication", "Broadcast"
  )
)

# --------------------------------------------------------------------------
# Внутренние функции классификации (не экспортируются)
# --------------------------------------------------------------------------

#' Извлечение цели из текста
#' @noRd
extract_target <- function(text) {
  if (is.na(text) || stringr::str_length(text) == 0) return("Unknown")
  text <- stringr::str_to_upper(text)
  matches <- stringr::str_extract_all(
    text,
    stringr::str_c("\\b", stringr::str_to_upper(TARGETS_DICT), "\\b", collapse = "|")
  )[[1]]
  if (length(matches) == 0) return("Unknown")
  paste(unique(matches), collapse = ", ")
}

#' Категоризация цели по таксономии
#' @noRd
categorize_target <- function(text) {
  if (is.na(text) || text == "Unknown") return("Неизвестно")
  text_upper <- stringr::str_to_upper(text)
  for (cat_name in names(TARGET_CATEGORIES)) {
    patterns <- stringr::str_c("\\b", stringr::str_to_upper(TARGET_CATEGORIES[[cat_name]]), "\\b", collapse = "|")
    if (stringr::str_detect(text_upper, patterns)) {
      return(cat_name)
    }
  }
  "Другое"
}

#' Классификация вектора атаки
#' @noRd
classify_vector <- function(text) {
  if (is.na(text) || stringr::str_length(text) == 0) return("Unclassified")
  text <- stringr::str_to_lower(text)
  
  if (stringr::str_detect(text, "jam|spoof|interfer|electronic warfare|signal loss|gnss disruption|gps disruption")) {
    return("Electronic Warfare (Jamming/Spoofing)")
  }
  if (stringr::str_detect(text, "hack|breach|ransom|malware|phish|cyberattack|cyber.?attack|intrusion|ddos|deface|exploit|compromise")) {
    return("Cyber Intrusion")
  }
  if (stringr::str_detect(text, "supply.?chain|vendor|backdoor|third.?party|trojan|counterfeit")) {
    return("Supply Chain Compromise")
  }
  if (stringr::str_detect(text, "disrupt|denial|outage|service.?down|blocked|access.?denied|offline|failure|malfunction")) {
    return("Service Disruption / DoS")
  }
  if (stringr::str_detect(text, "leak|exfiltrat|disclosure|unauthorized.?access|data.?breach")) {
    return("Data Exfiltration")
  }
  if (stringr::str_detect(text, "insider|employee.?threat|credential|password|privilege")) {
    return("Insider Threat / Credential Compromise")
  }
  if (stringr::str_detect(text, "debris|collision|kinetic|asat|anti.?satellite")) {
    return("Kinetic/Physical (Out of Scope)")
  }
  if (stringr::str_detect(text, "vulnerab|cve|zero.?day|patch|exploit")) {
    return("Vulnerability Disclosure")
  }
  if (stringr::str_detect(text, "attack|strike|threat|incident")) {
    return("Cyber Attack (General)")
  }
  if (stringr::str_detect(text, "security|cyber.?threat|cyber.?risk|concern|issue|problem|risk|danger|hazard")) {
    return("Security Incident (General)")
  }
  if (stringr::str_detect(text, "alert|warning|advisory|notice")) {
    return("Security Advisory")
  }
  if (stringr::str_detect(text, "report|suspect|allege|claim|announce")) {
    return("Reported Incident")
  }
  "Unclassified"
}

#' Классификация сегмента космической системы
#' @noRd
classify_segment <- function(text, target) {
  if (is.na(text) || stringr::str_length(text) == 0) return("Unknown Segment")
  text   <- stringr::str_to_lower(text)
  target <- stringr::str_to_lower(target)
  combined <- paste(text, target)
  
  maritime_terms <- "\\b(?:maritime|ships?|shipping|vessels?|seaports?|naval|oceans?|sea)\\b"
  if (stringr::str_detect(combined, maritime_terms)) {
    return("Maritime Segment")
  }
  if (stringr::str_detect(combined, "aviation|aircraft|plane|flight|airport|airline")) {
    return("Aviation Segment")
  }
  if (stringr::str_detect(combined, "ground|earth station|control center|control system|mission control|network|server|data center|telecom|operator|provider|isp|infrastructure")) {
    return("Ground Segment")
  }
  if (stringr::str_detect(combined, "user|terminal|receiver|customer|subscriber|handset|device|modem|client")) {
    return("User Segment")
  }
  if (stringr::str_detect(combined, "satellite|spacecraft|orbit|payload|transponder|uplink|downlink|iridium|intelsat|ses|oneweb|viasat|inmarsat|starlink|space")) {
    return("Space Segment")
  }
  if (stringr::str_detect(combined, "supply|vendor|manufacturer|component|firmware|hardware")) {
    return("Supply Chain")
  }
  if (stringr::str_detect(combined, "military|defense|army|navy|air force|marines|weapon")) {
    return("Military Segment")
  }
  if (stringr::str_detect(combined, "government|ministry|agency|department|official")) {
    return("Government Segment")
  }
  if (stringr::str_detect(target, "ukraine|russia|china|iran|military|defense|government|nato|europe|asia|africa|america")) {
    if (stringr::str_detect(combined, "satellite|space|gps|gnss")) {
      return("Space Segment (Targeted)")
    }
    if (stringr::str_detect(combined, "ground|network|infrastructure")) {
      return("Ground Segment (Targeted)")
    }
    if (stringr::str_detect(combined, "aviation|aircraft|flight")) {
      return("Aviation Segment (Targeted)")
    }
    return("Unknown Segment (Geopolitical Target)")
  }
  "Unknown Segment"
}

#' Парсинг полного текста с прогресс-баром
#' @noRd
extract_full_text_with_progress <- function(urls, max_length = 5000, timeout = 10) {
  USER_AGENTS <- c(
    "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/124.0.0.0 Safari/537.36",
    "Mozilla/5.0 (Macintosh; Intel Mac OS X 10_15_7) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/124.0.0.0 Safari/537.36",
    "Mozilla/5.0 (Windows NT 10.0; Win64; x64; rv:125.0) Gecko/20100101 Firefox/125.0",
    "Mozilla/5.0 (Macintosh; Intel Mac OS X 10_15_7) AppleWebKit/605.1.15 (KHTML, like Gecko) Version/17.4 Safari/605.1.15",
    "Mozilla/5.0 (X11; Linux x86_64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/124.0.0.0 Safari/537.36"
  )
  
  n_urls <- length(urls)
  results <- character(n_urls)
  success_count <- 0
  error_count <- 0
  blocked_count <- 0
  
  cat(sprintf("  Начинаем парсинг %d URL...\n", n_urls))
  cat(sprintf("  Таймаут на URL: %d сек\n", timeout))
  cat(strrep("-", 60), "\n")
  start_time <- Sys.time()
  
  for (i in seq_along(urls)) {
    url <- urls[i]
    results[i] <- NA_character_
    
    if (i %% 10 == 0 || i == n_urls) {
      elapsed <- as.numeric(difftime(Sys.time(), start_time, units = "secs"))
      avg_time <- if (i > 0) elapsed / i else 0
      remaining <- avg_time * (n_urls - i)
      pct <- round(100 * i / n_urls, 1)
      progress_msg <- paste0(
        "  [", i, "/", n_urls, "] (", pct, "%) | ",
        "Успех: ", success_count, " | Ошибок: ", error_count, " | ",
        "Заблокировано: ", blocked_count, " | ",
        "Прошло: ", round(elapsed, 0), "с | Осталось: ~", round(remaining, 0), "с"
      )
      cat(progress_msg, "\n")
      flush.console()
    }
    
    if (is.na(url) || url == "") next
    
    ua <- USER_AGENTS[(i %% length(USER_AGENTS)) + 1]
    
    tryCatch({
      resp <- httr2::request(url) |>
        httr2::req_headers(
          `User-Agent` = ua,
          `Accept` = "text/html,application/xhtml+xml,application/xml;q=0.9,*/*;q=0.8",
          `Accept-Language` = "en-US,en;q=0.5"
        ) |>
        httr2::req_timeout(timeout) |>
        httr2::req_error(is_error = function(resp) FALSE) |>
        httr2::req_perform()
      
      status <- httr2::resp_status(resp)
      if (i <= 5) cat(sprintf("    URL #%d: статус %d\n", i, status))
      
      if (status == 403) {
        blocked_count <- blocked_count + 1
        next
      }
      if (status >= 400) {
        error_count <- error_count + 1
        next
      }
      
      page <- httr2::resp_body_html(resp)
      text <- page |>
        rvest::html_elements("article, .article-body, .post-content, main, .entry-content, .content, .story-body") |>
        rvest::html_text2() |>
        paste(collapse = " ") |>
        stringr::str_squish() |>
        stringr::str_trunc(max_length)
      
      if (stringr::str_length(text) < 100) {
        text <- page |>
          rvest::html_elements("body") |>
          rvest::html_text2() |>
          stringr::str_squish() |>
          stringr::str_trunc(max_length)
      }
      
      if (stringr::str_length(text) >= 100) {
        results[i] <- text
        success_count <- success_count + 1
      } else {
        error_count <- error_count + 1
      }
    }, error = function(e) {
      error_count <<- error_count + 1
      if (i <= 5) cat(sprintf("    URL #%d ОШИБКА: %s\n", i, e$message))
    })
    
    Sys.sleep(0.3)
  }
  
  cat(strrep("-", 60), "\n")
  cat(sprintf("  Парсинг завершён! Успешно: %d, Ошибок: %d, Заблокировано: %d, Всего: %d\n",
              success_count, error_count, blocked_count, n_urls))
  results
}

# --------------------------------------------------------------------------
# Главная функция пайплайна
# --------------------------------------------------------------------------

#' Верификация и кластеризация инцидентов
#'
#' Фильтрует шум, классифицирует цели/векторы/сегменты, кластеризует
#' по (target, year_month, vector) и применяет комбинированную верификацию.
#'
#' @param corpus data.frame с колонками \code{title}, \code{description},
#'   \code{source_url}, \code{published_date}, \code{raw_source},
#'   \code{source_type}, \code{title_hash}. Обычно результат
#'   \code{\link{parse_and_clean}}.
#' @param path_out каталог для сохранения результатов.
#'   По умолчанию — \code{file.path(tempdir(), "spacecyber_processed")}.
#' @return list с компонентами \code{verified} (верифицированные инциденты)
#'   и \code{all_clusters} (все кластеры).
#' @export
#' @examplesIf interactive()
#' # После parse_and_clean():
#' corpus <- parse_and_clean()
#' result <- verify_merge_label(corpus)
#' nrow(result$verified)
verify_merge_label <- function(corpus,
                               path_out = file.path(tempdir(), "spacecyber_processed")) {
  if (nrow(corpus) == 0) {
    cli::cli_abort("Корпус пуст. Сначала запустите parse_and_clean().")
  }
  
  dir.create(path_out, recursive = TRUE, showWarnings = FALSE)
  
  cli::cli_h1("Комбинированная верификация + категории целей (v15)")
  
  # 1. Фильтрация шума
  cli::cli_h2("1. Фильтрация нерелевантных упоминаний")
  n_before_noise <- nrow(corpus)
  corpus <- corpus |>
    dplyr::filter(!stringr::str_detect(
      stringr::str_to_lower(title),
      stringr::str_c(NOISE_PATTERNS, collapse = "|")
    ))
  cat(sprintf("  До фильтрации: %d\n", n_before_noise))
  cat(sprintf("  После фильтрации: %d\n", nrow(corpus)))
  cat(sprintf("  Удалено шумовых: %d\n\n", n_before_noise - nrow(corpus)))
  
  if (nrow(corpus) == 0) {
    cli::cli_abort("Корпус пуст после фильтрации шума.")
  }
  
  # 2. Этап 1: Первичная классификация (title + description)
  cli::cli_h2("2. ЭТАП 1: Первичная классификация (title + description)")
  corpus <- corpus |>
    dplyr::mutate(
      rich_text = paste0(
        dplyr::coalesce(title, ""), " ",
        dplyr::coalesce(description, "")
      ) |> stringr::str_squish(),
      target  = purrr::map_chr(rich_text, extract_target),
      target_category = purrr::map_chr(target, categorize_target),
      vector  = purrr::map_chr(rich_text, classify_vector),
      segment = purrr::map2_chr(rich_text, target, classify_segment)
    )
  
  n_unk_target_1 <- sum(corpus$target == "Unknown")
  n_unc_vector_1 <- sum(corpus$vector == "Unclassified")
  n_unk_seg_1    <- sum(stringr::str_detect(corpus$segment, "^Unknown"))
  cat(sprintf("  Unknown целей: %d (%.1f%%)\n", n_unk_target_1, 100*n_unk_target_1/nrow(corpus)))
  cat(sprintf("  Unclassified векторов: %d (%.1f%%)\n", n_unc_vector_1, 100*n_unc_vector_1/nrow(corpus)))
  cat(sprintf("  Unknown сегментов: %d (%.1f%%)\n\n", n_unk_seg_1, 100*n_unk_seg_1/nrow(corpus)))
  
  cat("  Распределение по категориям целей:\n")
  print(corpus |> dplyr::count(target_category, sort = TRUE))
  cat("\n")
  
  # 3. Этап 2: Парсинг полного текста (только для нераспознанных)
  cli::cli_h2("3. ЭТАП 2: Парсинг полного текста (только для нераспознанных)")
  idx_unknown <- which(
    corpus$target == "Unknown" |
      corpus$vector == "Unclassified" |
      stringr::str_detect(corpus$segment, "^Unknown")
  )
  n_needs_full_text <- length(idx_unknown)
  cat(sprintf("  Записей для парсинга: %d\n", n_needs_full_text))
  
  if (n_needs_full_text > 0) {
    full_texts <- extract_full_text_with_progress(corpus$source_url[idx_unknown])
    corpus$full_text <- NA_character_
    corpus$full_text[idx_unknown] <- full_texts
    
    n_extracted <- sum(!is.na(full_texts))
    cat(sprintf("  Извлечено полных текстов: %d/%d\n\n", n_extracted, n_needs_full_text))
    
    cat("  Повторная классификация с полным текстом...\n")
    corpus <- corpus |>
      dplyr::mutate(
        rich_text = paste0(
          dplyr::coalesce(title, ""), " ",
          dplyr::coalesce(description, ""), " ",
          dplyr::coalesce(full_text, "")
        ) |> stringr::str_squish(),
        target  = purrr::map_chr(rich_text, extract_target),
        target_category = purrr::map_chr(target, categorize_target),
        vector  = purrr::map_chr(rich_text, classify_vector),
        segment = purrr::map2_chr(rich_text, target, classify_segment)
      )
    
    n_unk_target_2 <- sum(corpus$target == "Unknown")
    n_unc_vector_2 <- sum(corpus$vector == "Unclassified")
    n_unk_seg_2    <- sum(stringr::str_detect(corpus$segment, "^Unknown"))
    cat(sprintf("  После этапа 2:\n"))
    cat(sprintf("    Unknown целей: %d (%.1f%%) [было %d]\n", n_unk_target_2, 100*n_unk_target_2/nrow(corpus), n_unk_target_1))
    cat(sprintf("    Unclassified векторов: %d (%.1f%%) [было %d]\n", n_unc_vector_2, 100*n_unc_vector_2/nrow(corpus), n_unc_vector_1))
    cat(sprintf("    Unknown сегментов: %d (%.1f%%) [было %d]\n\n", n_unk_seg_2, 100*n_unk_seg_2/nrow(corpus), n_unk_seg_1))
    
    cat("  Распределение по категориям целей после этапа 2:\n")
    print(corpus |> dplyr::count(target_category, sort = TRUE))
    cat("\n")
  } else {
    cat("  Все записи распознаны на этапе 1. Парсинг не нужен.\n\n")
    corpus$full_text <- NA_character_
  }
  
  # 4. Кластеризация по (target, year_month, vector)
  cli::cli_h2("4. Кластеризация по (Target, Year-Month, Vector)")
  corpus <- corpus |> dplyr::mutate(year_month = format(published_date, "%Y-%m"))
  
  safe_min_date <- function(x) {
    if (all(is.na(x))) return(as.POSIXct(NA))
    min(x, na.rm = TRUE)
  }
  
  incidents <- corpus |>
    dplyr::group_by(target, target_category, year_month, vector) |>
    dplyr::summarise(
      n_mentions      = dplyr::n(),
      n_titles        = dplyr::n_distinct(title_hash),
      n_sources       = dplyr::n_distinct(source_url),
      n_source_types  = dplyr::n_distinct(source_type),
      sources_list    = paste(sort(unique(source_url)), collapse = ", "),
      source_types_list = paste(sort(unique(source_type)), collapse = ", "),
      has_official    = any(raw_source %in% c("CISA", "NASA")),
      has_cve         = any(stringr::str_detect(rich_text, "CVE-\\d{4}-\\d{4,7}")),
      has_company     = any(stringr::str_detect(rich_text, "Viasat|Starlink|SpaceX|Boeing|Lockheed|Raytheon|Northrop|Airbus|Thales")),
      segment         = dplyr::first(segment),
      titles          = paste(unique(title), collapse = " | "),
      first_seen      = safe_min_date(published_date),
      .groups         = "drop"
    )
  
  cat(sprintf("  Всего кластеров: %d\n\n", nrow(incidents)))
  
  # 5. Комбинированная верификация
  cli::cli_h2("5. Комбинированная верификация")
  cat("  Критерии верификации:\n")
  cat("    HIGH: официальный источник (CISA/NASA) ИЛИ >=5 URL\n")
  cat("    MEDIUM: 2-4 URL ИЛИ официальный + 1 URL\n")
  cat("    LOW: 1 URL + CVE/компании ИЛИ 1 URL + 3+ упоминаний\n")
  cat("    SINGLE_MULTI_TYPE: 1 URL + 2+ типа источника\n")
  cat("    SINGLE_SOURCE: всё остальное\n\n")
  
  verified_incidents <- incidents |>
    dplyr::mutate(
      confidence = dplyr::case_when(
        has_official & n_sources >= 1 ~ "HIGH",
        n_sources >= 5 ~ "HIGH",
        n_sources >= 2 & n_sources < 5 ~ "MEDIUM",
        has_official & n_sources == 1 ~ "MEDIUM",
        n_sources == 1 & (has_cve | has_company) ~ "LOW",
        n_sources == 1 & n_mentions >= 3 ~ "LOW",
        n_sources == 1 & n_source_types >= 2 ~ "SINGLE_MULTI_TYPE",
        TRUE ~ "SINGLE_SOURCE"
      ),
      is_verified = confidence %in% c("HIGH", "MEDIUM", "LOW", "SINGLE_MULTI_TYPE"),
      status = dplyr::if_else(is_verified, "VERIFIED", "UNVERIFIED")
    ) |>
    dplyr::arrange(dplyr::desc(n_sources), dplyr::desc(n_mentions))
  
  cat("  Распределение по уровням достоверности:\n")
  print(verified_incidents |> dplyr::count(confidence, sort = TRUE))
  
  final_db <- verified_incidents |>
    dplyr::filter(is_verified) |>
    dplyr::select(
      target, target_category, vector, segment, year_month,
      n_mentions, n_titles, n_sources, n_source_types,
      sources_list, source_types_list, first_seen, confidence,
      has_official, has_cve, has_company
    )
  
  cat(sprintf("\n  Верифицированных инцидентов: %d\n\n", nrow(final_db)))
  
  # Сравнение с простой верификацией
  n_simple_verified <- sum(incidents$n_sources >= 2)
  n_new_verified <- nrow(final_db)
  cat(sprintf("  Было (только >=2 URL): %d\n", n_simple_verified))
  cat(sprintf("  Стало (комбинированная): %d\n", n_new_verified))
  cat(sprintf("  Прирост: +%d инцидентов (+%.1f%%)\n\n",
              n_new_verified - n_simple_verified,
              100 * (n_new_verified - n_simple_verified) / max(1, n_simple_verified)))
  
  # 6. Диагностика
  cli::cli_h2("6. Диагностика и сводка")
  if (nrow(final_db) > 0) {
    n_unk_target <- sum(final_db$target == "Unknown")
    n_unc_vector <- sum(final_db$vector == "Unclassified")
    n_unk_seg    <- sum(stringr::str_detect(final_db$segment, "^Unknown"))
    cat(sprintf("  Unknown целей: %d (%.1f%%)\n", n_unk_target, 100*n_unk_target/nrow(final_db)))
    cat(sprintf("  Unclassified векторов: %d (%.1f%%)\n", n_unc_vector, 100*n_unc_vector/nrow(final_db)))
    cat(sprintf("  Unknown сегментов: %d (%.1f%%)\n\n", n_unk_seg, 100*n_unk_seg/nrow(final_db)))
    
    cat("  Распределение по категориям целей в финальной базе:\n")
    print(final_db |> dplyr::count(target_category, sort = TRUE))
    cat("\n")
    
    cat("  Топ-5 инцидентов по числу уникальных ссылок:\n")
    print(
      final_db |>
        dplyr::select(target_category, target, vector, segment, year_month, n_sources, confidence) |>
        dplyr::arrange(dplyr::desc(n_sources)) |>
        head(5),
      n = 5, width = Inf
    )
    cat("\n  Топ-5 целей (без Unknown):\n")
    print(final_db |> dplyr::filter(target != "Unknown") |> dplyr::count(target, sort = TRUE) |> head(5))
    cat(sprintf("  Примечание: %d инцидентов с нераспознанной целью исключены из топа\n", n_unk_target))
    
    cat("\n  Распределение по векторам (без Unclassified):\n")
    print(final_db |> dplyr::filter(vector != "Unclassified") |> dplyr::count(vector, sort = TRUE))
    cat(sprintf("  Примечание: %d инцидентов без классификации вектора исключены из топа\n", n_unc_vector))
    
    cat("\n  Распределение по сегментам (без Unknown):\n")
    print(final_db |> dplyr::filter(!stringr::str_detect(segment, "^Unknown")) |> dplyr::count(segment, sort = TRUE))
    cat(sprintf("  Примечание: %d инцидентов с нераспознанным сегментом исключены из топа\n", n_unk_seg))
    
    cat("\n  Распределение по уровням достоверности в финальной базе:\n")
    print(final_db |> dplyr::count(confidence, sort = TRUE))
    
    cat("\n  Статистика по признакам качества:\n")
    cat(sprintf("    С официальным источником (CISA/NASA): %d (%.1f%%)\n",
                sum(final_db$has_official), 100*sum(final_db$has_official)/nrow(final_db)))
    cat(sprintf("    С CVE: %d (%.1f%%)\n",
                sum(final_db$has_cve), 100*sum(final_db$has_cve)/nrow(final_db)))
    cat(sprintf("    С упоминанием компаний: %d (%.1f%%)\n",
                sum(final_db$has_company), 100*sum(final_db$has_company)/nrow(final_db)))
  } else {
    cat("  Верифицированных инцидентов не найдено.\n")
  }
  
  # 7. Сохранение
  cli::cli_h2("7. Сохранение результатов")
  readr::write_rds(verified_incidents, file.path(path_out, "incidents_all_clusters.rds"))
  cat("  Все кластеры -> incidents_all_clusters.rds\n")
  readr::write_rds(final_db, file.path(path_out, "incidents_verified_v1.rds"))
  cat("  Верифицированные -> incidents_verified_v1.rds\n")
  cat(sprintf("\nПайплайн завершён. Данные в: %s\n", path_out))
  
  invisible(list(verified = final_db, all_clusters = verified_incidents))
}
