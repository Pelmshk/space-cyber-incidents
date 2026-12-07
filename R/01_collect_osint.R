# ============================================================================
# R/01_collect_osint.R
# Сбор OSINT-данных об инцидентах ИБ в космических системах
# ============================================================================
# Источники:
# 1. RSS: 25 фидов (космос, кибербез, OT/ICS)
# 2. GDELT: 12 паттернов, диапазон 3 года
# 3. CISA: RSS всех advisory + ICS + KEV + HTML пагинация
# 4. NASA: RSS + HTML пагинация + ESA
# ============================================================================

#' @importFrom dplyr filter mutate bind_rows distinct
#' @importFrom tidyr unnest
#' @importFrom tibble tibble
#' @importFrom purrr map map2_dfr safely
#' @importFrom stringr str_sub str_starts str_length str_detect
#' @importFrom httr2 request req_url_query req_headers req_timeout
#'   req_perform resp_body_json resp_body_html resp_content_type
#' @importFrom rvest html_elements html_text2 html_attr
#' @importFrom lubridate years
#' @importFrom jsonlite write_json
#' @importFrom readr write_rds
#' @importFrom cli cli_alert_info cli_alert_warning cli_alert_success
#'   cli_alert_danger cli_alert cli_h1
#' @importFrom rlang %||%
#' @keywords internal
"_PACKAGE"

# --------------------------------------------------------------------------
# 0. Константы пакета (экспортируются, используются в data-raw/ и внутри)
# --------------------------------------------------------------------------

#' 12 поисковых паттернов для GDELT API
#'
#' Вектор строк с булевыми запросами для сбора статей по темам
#' космической кибербезопасности. Диапазон поиска — 3 года.
#'
#' @format Character vector длины 12.
#' @export
#' @examples
#' length(spacecyberincidents::SPACE_CYBER_PATTERNS)
SPACE_CYBER_PATTERNS <- c(
  "satellite hack OR satellite cyberattack OR satellite breach ",
  "GPS jamming OR GNSS spoofing OR satellite jamming ",
  "ground station cyber OR satellite control hack ",
  "space supply chain OR satellite vendor compromise ",
  "anti-satellite weapon OR ASAT OR space debris ",
  "space warfare OR satellite military attack ",
  "Viasat hack OR Starlink cyber OR satellite disruption ",
  "space system vulnerability OR satellite malware ",
  "cyberattack satellite OR satellite data breach ",
  "satellite network intrusion OR space network hack ",
  "GNSS interference OR GPS spoofing attack ",
  "satellite command hijack OR telemetry spoofing "
)

#' 25 RSS-фидов для сбора OSINT-данных
#'
#' Таблица с URL RSS/Atom-лент по темам космоса, кибербезопасности
#' и ICS/OT-безопасности.
#'
#' @format Data frame с колонками:
#' \describe{
#'   \item{feed_name}{название источника}
#'   \item{feed_url}{URL ленты}
#'   \item{feed_category}{категория: space / cyber / ics_defense}
#' }
#' @export
#' @examples
#' nrow(spacecyberincidents::RSS_FEEDS)
RSS_FEEDS <- tibble::tibble(
  feed_name = c(
    "SpaceNews ",  "SpaceflightNow ",  "SpaceSafetyMagazine ",
    "SpaceNews_Europe ",  "ParabolicArc ",  "SpaceWatchGlobal ",
    "ArsTechnica_Space ",  "TheRegister_Science ",
    "SpaceIntelReport ",  "SpacePolicyOnline ",
    "TheHackerNews ",  "BleepingComputer ",  "KrebsOnSecurity ",
    "DarkReading ",  "SecurityWeek ",  "TheRecord ",
    "ThreatPost ",  "CyberScoop ",
    "ControlGlobal ",  "DefenseNews ",  "BreakingDefense ",
    "SatNews ",  "FlightGlobal ",  "AviationWeek ",  "JanesDefence "
  ),
  feed_url = c(
    "https://spacenews.com/feed/ ",
    "https://spaceflightnow.com/feed/ ",
    "https://www.spacesafetymagazine.com/feed/ ",
    "https://spacenews.com/section/europe/feed/ ",
    "https://parabolicarc.com/feed/ ",
    "https://spacewatch.global/feed/ ",
    "https://arstechnica.com/space/feed/ ",
    "https://www.theregister.com/headlines.atom ",
    "https://spaceintelreport.com/feed/ ",
    "https://spacepolicyonline.com/feed ",
    "https://feeds.feedburner.com/TheHackersNews ",
    "https://www.bleepingcomputer.com/feed/ ",
    "https://krebsonsecurity.com/feed/ ",
    "https://www.darkreading.com/rss.xml ",
    "https://www.securityweek.com/feed/ ",
    "https://therecord.media/feed ",
    "https://threatpost.com/feed/ ",
    "https://www.cyberscoop.com/feed/ ",
    "https://www.controlglobal.com/rss ",
    "https://www.defensenews.com/arc/outboundfeeds/rss/?outputType=xml ",
    "https://breakingdefense.com/feed/ ",
    "https://www.satnews.com/rss.xml ",
    "https://www.flightglobal.com/rss.xml ",
    "https://aviationweek.com/rss.xml ",
    "https://www.janes.com/rss "
  ),
  feed_category = c(
    rep("space ", 10),
    rep("cyber ", 8),
    rep("ics_defense ", 7)
  )
)

# --------------------------------------------------------------------------
# Внутренние утилиты (не экспортируются)
# --------------------------------------------------------------------------

#' Внутренняя функция логирования шагов пайплайна
#' @noRd
log_step <- function(step, status = "info ", msg = " ") {
  ts <- format(Sys.time(), "%Y-%m-%d %H:%M:%S ")
  switch(
    status,
    "info "    = cli::cli_alert_info(  "[{ts}] {step}: {msg} "),
    "warn "    = cli::cli_alert_warning("[{ts}] {step}: {msg} "),
    "success " = cli::cli_alert_success("[{ts}] {step}: {msg} "),
    "error "   = cli::cli_alert_danger( "[{ts}] {step}: {msg} "),
    cli::cli_alert(                    "[{ts}] {step}: {msg} ")
  )
}

# --------------------------------------------------------------------------
# 1. Сбор RSS
# --------------------------------------------------------------------------

#' Собрать сырые данные из RSS/Atom-лент
#'
#' Парсит таблицу фидов \code{\link{RSS_FEEDS}} и сохраняет результат
#' в каталог \code{path_out}/rss/.
#'
#' @param feeds_tbl data.frame с колонками \code{feed_name}, \code{feed_url}.
#'   По умолчанию — \code{\link{RSS_FEEDS}}.
#' @param snapshot_date дата среза (Date). По умолчанию — \code{Sys.Date()}.
#' @param path_out корневой каталог для сохранения. По умолчанию —
#'   \code{file.path(tempdir(), "spacecyber_raw")}.
#' @return data.frame с колонками \code{title}, \code{link}, \code{pub_date},
#'   \code{description}, \code{snapshot_date}, \code{feed_source}.
#' @export
#' @examplesIf interactive()
#' rss <- collect_rss(feeds_tbl = head(RSS_FEEDS, 3))
#' nrow(rss)
collect_rss <- function(feeds_tbl = RSS_FEEDS,
                        snapshot_date = Sys.Date(),
                        path_out = file.path(tempdir(), "spacecyber_raw")) {
  log_step("RSS", "start", sprintf("Парсинг %d RSS-фидов", nrow(feeds_tbl)))
  
  parse_feed <- function(url) {
    res <- purrr::safely(tidyRSS::tidyfeed)(url)
    if (!is.null(res$error) || is.null(res$result) || nrow(res$result) == 0) {
      return(tibble::tibble(
        title = character(), link = character(),
        pub_date = character(), description = character()
      ))
    }
    df <- res$result
    get_col <- function(names) {
      for (n in names) {
        if (n %in% names(df)) return(as.character(df[[n]]))
      }
      rep(NA_character_, nrow(df))
    }
    tibble::tibble(
      title       = get_col(c("item_title", "title")),
      link        = get_col(c("item_link", "link")),
      pub_date    = get_col(c("item_pubDate", "pubDate", "published", "dc:date")),
      description = get_col(c("item_description", "description", "summary"))
    )
  }
  
  results <- feeds_tbl |>
    dplyr::mutate(data = purrr::map(feed_url, parse_feed)) |>
    tidyr::unnest(data) |>
    dplyr::mutate(
      snapshot_date = snapshot_date,
      feed_source   = feed_name
    )
  
  dir.create(file.path(path_out, "rss"), recursive = TRUE, showWarnings = FALSE)
  snapshot_ts <- format(Sys.time(), "%Y%m%d_%H%M%S")
  out_path <- file.path(path_out, "rss",
                        sprintf("rss_raw_%s.rds", snapshot_ts))
  readr::write_rds(results, out_path)
  log_step("RSS", "success", sprintf("Сохранено %d записей", nrow(results)))
  invisible(results)
}

# --------------------------------------------------------------------------
# 2. GDELT API
# --------------------------------------------------------------------------

#' Собрать данные из GDELT Doc API
#'
#' Выполняет поиск по паттернам \code{\link{SPACE_CYBER_PATTERNS}}
#' за последние 3 года.
#'
#' @param patterns character vector поисковых запросов.
#'   По умолчанию — \code{\link{SPACE_CYBER_PATTERNS}}.
#' @param snapshot_date дата среза (Date). По умолчанию — \code{Sys.Date()}.
#' @param max_records максимум записей на паттерн (по умолчанию 100).
#' @param path_out корневой каталог для сохранения.
#' @return data.frame с колонками \code{title}, \code{url}, \code{feed_source},
#'   \code{date}, \code{language}, \code{country}, \code{query}, \code{snapshot}.
#' @export
#' @examplesIf interactive()
#' gdelt <- collect_gdelt(patterns = SPACE_CYBER_PATTERNS[1:2], max_records = 10)
collect_gdelt <- function(patterns = SPACE_CYBER_PATTERNS,
                          snapshot_date = Sys.Date(),
                          max_records = 100,
                          path_out = file.path(tempdir(), "spacecyber_raw")) {
  log_step("GDELT", "start",
           sprintf("%d паттернов, диапазон 3 года", length(patterns)))
  
  base_url <- "https://api.gdeltproject.org/api/v2/doc/doc"
  
  empty_gdelt_tibble <- function() {
    tibble::tibble(
      title = character(), url = character(),
      feed_source = character(), date = character(),
      language = character(), country = character(),
      query = character(), snapshot = as.Date(character())
    )
  }
  
  fetch_pattern <- function(pattern, idx, total) {
    cat(sprintf("  -> Паттерн %d/%d: '%s'\n",
                idx, total, stringr::str_sub(pattern, 1, 50)))
    
    try_fetch <- function(attempt = 1, max_attempts = 3) {
      req <- httr2::request(base_url) |>
        httr2::req_url_query(
          query = pattern, mode = "ArtList", format = "json",
          maxrecords = max_records,
          startdate = format(snapshot_date - lubridate::years(3),
                             "%Y%m%dT000000Z"),
          enddate   = format(snapshot_date, "%Y%m%dT235959Z"),
          sort = "DateDesc"
        ) |>
        httr2::req_headers(
          `User-Agent` = "Mozilla/5.0 (Windows NT 10.0; Win64; x64) Chrome/124.0.0.0",
          `Accept` = "application/json"
        ) |>
        httr2::req_timeout(30)
      
      resp <- tryCatch(
        httr2::req_perform(req),
        error = function(e) {
          if (attempt < max_attempts && grepl("429", e$message)) {
            wait_time <- 30 * attempt
            cat(sprintf("     429 - повтор через %d сек (попытка %d)\n",
                        wait_time, attempt + 1))
            Sys.sleep(wait_time)
            return(try_fetch(attempt + 1, max_attempts))
          }
          log_step("GDELT", "warn",
                   sprintf("Ошибка '%s': %s",
                           stringr::str_sub(pattern, 1, 30), e$message))
          NULL
        }
      )
      
      if (!is.null(resp)) {
        content_type <- httr2::resp_content_type(resp)
        if (!grepl("json", content_type, ignore.case = TRUE)) {
          log_step("GDELT", "warn",
                   sprintf("Паттерн '%s' вернул %s вместо JSON",
                           stringr::str_sub(pattern, 1, 30), content_type))
          return(NULL)
        }
      }
      resp
    }
    
    resp <- try_fetch()
    if (is.null(resp)) return(empty_gdelt_tibble())
    
    body <- tryCatch(
      httr2::resp_body_json(resp, simplifyVector = TRUE),
      error = function(e) {
        log_step("GDELT", "warn",
                 sprintf("Не удалось распарсить JSON: %s", e$message))
        NULL
      }
    )
    if (is.null(body)) return(empty_gdelt_tibble())
    
    articles <- body$articles
    if (is.null(articles) || length(articles) == 0) {
      cat("    - 0 статей\n")
      return(empty_gdelt_tibble())
    }
    cat(sprintf("    - %d статей\n", length(articles$title)))
    
    tibble::tibble(
      title       = articles$title       %||% NA_character_,
      url         = articles$url         %||% NA_character_,
      feed_source = articles$domain      %||% NA_character_,
      date        = articles$seendate    %||% NA_character_,
      language    = articles$language    %||% NA_character_,
      country     = articles$sourcecountry %||% NA_character_,
      query       = pattern,
      snapshot    = snapshot_date
    )
  }
  
  results <- purrr::map2_dfr(
    patterns, seq_along(patterns),
    ~ {
      if (.y > 1) { cat("  - 12 сек...\n"); Sys.sleep(12) }
      fetch_pattern(.x, .y, length(patterns))
    }
  ) |> dplyr::distinct(url, .keep_all = TRUE)
  
  dir.create(file.path(path_out, "gdelt"), recursive = TRUE, showWarnings = FALSE)
  snapshot_ts <- format(Sys.time(), "%Y%m%d_%H%M%S")
  out_path <- file.path(path_out, "gdelt",
                        sprintf("gdelt_raw_%s.rds", snapshot_ts))
  readr::write_rds(results, out_path)
  log_step("GDELT", "success", sprintf("%d уникальных статей", nrow(results)))
  invisible(results)
}

# --------------------------------------------------------------------------
# 3. CISA (RSS + HTML пагинация + KEV)
# --------------------------------------------------------------------------

#' Собрать данные из CISA (advisories, ICS, KEV, HTML)
#'
#' @param snapshot_date дата среза (Date). По умолчанию — \code{Sys.Date()}.
#' @param path_out корневой каталог для сохранения.
#' @return data.frame с колонками \code{title}, \code{url}, \code{pub_date},
#'   \code{feed_source}, \code{source}, \code{snapshot}.
#' @export
#' @examplesIf interactive()
#' cisa <- collect_cisa()
collect_cisa <- function(snapshot_date = Sys.Date(),
                         path_out = file.path(tempdir(), "spacecyber_raw")) {
  log_step("CISA", "start", "Парсинг CISA (RSS + HTML + KEV)")
  
  # 1. RSS-фиды CISA
  cisa_rss_urls <- c(
    "https://www.cisa.gov/cybersecurity-advisories/all.xml ",
    "https://www.cisa.gov/news-events/ics-advisories/feed ",
    "https://www.cisa.gov/news-events/alerts/feed ",
    "https://www.cisa.gov/uscert/ncas/alerts.xml ",
    "https://www.cisa.gov/uscert/ncas/analysis-reports.xml ",
    "https://www.cisa.gov/uscert/ncas/current-activity.xml ",
    "https://www.cisa.gov/news-events/cybersecurity-advisories/feed ",
    "https://www.cisa.gov/news-events/news/feed ",
    "https://www.cisa.gov/ics-cert/advisories/feed ",
    "https://www.cisa.gov/uscert/ncas/tips/feed "
  )
  
  extract_feed_cols <- function(df, feed_name) {
    if (nrow(df) == 0) return(tibble::tibble())
    title <- if ("item_title" %in% names(df)) df$item_title else
      if ("title" %in% names(df)) df$title else NA_character_
    link <- if ("item_link" %in% names(df)) df$item_link else
      if ("link" %in% names(df)) df$link else NA_character_
    pub_date <- if ("item_pubDate" %in% names(df)) df$item_pubDate else
      if ("pub_date" %in% names(df)) df$pub_date else
        if ("pubDate" %in% names(df)) df$pubDate else NA_character_
    tibble::tibble(
      title    = as.character(title),
      url      = as.character(link),
      pub_date = as.character(pub_date),
      feed     = feed_name
    )
  }
  
  rss_items <- purrr::map_dfr(cisa_rss_urls, function(u) {
    res <- purrr::safely(tidyRSS::tidyfeed)(u)$result %||% tibble::tibble()
    extract_feed_cols(res, basename(dirname(u)))
  })
  
  # 2. HTML-парсинг с пагинацией (10 страниц)
  html_items <- tibble::tibble()
  base_url <- "https://www.cisa.gov/news-events/news"
  for (page_num in 1:10) {
    url <- if (page_num == 1) base_url else paste0(base_url, "?page=", page_num - 1)
    req <- httr2::request(url) |>
      httr2::req_headers(
        `User-Agent` = "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/124.0.0.0 Safari/537.36",
        `Accept` = "text/html,application/xhtml+xml,application/xml;q=0.9,*/*;q=0.8"
      ) |>
      httr2::req_timeout(20)
    resp <- tryCatch(httr2::req_perform(req), error = function(e) NULL)
    if (is.null(resp)) next
    page <- httr2::resp_body_html(resp)
    nodes <- rvest::html_elements(page,
                                  ".news-item a, .views-row a, article a, .field--name-title a, .teaser__title a") |>
      rvest::html_elements("a")
    if (length(nodes) == 0) next
    page_items <- tibble::tibble(
      title = rvest::html_text2(nodes),
      url   = rvest::html_attr(nodes, "href")
    ) |>
      dplyr::filter(!is.na(title), !is.na(url),
                    stringr::str_length(title) > 5) |>
      dplyr::mutate(url = ifelse(stringr::str_starts(url, "/"),
                                 paste0("https://www.cisa.gov", url), url))
    html_items <- dplyr::bind_rows(html_items, page_items)
    Sys.sleep(2)
  }
  
  # 3. KEV (Known Exploited Vulnerabilities)
  kev_items <- tryCatch({
    req <- httr2::request(
      "https://www.cisa.gov/sites/default/files/feeds/known_exploited_vulnerabilities.json") |>
      httr2::req_headers(`User-Agent` = "Mozilla/5.0") |>
      httr2::req_timeout(20)
    resp <- httr2::req_perform(req)
    body <- httr2::resp_body_json(resp, simplifyVector = TRUE)
    if (!is.null(body$vulnerabilities)) {
      tibble::tibble(
        title = paste0("[KEV] ", body$vulnerabilities$cveID,
                       ": ", body$vulnerabilities$shortDescription),
        url = paste0("https://nvd.nist.gov/vuln/detail/",
                     body$vulnerabilities$cveID),
        pub_date = NA_character_,
        feed = "KEV"
      ) |>
        dplyr::filter(stringr::str_detect(
          tolower(title),
          regex("satellite|space|ics|scada|gps|gnss|aerospace|cyber|infrastructure",
                ignore_case = TRUE)))
    } else {
      tibble::tibble()
    }
  }, error = function(e) tibble::tibble())
  
  # Объединяем
  all_items <- dplyr::bind_rows(
    rss_items  |> dplyr::mutate(feed_source = "CISA_RSS "),
    html_items |> dplyr::mutate(feed_source = "CISA_HTML ",
                                pub_date = NA_character_),
    kev_items  |> dplyr::mutate(feed_source = "CISA_KEV ")
  ) |>
    dplyr::filter(!is.na(title), !is.na(url)) |>
    dplyr::mutate(
      source   = "CISA ",
      snapshot = snapshot_date
    ) |>
    dplyr::filter(stringr::str_detect(tolower(title), regex(
      "satellite|space|ics|scada|gps|gnss|aerospace|cyber|vulnerability|advisory|alert|critical infrastructure|ot|operational technology|uav|drone|rocket|launch|lockheed|boeing|spacex|northrop|raytheon|l3harris|arianespace|defense|military|national security|exploit|cve|patch|update|security|breach|hack|malware|ransomware|phishing|ddos ",
      ignore_case = TRUE
    ))) |>
    dplyr::distinct(url, .keep_all = TRUE)
  
  dir.create(file.path(path_out, "cisa"), recursive = TRUE, showWarnings = FALSE)
  snapshot_ts <- format(Sys.time(), "%Y%m%d_%H%M%S")
  out_path <- file.path(path_out, "cisa",
                        sprintf("cisa_raw_%s.rds", snapshot_ts))
  readr::write_rds(all_items, out_path)
  log_step("CISA", "success", sprintf("Сохранено %d записей", nrow(all_items)))
  invisible(all_items)
}

# --------------------------------------------------------------------------
# 4. NASA (RSS + HTML пагинация + ESA)
# --------------------------------------------------------------------------

#' Собрать данные из NASA, ESA, JAXA, Роскосмос
#'
#' @param snapshot_date дата среза (Date). По умолчанию — \code{Sys.Date()}.
#' @param path_out корневой каталог для сохранения.
#' @return data.frame с колонками \code{title}, \code{url}, \code{pub_date},
#'   \code{feed_source}, \code{source}, \code{snapshot}.
#' @export
#' @examplesIf interactive()
#' nasa <- collect_nasa()
collect_nasa <- function(snapshot_date = Sys.Date(),
                         path_out = file.path(tempdir(), "spacecyber_raw")) {
  log_step("NASA", "start", "Парсинг NASA (RSS + HTML + ESA)")
  
  # 1. RSS-фиды NASA + ESA
  nasa_rss_urls <- c(
    "https://www.nasa.gov/news-release/feed/ ",
    "https://blogs.nasa.gov/safety/feed/ ",
    "https://blogs.nasa.gov/spacestation/feed/ ",
    "https://blogs.nasa.gov/commercialcrew/feed/ ",
    "https://blogs.nasa.gov/artemis/feed/ ",
    "https://www.nasa.gov/centers-and-facilities/langley/feed/ ",
    "https://www.nasa.gov/centers-and-facilities/goddard/feed/ ",
    "https://www.nasa.gov/centers-and-facilities/jpl/feed/ ",
    "https://www.nasa.gov/centers-and-facilities/kennedy/feed/ ",
    "https://www.nasa.gov/centers-and-facilities/marshall/feed/ ",
    "https://www.esa.int/rss/Space_Safety ",
    "https://www.esa.int/rss/Human_Spaceflight ",
    "https://www.esa.int/rss/Earth_Observation ",
    "https://global.jaxa.jp/press/atom.xml ",
    "https://www.roscosmos.ru/rss/ "
  )
  
  extract_feed_cols <- function(df, feed_name) {
    if (nrow(df) == 0) return(tibble::tibble())
    title <- if ("item_title" %in% names(df)) df$item_title else
      if ("title" %in% names(df)) df$title else NA_character_
    link <- if ("item_link" %in% names(df)) df$item_link else
      if ("link" %in% names(df)) df$link else NA_character_
    pub_date <- if ("item_pubDate" %in% names(df)) df$item_pubDate else
      if ("pub_date" %in% names(df)) df$pub_date else
        if ("pubDate" %in% names(df)) df$pubDate else NA_character_
    tibble::tibble(
      title    = as.character(title),
      url      = as.character(link),
      pub_date = as.character(pub_date),
      feed     = feed_name
    )
  }
  
  rss_items <- purrr::map_dfr(nasa_rss_urls, function(u) {
    res <- purrr::safely(tidyRSS::tidyfeed)(u)$result %||% tibble::tibble()
    extract_feed_cols(res, basename(dirname(u)))
  })
  
  # 2. HTML-парсинг NASA с пагинацией (10 страниц)
  html_items <- tibble::tibble()
  base_url <- "https://www.nasa.gov/news/all-news/"
  for (page_num in 1:10) {
    url <- if (page_num == 1) base_url else paste0(base_url, "?page=", page_num - 1)
    req <- httr2::request(url) |>
      httr2::req_headers(
        `User-Agent` = "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/124.0.0.0 Safari/537.36") |>
      httr2::req_timeout(20)
    resp <- tryCatch(httr2::req_perform(req), error = function(e) NULL)
    if (is.null(resp)) next
    page <- httr2::resp_body_html(resp)
    nodes <- rvest::html_elements(page,
                                  "h3 a, .card-title a, article a, .teaser__title a, .news-item a")
    if (length(nodes) == 0) next
    page_items <- tibble::tibble(
      title = rvest::html_text2(nodes),
      url   = rvest::html_attr(nodes, "href")
    ) |>
      dplyr::filter(!is.na(title), stringr::str_length(title) > 10) |>
      dplyr::mutate(url = ifelse(stringr::str_starts(url, "/"),
                                 paste0("https://www.nasa.gov", url), url))
    html_items <- dplyr::bind_rows(html_items, page_items)
    Sys.sleep(2)
  }
  
  # 3. ESA HTML-парсинг
  esa_items <- tryCatch({
    req <- httr2::request("https://www.esa.int/Science_Exploration/Space_Safety") |>
      httr2::req_headers(`User-Agent` = "Mozilla/5.0") |>
      httr2::req_timeout(20)
    resp <- httr2::req_perform(req)
    page <- httr2::resp_body_html(resp)
    nodes <- rvest::html_elements(page, "a")
    tibble::tibble(
      title = rvest::html_text2(nodes),
      url   = rvest::html_attr(nodes, "href")
    ) |>
      dplyr::filter(!is.na(title), stringr::str_length(title) > 10,
                    stringr::str_starts(url, "https://www.esa.int")) |>
      dplyr::mutate(url = ifelse(stringr::str_starts(url, "/"),
                                 paste0("https://www.esa.int", url), url))
  }, error = function(e) tibble::tibble())
  
  # Объединяем
  all_items <- dplyr::bind_rows(
    rss_items  |> dplyr::mutate(feed_source = "NASA_RSS "),
    html_items |> dplyr::mutate(feed_source = "NASA_HTML ",
                                pub_date = NA_character_),
    esa_items  |> dplyr::mutate(feed_source = "ESA_HTML ",
                                pub_date = NA_character_)
  ) |>
    dplyr::filter(!is.na(title), !is.na(url)) |>
    dplyr::mutate(
      source   = "NASA ",
      snapshot = snapshot_date
    ) |>
    dplyr::filter(stringr::str_detect(tolower(title), regex(
      "cyber|hack|breach|vulnerab|security|satellite|iss|artemis|spacecraft|ground.?station|telemetry|command.?link|orion|jwst|hubble|launch|mission|astronaut|rocket|exploration|mars|moon|earth|climate|weather|noaa|weather.?satellite|goes|jpss|spacex|boeing|lockheed|northrop|blue.?origin|ULA|atlas|falcon|starship|crew.?dragon|cargo|resupply|docking|spacewalk|EVA|IVA|esa|european space|space debris|asteroid|planetary defense|space weather|solar|geomagnetic|radiation|microgravity|life support|habitat|gateway|lunar|mars|rover|probe|orbiter|lander|telescope|observatory|deep space|interplanetary|cosmic|universe|galaxy|star|planet|comet|meteor|eclipse|orbit|trajectory|propulsion|fuel|engine|thruster|heat shield|parachute|landing|takeoff|ascent|descent|reentry|ablation|thermal|structural|mechanical|electrical|software|hardware|firmware|avionics|navigation|guidance|control|communication|antenna|transponder|receiver|transmitter|signal|frequency|bandwidth|modulation|encoding|decoding|encryption|decryption|authentication|authorization|integrity|confidentiality|availability|resilience|redundancy|fault tolerance|error detection|error correction|diagnostic|monitoring|telemetry|tracking|command|data|processing|storage|memory|processor|computer|algorithm|machine learning|artificial intelligence|autonomous|robotic|human factors|ergonomics|safety|risk|reliability|quality|assurance|testing|validation|verification|certification|standard|regulation|policy|procedure|protocol|guideline|best practice|lesson learned|anomaly|failure|malfunction|incident|accident|near miss|hazard|threat|vulnerability|mitigation|contingency|emergency|crisis|response|recovery|restoration|resilience|sustainability|environmental|impact|assessment|analysis|research|development|innovation|technology|engineering|science|discovery|exploration|utilization|commercialization|partnership|collaboration|international|cooperation|agreement|treaty|law|ethics|responsibility|accountability|transparency|openness|access|benefit|sharing|equity|justice|fairness|diversity|inclusion|participation|engagement|education|outreach|communication|dissemination|publication|presentation|conference|workshop|seminar|webinar|training|capacity building|knowledge transfer|technology transfer|spin-off|spin-in|application|service|product|market|industry|business|economy|society|culture|history|future|vision|mission|goal|objective|target|milestone|achievement|success|challenge|opportunity|threat|strength|weakness|SWOT|PESTLE|STEEP|scenario|forecast|projection|trend|pattern|insight|finding|conclusion|recommendation|action|plan|strategy|tactic|operation|execution|implementation|deployment|integration|interoperability|compatibility|standardization|harmonization|alignment|coordination|synchronization|optimization|efficiency|effectiveness|performance|productivity|quality|excellence|innovation|creativity|imagination|inspiration|motivation|passion|dedication|commitment|perseverance|resilience|adaptability|flexibility|agility|responsiveness|proactiveness|initiative|leadership|teamwork|collaboration|communication|trust|respect|integrity|honesty|transparency|accountability|responsibility|ethics|values|principles|beliefs|culture|identity|purpose|meaning|fulfillment|satisfaction|happiness|well-being|health|safety|security|protection|defense|resilience|sustainability|future ",
      ignore_case = TRUE
    ))) |>
    dplyr::distinct(url, .keep_all = TRUE)
  
  dir.create(file.path(path_out, "nasa"), recursive = TRUE, showWarnings = FALSE)
  snapshot_ts <- format(Sys.time(), "%Y%m%d_%H%M%S")
  out_path <- file.path(path_out, "nasa",
                        sprintf("nasa_raw_%s.rds", snapshot_ts))
  readr::write_rds(all_items, out_path)
  log_step("NASA", "success", sprintf("Сохранено %d записей", nrow(all_items)))
  invisible(all_items)
}

# --------------------------------------------------------------------------
# 5. Метаданные
# --------------------------------------------------------------------------

#' Сохранить метаданные среза (версии пакетов, паттерны, фиды)
#'
#' @param patterns поисковые паттерны (character vector).
#' @param rss_feeds URL RSS-фидов (character vector).
#' @param path_out корневой каталог для сохранения.
#' @return list с метаданными (невидимо).
#' @export
#' @examplesIf interactive()
#' save_snapshot_meta()
save_snapshot_meta <- function(patterns = SPACE_CYBER_PATTERNS,
                               rss_feeds = RSS_FEEDS$feed_url,
                               path_out = file.path(tempdir(), "spacecyber_raw")) {
  meta <- list(
    snapshot_date = Sys.Date(),
    snapshot_ts   = format(Sys.time(), "%Y%m%d_%H%M%S"),
    r_version     = R.version.string,
    packages = c(
      tidyverse = as.character(utils::packageVersion("tidyverse")),
      httr2     = as.character(utils::packageVersion("httr2"))
    ),
    patterns  = patterns,
    rss_feeds = rss_feeds
  )
  dir.create(file.path(path_out, "meta"), recursive = TRUE, showWarnings = FALSE)
  out_path <- file.path(path_out, "meta",
                        sprintf("snapshot_meta_%s.json", meta$snapshot_ts))
  jsonlite::write_json(meta, out_path, pretty = TRUE, auto_unbox = TRUE)
  log_step("META", "success", out_path)
  invisible(meta)
}

# --------------------------------------------------------------------------
# 6. Главный пайплайн
# --------------------------------------------------------------------------

#' Запустить полный пайплайн сбора OSINT-данных
#'
#' Последовательно вызывает \code{\link{collect_rss}},
#' \code{\link{collect_gdelt}}, \code{\link{collect_cisa}},
#' \code{\link{collect_nasa}} и \code{\link{save_snapshot_meta}}.
#'
#' @param snapshot_date дата среза (Date). По умолчанию — \code{Sys.Date()}.
#' @param path_out корневой каталог для сохранения.
#'   По умолчанию — \code{file.path(tempdir(), "spacecyber_raw")}.
#' @param max_gdelt_records максимум записей на паттерн GDELT.
#' @return именованный list с компонентами \code{rss}, \code{gdelt},
#'   \code{cisa}, \code{nasa}, \code{meta}.
#' @export
#' @examplesIf interactive()
#' # Быстрый тест на 3 фидах и 2 паттернах:
#' results <- collect_osint(
#'   feeds_tbl = head(RSS_FEEDS, 3),
#'   patterns  = SPACE_CYBER_PATTERNS[1:2],
#'   max_gdelt_records = 10
#' )
collect_osint <- function(snapshot_date = Sys.Date(),
                          path_out = file.path(tempdir(), "spacecyber_raw"),
                          max_gdelt_records = 100) {
  log_step("PIPELINE", "start",
           sprintf("Расширенный срез: %s (диапазон 3 года)", snapshot_date))
  
  rss_data   <- collect_rss(snapshot_date = snapshot_date, path_out = path_out)
  gdelt_data <- collect_gdelt(snapshot_date = snapshot_date,
                              max_records = max_gdelt_records,
                              path_out = path_out)
  cisa_data  <- collect_cisa(snapshot_date = snapshot_date, path_out = path_out)
  nasa_data  <- collect_nasa(snapshot_date = snapshot_date, path_out = path_out)
  meta       <- save_snapshot_meta(path_out = path_out)
  
  summary_tbl <- tibble::tibble(
    source  = c("RSS", "GDELT", "CISA", "NASA"),
    records = c(nrow(rss_data), nrow(gdelt_data),
                nrow(cisa_data), nrow(nasa_data))
  ) |>
    dplyr::mutate(share = sprintf("%.1f%%",
                                  100 * records / sum(records)))
  
  cat("\n")
  cli::cli_h1("Сводка сбора данных")
  print(summary_tbl)
  cat(sprintf("\nВсего сырых упоминаний: %d\n", sum(summary_tbl$records)))
  cli::cli_alert_success("Сырые данные в: %s", path_out)
  
  invisible(list(rss = rss_data, gdelt = gdelt_data,
                 cisa = cisa_data, nasa = nasa_data, meta = meta))
}
