# ============================================================================
# R/06_eda_and_viz.R
# Разведочный анализ (EDA) и визуализация верифицированной базы инцидентов
# ============================================================================

#' @importFrom dplyr filter mutate transmute count arrange slice_head
#'   distinct n_distinct dense_rank select summarise
#' @importFrom ggplot2 ggplot aes geom_col geom_text scale_x_date
#'   scale_y_continuous scale_fill_gradientn labs theme_minimal theme
#'   element_rect element_text margin expansion
#' @importFrom stringr str_detect str_wrap
#' @importFrom scales percent
#' @importFrom readr read_rds
#' @importFrom cli cli_h1 cli_h2 cli_alert_info cli_alert_success
#' @importFrom utils head flush.console
#' @importFrom graphics title
#' @keywords internal
"_PACKAGE"

# --------------------------------------------------------------------------
# Вспомогательные функции (не экспортируются)
# --------------------------------------------------------------------------

#' Тема для графиков
#' @noRd
chart_theme <- function() {
  chart_blue   <- "#286AF0"
  chart_ink    <- "#15223B"
  chart_muted  <- "#52627A"
  chart_grid   <- "#E9EDF5"
  
  theme_minimal(base_size = 12) +
    theme(
      plot.background = element_rect(fill = "white", colour = NA),
      plot.margin = margin(24, 32, 20, 26),
      plot.title.position = "plot",
      plot.caption.position = "plot",
      plot.title = element_text(face = "bold", colour = chart_ink, size = 21,
                                margin = margin(b = 7)),
      plot.subtitle = element_text(colour = chart_muted, size = 11,
                                   margin = margin(b = 21)),
      plot.caption = element_text(hjust = 0, colour = chart_muted, size = 10,
                                  margin = margin(t = 14)),
      axis.title.x = element_text(colour = chart_muted, margin = margin(t = 10)),
      axis.text = element_text(colour = chart_muted),
      axis.text.x = element_text(margin = margin(t = 7)),
      axis.text.y = element_text(margin = margin(r = 9), lineheight = 0.95),
      panel.grid.major = element_line(colour = chart_grid, linewidth = 0.4),
      panel.grid.minor = element_blank()
    )
}

#' Подпись об исключённых записях
#' @noRd
excluded_caption <- function(n, n_total, description) {
  share <- if (n_total > 0) 100 * n / n_total else 0
  sprintf("Не показано: %d (%.1f%%) — %s.", n, share, description)
}

#' Сохранение графика
#' @noRd
save_figure <- function(filename, plot, height, figures_dir) {
  destination <- file.path(figures_dir, filename)
  rendered <- tempfile(
    pattern = paste0(tools::file_path_sans_ext(filename), "-"),
    tmpdir = figures_dir,
    fileext = ".png"
  )
  on.exit(unlink(rendered))
  ggplot2::ggsave(rendered, plot, width = 10, height = height, dpi = 300,
                  bg = "white", type = "cairo")
  if (!suppressWarnings(file.rename(rendered, destination))) {
    on.exit(NULL)
    message("Не удалось заменить ", destination,
            ". Новый график сохранён в ", rendered)
  }
}

#' Функция для ранжированных столбчатых диаграмм
#' @noRd
ranked_bars <- function(data, category, title, subtitle, caption, n_total) {
  data <- data |>
    dplyr::arrange(dplyr::desc(n), {{ category }}) |>
    dplyr::mutate(
      category = factor({{ category }}, levels = rev({{ category }})),
      colour_position = (dplyr::dense_rank(dplyr::desc(n)) - 1) / 
        max(dplyr::n_distinct(n) - 1, 1)
    )
  
  ggplot2::ggplot(data, ggplot2::aes(n, category)) +
    ggplot2::geom_col(ggplot2::aes(fill = colour_position), width = 0.66, 
                      show.legend = FALSE) +
    ggplot2::geom_text(ggplot2::aes(label = value_label), hjust = -0.16, 
                       size = 3.8, fontface = "bold", colour = "#15223B") +
    ggplot2::scale_fill_gradientn(colours = c("#234ED0", "#367CF1", "#80AFE9"), 
                                  limits = c(0, 1)) +
    ggplot2::scale_y_discrete(labels = function(labels) 
      stringr::str_wrap(labels, width = 31)) +
    ggplot2::scale_x_continuous(
      breaks = function(limits) {
        ticks <- pretty(limits, n = 5)
        ticks[ticks >= 0 & ticks == floor(ticks)]
      },
      expand = ggplot2::expansion(mult = c(0, 0.25))
    ) +
    ggplot2::labs(title = title, subtitle = subtitle, caption = caption,
                  x = "Количество инцидентов", y = NULL) +
    chart_theme() +
    ggplot2::theme(panel.grid.major.y = element_blank())
}

# --------------------------------------------------------------------------
# Главная функция пайплайна
# --------------------------------------------------------------------------

#' Разведочный анализ и визуализация верифицированных инцидентов
#'
#' Генерирует 4 графика: динамика по месяцам, векторы атак, категории целей,
#' сегменты космических систем.
#'
#' @param path_in каталог с файлом \code{incidents_verified_v1.rds}.
#'   По умолчанию — \code{file.path(tempdir(), "spacecyber_processed")}.
#' @param path_out каталог для сохранения графиков.
#'   По умолчанию — \code{file.path(tempdir(), "spacecyber_output", "figures")}.
#' @return list с путями к созданным графикам (невидимо).
#' @export
#' @examplesIf interactive()
#' # После export_db():
#' plot_eda()
plot_eda <- function(path_in = file.path(tempdir(), "spacecyber_processed"),
                     path_out = file.path(tempdir(), "spacecyber_output", "figures")) {
  dir.create(path_out, recursive = TRUE, showWarnings = FALSE)
  
  db_path <- file.path(path_in, "incidents_verified_v1.rds")
  if (!file.exists(db_path)) {
    cli::cli_abort("Файл incidents_verified_v1.rds не найден: {db_path}. Запустите verify_merge_label() и export_db().")
  }
  
  db <- readr::read_rds(db_path)
  
  # Fallback на старые данные, если категоризация целей ещё не выполнена
  if (!"target_category" %in% names(db)) {
    db$target_category <- ifelse(db$target == "Unknown", "Неизвестно", "Другое")
  }
  
  cli::cli_alert_info("Загружено {nrow(db)} верифицированных инцидентов для анализа")
  
  # 0.1. Диагностика нераспознанных значений
  n_total <- nrow(db)
  n_unknown_target <- sum(db$target_category == "Неизвестно")
  n_unclassified_vector <- sum(db$vector == "Unclassified")
  n_unknown_segment <- sum(db$segment == "Unknown Segment" | 
                             db$segment == "Unknown Segment (Geopolitical Target)")
  pct_unknown_target <- round(100 * n_unknown_target / n_total, 1)
  pct_unclassified_vector <- round(100 * n_unclassified_vector / n_total, 1)
  pct_unknown_segment <- round(100 * n_unknown_segment / n_total, 1)
  
  cli::cli_h1("Диагностика распознавания")
  cli::cli_alert_info("Неизвестно категорий целей: {n_unknown_target} ({pct_unknown_target}%)")
  cli::cli_alert_info("Unclassified векторов: {n_unclassified_vector} ({pct_unclassified_vector}%)")
  cli::cli_alert_info("Unknown сегментов: {n_unknown_segment} ({pct_unknown_segment}%)")
  
  n_fully_recognized <- sum(db$target_category != "Неизвестно" & 
                              db$vector != "Unclassified" &
                              !stringr::str_detect(db$segment, "^Unknown"))
  cli::cli_alert_success("Полностью распознанных инцидентов: {n_fully_recognized} ({round(100 * n_fully_recognized / n_total, 1)}%)")
  
  # 1. Ключевые метрики (KPI)
  cli::cli_h1("Ключевые метрики (для Executive Summary)")
  cli::cli_alert_info("Всего верифицированных инцидентов: {n_total}")
  cli::cli_alert_info("Уникальных категорий целей (распознанных): {length(unique(db$target_category[db$target_category != 'Неизвестно']))}")
  cli::cli_alert_info("Уникальных распознанных векторов: {length(unique(db$vector[db$vector != 'Unclassified']))}")
  cli::cli_alert_info("Период наблюдения: {min(db$year_month, na.rm = TRUE)} - {max(db$year_month, na.rm = TRUE)}")
  cli::cli_alert_info("Максимальный медиа-охват одного инцидента: {max(db$n_sources)} источников")
  cli::cli_alert_success("Доля полностью распознанных инцидентов: {round(100 * n_fully_recognized / n_total, 1)}%")
  
  # 1. Динамика по месяцам публикации
  cli::cli_h2("1. Генерация графика: Динамика инцидентов")
  timeline <- db |>
    dplyr::transmute(month = as.Date(paste0(year_month, "-01"), format = "%Y-%m-%d")) |>
    dplyr::filter(!is.na(month)) |>
    dplyr::count(month)
  
  timeline_peaks <- timeline |>
    dplyr::arrange(dplyr::desc(n), dplyr::desc(month)) |>
    dplyr::slice_head(n = 2)
  
  timeline_span <- if (nrow(timeline) > 1) as.numeric(diff(range(timeline$month))) else 0
  timeline_interval <- if (timeline_span > 365 * 6) {
    "2 years"
  } else if (timeline_span > 365 * 2) {
    "1 year"
  } else if (timeline_span > 180) {
    "3 months"
  } else {
    "1 month"
  }
  
  p_timeline <- ggplot2::ggplot(timeline, ggplot2::aes(month, n)) +
    ggplot2::geom_col(fill = "#286AF0", width = 23) +
    ggplot2::geom_text(data = timeline_peaks, ggplot2::aes(label = n), 
                       hjust = 1, vjust = -0.55, nudge_x = -12,
                       size = 4, fontface = "bold", colour = "#15223B") +
    ggplot2::scale_x_date(
      date_breaks = timeline_interval,
      date_labels = if (timeline_span > 365 * 2) "%Y" else "%m.%Y",
      expand = ggplot2::expansion(mult = 0.025, add = 32)
    ) +
    ggplot2::scale_y_continuous(
      transform = "sqrt",
      breaks = c(0, 1, 5, 10, 25, 50, 100, 200, 400, 800),
      expand = ggplot2::expansion(mult = c(0, 0.16))
    ) +
    ggplot2::labs(
      title = "1. Динамика инцидентов по месяцам",
      subtitle = "Верифицированные записи по месяцу публикации в OSINT-корпусе",
      x = "Дата публикации",
      y = "Количество инцидентов (шкала √)",
      caption = excluded_caption(n_total - sum(timeline$n), n_total, 
                                 "месяц публикации неизвестен")
    ) +
    chart_theme() +
    ggplot2::theme(
      axis.title.y = element_text(colour = "#52627A", margin = margin(r = 12)),
      panel.grid.major.x = element_blank()
    )
  
  save_figure("fig1_timeline.png", p_timeline, height = 4.8, figures_dir = path_out)
  
  # 2. Векторы атак
  cli::cli_h2("2. Генерация графика: Векторы атак")
  db_vectors <- db |>
    dplyr::filter(vector != "Unclassified") |>
    dplyr::count(vector) |>
    dplyr::mutate(value_label = as.character(n))
  
  p_vectors <- ranked_bars(
    db_vectors, vector,
    "2. Векторы атак",
    "Количество инцидентов по распознанным векторам",
    excluded_caption(n_unclassified_vector, n_total, "вектор не классифицирован"),
    n_total
  )
  save_figure("fig2_vectors.png", p_vectors, 
              height = max(4.6, 2.35 + 0.4 * nrow(db_vectors)), 
              figures_dir = path_out)
  
  # 3. Категории целей инцидентов
  cli::cli_h2("3. Генерация графика: Категории целей")
  db_targets <- db |>
    dplyr::filter(target_category != "Неизвестно") |>
    dplyr::count(target_category, sort = TRUE) |>
    dplyr::mutate(value_label = as.character(n))
  
  p_targets <- ranked_bars(
    db_targets, target_category,
    "3. Категории целей инцидентов",
    "Распределение по категориям таксономии среди распознанных целей",
    excluded_caption(n_unknown_target, n_total, "категория цели не распознана"),
    n_total
  )
  save_figure("fig3_targets.png", p_targets, 
              height = max(4.6, 2.35 + 0.4 * nrow(db_targets)), 
              figures_dir = path_out)
  
  # 4. Сегменты
  cli::cli_h2("4. Генерация графика: Сегменты космических систем")
  db_segments <- db |>
    dplyr::filter(!stringr::str_detect(segment, "^Unknown")) |>
    dplyr::count(segment) |>
    dplyr::mutate(value_label = sprintf("%d (%s)", n, scales::percent(n / sum(n), accuracy = 0.1)))
  
  p_segments <- ranked_bars(
    db_segments, segment,
    "4. Инциденты по сегментам",
    "Доли рассчитаны среди записей с распознанным сегментом",
    excluded_caption(sum(stringr::str_detect(db$segment, "^Unknown")), n_total, 
                     "сегмент не распознан"),
    n_total
  )
  save_figure("fig4_segments.png", p_segments, 
              height = max(4.6, 2.35 + 0.4 * nrow(db_segments)), 
              figures_dir = path_out)
  
  # 6. Таблица Топ-5 инцидентов
  cli::cli_h1("Сводная таблица: Топ-5 распознанных инцидентов по охвату СМИ")
  db_top <- db |>
    dplyr::filter(target_category != "Неизвестно", vector != "Unclassified") |>
    dplyr::select(target_category, vector, segment, year_month, n_sources, sources_list) |>
    dplyr::arrange(dplyr::desc(n_sources)) |>
    utils::head(5) |>
    dplyr::mutate(
      target_category = stringr::str_wrap(target_category, width = 35),
      vector = stringr::str_wrap(vector, width = 30)
    )
  
  if (nrow(db_top) > 0) {
    print(db_top, n = 5, width = Inf)
  } else {
    cli::cli_alert_warning("Нет полностью распознанных инцидентов для отображения")
  }
  
  n_top_excluded <- n_total - nrow(db |> dplyr::filter(target_category != "Неизвестно", 
                                                       vector != "Unclassified"))
  cli::cli_alert_info("Из таблицы исключено {n_top_excluded} инцидентов с Unknown/Unclassified")
  
  # 7. Дополнительная таблица: нераспознанные инциденты
  cli::cli_h1("Справка: Нераспознанные инциденты (для экспертной разметки)")
  db_unrecognized <- db |>
    dplyr::filter(target_category == "Неизвестно" | vector == "Unclassified") |>
    dplyr::select(target_category, target, vector, segment, year_month, 
                  n_mentions, n_sources) |>
    dplyr::arrange(dplyr::desc(n_sources))
  
  if (nrow(db_unrecognized) > 0) {
    cli::cli_alert_info("Всего нераспознанных инцидентов: {nrow(db_unrecognized)}")
    cli::cli_alert_info("Топ-10 по медиа-охвату:")
    print(utils::head(db_unrecognized, 10), n = 10, width = Inf)
  } else {
    cli::cli_alert_success("Нераспознанных инцидентов не найдено")
  }
  
  # 8. Финальная сводка
  cli::cli_alert_success("Все графики сохранены в директории: {path_out}")
  cli::cli_alert_success("Готово к использованию в Quarto-отчёте и научной статье (IMRAD)")
  
  invisible(list(
    timeline  = file.path(path_out, "fig1_timeline.png"),
    vectors   = file.path(path_out, "fig2_vectors.png"),
    targets   = file.path(path_out, "fig3_targets.png"),
    segments  = file.path(path_out, "fig4_segments.png")
  ))
}
