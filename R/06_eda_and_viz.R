# ============================================================================
# R/06_eda_and_viz.R
# Разведочный анализ (EDA) и визуализация верифицированной базы инцидентов
# ============================================================================
# Изменения:
# 1. Нераспознанные значения (Unknown/Unclassified/Unknown Segment) убраны из топов
# 2. Добавлены примечания внизу графиков с количеством исключённых записей
# 3. KPI включает процент нераспознанных
# 4. График целей строится по категориям (target_category) из таксономии
# ============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(ggplot2)
  library(stringr)
})

# ----------------------------------------------------------------------------
# 0. Конфигурация и загрузка данных
# ----------------------------------------------------------------------------

PROCESSED_DIR <- "data/processed"
OUTPUT_DIR    <- "output"
FIGURES_DIR   <- file.path(OUTPUT_DIR, "figures")
dir.create(FIGURES_DIR, recursive = TRUE, showWarnings = FALSE)

db_path <- file.path(PROCESSED_DIR, "incidents_verified_v1.rds")

if (!file.exists(db_path)) {
  stop("Файл incidents_verified_v1.rds не найден. Запустите R/03_verify_and_merge.R и R/05_export_db.R")
}

db <- readRDS(db_path)

# Fallback на старые данные, если категоризация целей ещё не выполнена
if (!"target_category" %in% names(db)) {
  db$target_category <- ifelse(db$target == "Unknown", "Неизвестно", "Другое")
}

cat(sprintf("Загружено %d верифицированных инцидентов для анализа\n\n", nrow(db)))

# ----------------------------------------------------------------------------
# 0.1. Диагностика нераспознанных значений
# ----------------------------------------------------------------------------

n_total <- nrow(db)
n_unknown_target <- sum(db$target_category == "Неизвестно")
n_unclassified_vector <- sum(db$vector == "Unclassified")
n_unknown_segment <- sum(db$segment == "Unknown Segment" | db$segment == "Unknown Segment (Geopolitical Target)")

pct_unknown_target <- round(100 * n_unknown_target / n_total, 1)
pct_unclassified_vector <- round(100 * n_unclassified_vector / n_total, 1)
pct_unknown_segment <- round(100 * n_unknown_segment / n_total, 1)

cat("=== ДИАГНОСТИКА РАСПОЗНАВАНИЯ ===\n")
cat(sprintf("  Неизвестно категорий целей: %d (%.1f%%)\n", n_unknown_target, pct_unknown_target))
cat(sprintf("  Unclassified векторов: %d (%.1f%%)\n", n_unclassified_vector, pct_unclassified_vector))
cat(sprintf("  Unknown сегментов: %d (%.1f%%)\n", n_unknown_segment, pct_unknown_segment))
cat(sprintf("  Полностью распознанных инцидентов: %d (%.1f%%)\n\n",
            sum(db$target_category != "Неизвестно" & db$vector != "Unclassified" &
                  !str_detect(db$segment, "^Unknown")),
            100 * sum(db$target_category != "Неизвестно" & db$vector != "Unclassified" &
                        !str_detect(db$segment, "^Unknown")) / n_total))

# ----------------------------------------------------------------------------
# 1. Ключевые метрики (KPI) для Executive Summary
# ----------------------------------------------------------------------------

cat("=== КЛЮЧЕВЫЕ МЕТРИКИ (для Executive Summary) ===\n")
cat(sprintf("- Всего верифицированных инцидентов: %d\n", n_total))
cat(sprintf("- Уникальных категорий целей (распознанных): %d\n",
            length(unique(db$target_category[db$target_category != "Неизвестно"]))))
cat(sprintf("- Уникальных распознанных векторов: %d\n",
            length(unique(db$vector[db$vector != "Unclassified"]))))
cat(sprintf("- Период наблюдения: %s - %s\n",
            min(db$year_month, na.rm = TRUE), max(db$year_month, na.rm = TRUE)))
cat(sprintf("- Максимальный медиа-охват одного инцидента: %d источников\n",
            max(db$n_sources)))
cat(sprintf("- Доля полностью распознанных инцидентов: %.1f%%\n\n",
            100 * sum(db$target_category != "Неизвестно" & db$vector != "Unclassified" &
                        !str_detect(db$segment, "^Unknown")) / n_total))


chart_blue <- "#286AF0"
chart_ink <- "#15223B"
chart_muted <- "#52627A"
chart_grid <- "#E9EDF5"

chart_theme <- theme_minimal(base_size = 12) +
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

excluded_caption <- function(n, description) {
  share <- if (n_total > 0) 100 * n / n_total else 0
  sprintf("Не показано: %d (%.1f%%) — %s.", n, share, description)
}

save_figure <- function(filename, plot, height) {
  destination <- file.path(FIGURES_DIR, filename)
  rendered <- tempfile(
    pattern = paste0(tools::file_path_sans_ext(filename), "-"),
    tmpdir = FIGURES_DIR,
    fileext = ".png"
  )
  on.exit(unlink(rendered))
  
  ggsave(rendered, plot, width = 10, height = height, dpi = 300,
         bg = "white", type = "cairo")
  if (!suppressWarnings(file.rename(rendered, destination))) {
    on.exit(NULL)
    message("Не удалось заменить ", destination,
            ". Новый график сохранён в ", rendered)
  }
}

# 1. Динамика по месяцам публикации
cat("1. Генерация графика: Динамика инцидентов...\n")

timeline <- db %>%
  transmute(month = as.Date(paste0(year_month, "-01"), format = "%Y-%m-%d")) %>%
  filter(!is.na(month)) %>%
  count(month)

timeline_peaks <- timeline %>%
  arrange(desc(n), desc(month)) %>%
  slice_head(n = 2)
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

p_timeline <- ggplot(timeline, aes(month, n)) +
  geom_col(fill = chart_blue, width = 23) +
  geom_text(data = timeline_peaks, aes(label = n), hjust = 1, vjust = -0.55, nudge_x = -12,
            size = 4, fontface = "bold", colour = chart_ink) +
  scale_x_date(
    date_breaks = timeline_interval,
    date_labels = if (timeline_span > 365 * 2) "%Y" else "%m.%Y",
    expand = expansion(mult = 0.025, add = 32)
  ) +
  scale_y_continuous(
    transform = "sqrt",
    breaks = c(0, 1, 5, 10, 25, 50, 100, 200, 400, 800),
    expand = expansion(mult = c(0, 0.16))
  ) +
  labs(
    title = "1. Динамика инцидентов по месяцам",
    subtitle = "Верифицированные записи по месяцу публикации в OSINT-корпусе",
    x = "Дата публикации",
    y = "Количество инцидентов (шкала √)",
    caption = excluded_caption(n_total - sum(timeline$n), "месяц публикации неизвестен")
  ) +
  chart_theme +
  theme(
    axis.title.y = element_text(colour = chart_muted, margin = margin(r = 12)),
    panel.grid.major.x = element_blank()
  )

save_figure("fig1_timeline.png", p_timeline, height = 4.8)

# Длина столбца показывает количество, оттенок выделяет верхние строки.
ranked_bars <- function(data, category, title, subtitle, caption) {
  data <- data %>%
    arrange(desc(n), {{ category }}) %>%
    mutate(
      category = factor({{ category }}, levels = rev({{ category }})),
      colour_position = (dense_rank(desc(n)) - 1) / max(n_distinct(n) - 1, 1)
    )
  
  ggplot(data, aes(n, category)) +
    geom_col(aes(fill = colour_position), width = 0.66, show.legend = FALSE) +
    geom_text(aes(label = value_label), hjust = -0.16, size = 3.8,
              fontface = "bold", colour = chart_ink) +
    scale_fill_gradientn(colours = c("#234ED0", "#367CF1", "#80AFE9"), limits = c(0, 1)) +
    scale_y_discrete(labels = function(labels) str_wrap(labels, width = 31)) +
    scale_x_continuous(
      breaks = function(limits) {
        ticks <- pretty(limits, n = 5)
        ticks[ticks >= 0 & ticks == floor(ticks)]
      },
      expand = expansion(mult = c(0, 0.25))
    ) +
    labs(title = title, subtitle = subtitle, caption = caption,
         x = "Количество инцидентов", y = NULL) +
    chart_theme +
    theme(panel.grid.major.y = element_blank())
}

# 2. Векторы атак
cat("2. Генерация графика: Векторы атак...\n")

db_vectors <- db %>%
  filter(vector != "Unclassified") %>%
  count(vector) %>%
  mutate(value_label = as.character(n))

p_vectors <- ranked_bars(
  db_vectors, vector,
  "2. Векторы атак",
  "Количество инцидентов по распознанным векторам",
  excluded_caption(n_unclassified_vector, "вектор не классифицирован")
)

save_figure("fig2_vectors.png", p_vectors, height = max(4.6, 2.35 + 0.4 * nrow(db_vectors)))

# 3. Категории целей инцидентов
cat("3. Генерация графика: Категории целей...\n")

db_targets <- db %>%
  filter(target_category != "Неизвестно") %>%
  count(target_category, sort = TRUE) %>%
  mutate(value_label = as.character(n))

p_targets <- ranked_bars(
  db_targets, target_category,
  "3. Категории целей инцидентов",
  "Распределение по категориям таксономии среди распознанных целей",
  excluded_caption(n_unknown_target, "категория цели не распознана")
)

save_figure("fig3_targets.png", p_targets, height = max(4.6, 2.35 + 0.4 * nrow(db_targets)))

# 4. Сегменты
cat("4. Генерация графика: Сегменты космических систем...\n")

db_segments <- db %>%
  filter(!str_detect(segment, "^Unknown")) %>%
  count(segment) %>%
  mutate(value_label = sprintf("%d  (%s)", n, scales::percent(n / sum(n), accuracy = 0.1)))

p_segments <- ranked_bars(
  db_segments, segment,
  "4. Инциденты по сегментам",
  "Доли рассчитаны среди записей с распознанным сегментом",
  excluded_caption(sum(str_detect(db$segment, "^Unknown")), "сегмент не распознан")
)

save_figure("fig4_segments.png", p_segments, height = max(4.6, 2.35 + 0.4 * nrow(db_segments)))

# ----------------------------------------------------------------------------
# 6. Таблица Топ-5 инцидентов (без Unknown/Unclassified)
# ----------------------------------------------------------------------------

cat("\n=== СВОДНАЯ ТАБЛИЦА: Топ-5 распознанных инцидентов по охвату СМИ ===\n")

db_top <- db %>%
  filter(target_category != "Неизвестно", vector != "Unclassified") %>%
  select(target_category, vector, segment, year_month, n_sources, sources_list) %>%
  arrange(desc(n_sources)) %>%
  head(5) %>%
  mutate(
    target_category = str_wrap(target_category, width = 35),
    vector = str_wrap(vector, width = 30)
  )

if (nrow(db_top) > 0) {
  print(db_top, n = 5, width = Inf)
} else {
  cat("  (Нет полностью распознанных инцидентов для отображения)\n")
}

n_top_excluded <- n_total - nrow(db %>% filter(target_category != "Неизвестно", vector != "Unclassified"))
cat(sprintf("\nПримечание: из таблицы исключено %d инцидентов с Unknown/Unclassified\n", n_top_excluded))

# ----------------------------------------------------------------------------
# 7. Дополнительная таблица: нераспознанные инциденты (для справки)
# ----------------------------------------------------------------------------

cat("\n=== СПРАВКА: Нераспознанные инциденты (для экспертной разметки) ===\n")

db_unrecognized <- db %>%
  filter(target_category == "Неизвестно" | vector == "Unclassified") %>%
  select(target_category, target, vector, segment, year_month, n_mentions, n_sources) %>%
  arrange(desc(n_sources))

if (nrow(db_unrecognized) > 0) {
  cat(sprintf("  Всего нераспознанных инцидентов: %d\n", nrow(db_unrecognized)))
  cat("  Топ-10 по медиа-охвату:\n")
  print(head(db_unrecognized, 10), n = 10, width = Inf)
} else {
  cat("  Нераспознанных инцидентов не найдено.\n")
}

# ----------------------------------------------------------------------------
# 8. Финальная сводка
# ----------------------------------------------------------------------------

cat(sprintf("\nВсе графики сохранены в директории: %s\n", FIGURES_DIR))
cat("Готово к использованию в Quarto-отчёте и научной статье (IMRAD).\n")