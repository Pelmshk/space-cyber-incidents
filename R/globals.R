# Глобальные переменные для NSE (dplyr, ggplot2)
# Подавляет NOTE 'no visible binding for global variable'
utils::globalVariables(c(
  # Колонки data.frame, используемые через NSE
  "title", "description", "source_url", "published_date",
  "raw_source", "source_type", "query_pattern", "snapshot_date",
  "category", "title_hash", "feed_url", "feed_name", "data",
  "records", "with_date", "total", "year_month", "month",
  "target_category", "segment", "n_sources", "sources_list",
  "target", "n_mentions", "n_titles", "n_source_types",
  "source_types_list", "first_seen", "has_official", "has_cve",
  "has_company", "confidence", "is_verified", "rich_text",
  "full_text", "colour_position", "value_label", "n",
  "incident_id"
))
