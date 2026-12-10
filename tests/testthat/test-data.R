# Тесты на константы пакета

test_that("константы пакета корректны", {
  expect_length(SPACE_CYBER_PATTERNS, 12)
  expect_equal(nrow(RSS_FEEDS), 25)
  categories <- trimws(RSS_FEEDS$feed_category)
  expect_true(all(categories %in% c("space", "cyber", "ics_defense")))
  expect_true("Viasat" %in% TARGETS_DICT)
  expect_true("Компания" %in% names(TARGET_CATEGORIES))
})

test_that("функции пакета существуют", {
  expect_true(is.function(collect_osint))
  expect_true(is.function(parse_and_clean))
  expect_true(is.function(verify_merge_label))
  expect_true(is.function(export_db))
  expect_true(is.function(plot_eda))
  expect_true(is.function(audit_snapshot))
})
