# data-raw/01_build_datasets.R
# Воспроизводимая сборка датасетов пакета
# Запускать из корня проекта: devtools::load_all(); source("data-raw/01_build_datasets.R")

devtools::load_all(".")

# Создаём мини-датасет для демонстрации (в реальности — результат пайплайна)
incidents_verified <- data.frame(
  id = 1:3,
  date = as.Date(c("2024-01-15", "2024-03-22", "2024-06-10")),
  segment = c("Space", "Ground", "User"),
  actor = c("Unknown", "APT29", "Unknown"),
  attack_type = c("Jamming", "Cyber Intrusion", "Spoofing"),
  source_url = c("https://example.com/1", "https://cisa.gov/2", "https://example.com/3"),
  confidence = c("HIGH", "HIGH", "MEDIUM"),
  stringsAsFactors = FALSE
)

incidents_raw <- incidents_verified[, c("id", "date", "source_url")]
incidents_clean <- incidents_verified[, c("id", "date", "segment", "attack_type")]

usethis::use_data(incidents_raw, incidents_clean, incidents_verified,
                  overwrite = TRUE)
cat("Датасеты сохранены в data/\n")