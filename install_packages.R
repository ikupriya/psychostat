# Установка необходимых пакетов для «ПсихоСтат Студио»
required_pkgs <- c(
  "shiny", "bslib", "DT", "ggplot2", "ggstatsplot", "effectsize",
  "performance", "see", "patchwork",
  "readxl", "rmarkdown", "digest", "jsonlite", "httr2", "rcompanion", "tinytex"
)
missing <- required_pkgs[!(required_pkgs %in% installed.packages()[, "Package"])]
if (length(missing) > 0) {
  install.packages(missing, repos = "https://cloud.r-project.org")
}

# Если LaTeX не установлен для экспорта PDF, выполните один раз:
# tinytex::install_tinytex()
