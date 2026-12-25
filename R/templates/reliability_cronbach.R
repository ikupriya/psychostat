# Неизменяемый шаблон: reliability_cronbach (v1.0.0)
# Назначение: Проверка внутренней согласованности шкалы (альфа Кронбаха)
# ВНИМАНИЕ: файл заморожен для целей воспроизводимости исследования.

run_reliability_cronbach <- function(df, params, alpha = 0.05) {
  stopifnot(is.data.frame(df))
  items <- params$items
  stopifnot(length(items) >= 3, all(items %in% names(df)))

  mat <- as.data.frame(lapply(items, function(v) suppressWarnings(as.numeric(df[[v]]))))
  names(mat) <- items
  excluded <- sum(!stats::complete.cases(mat))
  clean <- mat[stats::complete.cases(mat), , drop = FALSE]
  stopifnot(nrow(clean) >= 5)

  calc_alpha <- function(m) {
    k <- ncol(m)
    item_vars <- apply(m, 2, stats::var)
    total_var <- stats::var(rowSums(m))
    if (total_var == 0) return(NA_real_)
    (k / (k - 1)) * (1 - sum(item_vars) / total_var)
  }

  overall_alpha <- calc_alpha(clean)
  total_score <- rowSums(clean)

  item_tbl <- do.call(rbind, lapply(seq_along(items), function(i) {
    it <- items[i]
    rest <- total_score - clean[[it]]
    dropped <- calc_alpha(clean[, -i, drop = FALSE])
    data.frame(
      item = it,
      mean = round(mean(clean[[it]]), 3),
      sd = round(stats::sd(clean[[it]]), 3),
      item_rest_r = round(stats::cor(clean[[it]], rest), 3),
      alpha_if_dropped = round(dropped, 3)
    )
  }))

  p <- ggplot2::ggplot(item_tbl, ggplot2::aes(x = stats::reorder(item, alpha_if_dropped), y = alpha_if_dropped)) +
    ggplot2::geom_col(fill = "#0F5C6E", alpha = 0.8) +
    ggplot2::geom_hline(yintercept = overall_alpha, color = "#B45309", linetype = "dashed", linewidth = 0.9) +
    ggplot2::coord_flip() +
    ggplot2::labs(
      title = sprintf("Надёжность шкалы: α Кронбаха = %.3f", overall_alpha),
      subtitle = "Пунктирная линия — общий уровень α при сохранении всех пунктов",
      x = "Пункт шкалы", y = "α при удалении пункта"
    ) +
    ggplot2::theme_minimal(base_size = 12)

  list(
    tables = list(items = item_tbl),
    plot = p,
    apa = sprintf("Внутренняя согласованность шкалы (%d пунктов, n = %d): α Кронбаха = %.3f.",
                  length(items), nrow(clean), overall_alpha),
    excluded_missing = excluded,
    sample_size = nrow(clean)
  )
}