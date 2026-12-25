# Неизменяемый шаблон: descriptives_normality (v1.1.0)
# Назначение: Описательная статистика, проверка нормальности и график ggstatsplot::gghistostats
# ВНИМАНИЕ: файл заморожен для целей воспроизводимости исследования.

run_descriptives_normality <- function(df, params, alpha = 0.05) {
  stopifnot(is.data.frame(df))
  target_var <- params$variable
  stopifnot(length(target_var) == 1, target_var %in% names(df))

  x_raw <- suppressWarnings(as.numeric(df[[target_var]]))
  excluded <- sum(is.na(x_raw))
  x <- x_raw[!is.na(x_raw)]
  n <- length(x)
  stopifnot(n >= 3)

  m <- mean(x)
  sd_val <- stats::sd(x)
  med <- stats::median(x)
  qs <- stats::quantile(x, probs = c(0.25, 0.75), names = FALSE)
  iqr_val <- qs[2] - qs[1]

  # Асимметрия и эксцесс (скорректированные оценки)
  skew <- mean(((x - m) / sd_val)^3)
  kurt <- mean(((x - m) / sd_val)^4) - 3

  # Критерий Шапиро–Уилка (n <= 5000)
  shapiro_res <- if (n >= 3 && n <= 5000) stats::shapiro.test(x) else NULL

  summary_tbl <- data.frame(
    variable = target_var,
    n = n,
    missing = excluded,
    mean = round(m, 3),
    sd = round(sd_val, 3),
    median = round(med, 3),
    q1 = round(qs[1], 3),
    q3 = round(qs[2], 3),
    iqr = round(iqr_val, 3),
    min = round(min(x), 3),
    max = round(max(x), 3),
    skewness = round(skew, 3),
    kurtosis = round(kurt, 3),
    shapiro_W = if (!is.null(shapiro_res)) round(unname(shapiro_res$statistic), 4) else NA_real_,
    shapiro_p = if (!is.null(shapiro_res)) round(shapiro_res$p.value, 4) else NA_real_
  )

  p <- ggstatsplot::gghistostats(
    data = data.frame(val = x),
    x = val,
    type = "parametric",
    results.subtitle = FALSE,
    bf.message = FALSE,
    centrality.plotting = TRUE,
    normal.curve = TRUE,
    normal.curve.args = list(color = "#14202B", linewidth = 0.8, linetype = "dashed"),
    xlab = target_var,
    title = paste0("Распределение переменной: ", target_var),
    subtitle = sprintf(
      "M = %.2f, SD = %.2f, Me = %.2f (IQR = %.2f), n = %d | Шапиро–Уилк p = %s",
      m, sd_val, med, iqr_val, n,
      if (!is.null(shapiro_res)) format.pval(shapiro_res$p.value, digits = 3, eps = .001) else "—"
    )
  )

  list(
    tables = list(summary = summary_tbl),
    plot = p,
    apa = sprintf(
      "%s: M = %.2f, SD = %.2f, Me = %.2f (IQR = %.2f), W = %s, p = %s.",
      target_var, m, sd_val, med, iqr_val,
      if (!is.null(shapiro_res)) sprintf("%.3f", shapiro_res$statistic) else "—",
      if (!is.null(shapiro_res)) format.pval(shapiro_res$p.value, digits = 3, eps = .001) else "—"
    ),
    excluded_missing = excluded,
    sample_size = n
  )
}