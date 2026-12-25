# Неизменяемый шаблон: linear_regression (v1.2.0)
# Назначение: Простая и множественная линейная регрессия (OLS) + ggstatsplot::ggcoefstats + performance::check_model()
# ВНИМАНИЕ: файл заморожен для целей воспроизводимости исследования.

run_linear_regression <- function(df, params, alpha = 0.05) {
  stopifnot(is.data.frame(df))
  outcome <- params$outcome
  predictors <- params$predictors
  stopifnot(outcome %in% names(df), length(predictors) >= 1, all(predictors %in% names(df)))

  cols <- unique(c(outcome, predictors))
  sub <- as.data.frame(lapply(cols, function(v) suppressWarnings(as.numeric(df[[v]]))))
  names(sub) <- cols
  excluded <- sum(!stats::complete.cases(sub))
  sub <- sub[stats::complete.cases(sub), , drop = FALSE]
  stopifnot(nrow(sub) >= length(predictors) + 4)

  formula_obj <- stats::as.formula(paste(sprintf("`%s`", outcome), "~",
                                         paste(sprintf("`%s`", predictors), collapse = " + ")))
  fit <- stats::lm(formula_obj, data = sub)
  sm <- summary(fit)
  coef_mat <- sm$coefficients

  # Стандартизованные бета-коэффициенты
  std_df <- as.data.frame(scale(sub))
  fit_std <- stats::lm(formula_obj, data = std_df)
  betas <- stats::coef(fit_std)

  coef_tbl <- data.frame(
    term = rownames(coef_mat),
    B = round(coef_mat[, 1], 3),
    SE = round(coef_mat[, 2], 3),
    beta = round(c(NA_real_, unname(betas[-1])), 3),
    t = round(coef_mat[, 3], 3),
    p_value = round(coef_mat[, 4], 4)
  )

  p <- ggstatsplot::ggcoefstats(
    x = fit,
    exclude.intercept = TRUE,
    conf.level = 1 - alpha,
    title = paste0("Коэффициенты регрессии: ", outcome),
    subtitle = sprintf("R² = %.3f, R²(скорр.) = %.3f, F(%d, %d) = %.2f, p = %s",
                       sm$r.squared, sm$adj.r.squared,
                       sm$fstatistic[2], sm$fstatistic[3], sm$fstatistic[1],
                       format.pval(stats::pf(sm$fstatistic[1], sm$fstatistic[2], sm$fstatistic[3], lower.tail = FALSE), digits = 3, eps = .001))
  )

  # Диагностические графики модели из пакета performance (отрисовка через see + patchwork)
  chk_model <- performance::check_model(fit)
  diag_plot <- plot(chk_model)

  f_p <- stats::pf(sm$fstatistic[1], sm$fstatistic[2], sm$fstatistic[3], lower.tail = FALSE)
  list(
    tables = list(coefficients = coef_tbl),
    plot = p,
    diagnostics_plot = diag_plot,
    apa = sprintf(
      "Линейная регрессия: F(%d, %d) = %.2f, p = %s, R² = %.3f, R²_adj = %.3f.",
      sm$fstatistic[2], sm$fstatistic[3], sm$fstatistic[1],
      format.pval(f_p, digits = 3, eps = .001), sm$r.squared, sm$adj.r.squared
    ),
    excluded_missing = excluded,
    sample_size = nrow(sub)
  )
}