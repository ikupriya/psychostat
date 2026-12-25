# Неизменяемый шаблон: correlation_analysis (v1.2.0)
# Назначение: Корреляции Пирсона (r) и Спирмена (ρ) с интерпретациями effectsize::interpret_r() и матрицей ggstatsplot::ggcorrmat
# ВНИМАНИЕ: файл заморожен для целей воспроизводимости исследования.

run_correlation_analysis <- function(df, params, alpha = 0.05) {
  stopifnot(is.data.frame(df))
  vars <- params$variables
  stopifnot(length(vars) >= 2, all(vars %in% names(df)))

  num_df <- as.data.frame(lapply(vars, function(v) suppressWarnings(as.numeric(df[[v]]))))
  names(num_df) <- vars
  excluded <- sum(!stats::complete.cases(num_df))
  clean_df <- num_df[stats::complete.cases(num_df), , drop = FALSE]
  stopifnot(nrow(clean_df) >= 4)

  rows <- list()
  idx <- 1
  for (i in seq_len(length(vars) - 1)) {
    for (j in seq(i + 1, length(vars))) {
      v1 <- vars[i]
      v2 <- vars[j]
      rp <- stats::cor.test(clean_df[[v1]], clean_df[[v2]], method = "pearson", conf.level = 1 - alpha)
      rs <- suppressWarnings(stats::cor.test(clean_df[[v1]], clean_df[[v2]], method = "spearman", exact = FALSE))
      r_val <- unname(rp$estimate)
      rho_val <- unname(rs$estimate)
      rows[[idx]] <- data.frame(
        var1 = v1, var2 = v2,
        pearson_r = round(r_val, 3),
        pearson_p = round(rp$p.value, 4),
        ci_low = round(rp$conf.int[1], 3),
        ci_high = round(rp$conf.int[2], 3),
        r_interpretation = as.character(effectsize::interpret_r(r_val)),
        spearman_rho = round(rho_val, 3),
        spearman_p = round(rs$p.value, 4),
        rho_interpretation = as.character(effectsize::interpret_r(rho_val))
      )
      idx <- idx + 1
    }
  }
  pair_tbl <- do.call(rbind, rows)

  p <- ggstatsplot::ggcorrmat(
    data = clean_df,
    type = "parametric",
    p.adjust.method = "holm",
    matrix.type = "lower",
    colors = c("#B45309", "#F8FAFC", "#0F5C6E"),
    title = "Матрица корреляций Пирсона"
  )

  first <- pair_tbl[1, ]
  list(
    tables = list(pairs = pair_tbl),
    plot = p,
    apa = sprintf(
      "%s и %s: r(%d) = %.2f, p = %s, 95%% ДИ [%.2f, %.2f] (%s, funder2019); ρ = %.2f, p = %s (%s).",
      first$var1, first$var2, nrow(clean_df) - 2, first$pearson_r,
      format.pval(first$pearson_p, digits = 3, eps = .001),
      first$ci_low, first$ci_high, first$r_interpretation, first$spearman_rho,
      format.pval(first$spearman_p, digits = 3, eps = .001), first$rho_interpretation
    ),
    excluded_missing = excluded,
    sample_size = nrow(clean_df)
  )
}