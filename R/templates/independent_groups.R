# Неизменяемый шаблон: independent_groups (v1.3.1)
# Назначение: Сравнение двух независимых групп (t-Уэлча, Манн–Уитни + rcompanion + ggstatsplot::ggbetweenstats)
# ВНИМАНИЕ: файл заморожен для целей воспроизводимости исследования.

run_independent_groups <- function(df, params, alpha = 0.05) {
  stopifnot(is.data.frame(df))
  outcome <- params$outcome
  group_var <- params$group
  stopifnot(outcome %in% names(df), group_var %in% names(df))

  sub <- data.frame(
    y = suppressWarnings(as.numeric(df[[outcome]])),
    g = as.factor(df[[group_var]])
  )
  excluded <- sum(!stats::complete.cases(sub))
  sub <- sub[stats::complete.cases(sub), , drop = FALSE]
  sub$g <- droplevels(sub$g)
  stopifnot(nlevels(sub$g) == 2)

  lvls <- levels(sub$g)
  x1 <- sub$y[sub$g == lvls[1]]
  x2 <- sub$y[sub$g == lvls[2]]
  stopifnot(length(x1) >= 2, length(x2) >= 2)
  conf <- 1 - alpha

  # Параметрический t-критерий Уэлча и d Коэна
  t_res <- stats::t.test(x1, x2, var.equal = FALSE, conf.level = conf)
  s_pool <- sqrt(((length(x1) - 1) * stats::var(x1) + (length(x2) - 1) * stats::var(x2)) /
                   (length(x1) + length(x2) - 2))
  cohens_d <- (mean(x1) - mean(x2)) / s_pool

  # Непараметрический U-критерий Манна–Уитни и Z (rcompanion)
  w_res <- stats::wilcox.test(x1, x2, exact = FALSE, conf.int = FALSE)
  wz <- rcompanion::wilcoxonZ(x1, x2, paired = FALSE, exact = FALSE)

  # Величины эффекта rcompanion с 95% доверительными интервалами (bootstrap)
  # ВАЖНО: cliffDelta и vda принимают формулу (y ~ g, data = sub), а wilcoxonR/wilcoxonRG — векторы (x, g)
  set.seed(20261221)
  wr_ci <- rcompanion::wilcoxonR(x = sub$y, g = sub$g, ci = TRUE, conf = conf, R = 1000)
  wrg_ci <- rcompanion::wilcoxonRG(x = sub$y, g = sub$g, ci = TRUE, conf = conf, R = 1000)
  cd_ci <- rcompanion::cliffDelta(y ~ g, data = sub, ci = TRUE, conf = conf, R = 1000)
  vda_ci <- rcompanion::vda(y ~ g, data = sub, ci = TRUE, conf = conf, R = 1000)

  wr_val <- as.numeric(wr_ci[[1]][1])
  wrg_val <- as.numeric(wrg_ci[[1]][1])
  cd_val <- as.numeric(cd_ci[[1]][1])
  vda_val <- as.numeric(vda_ci[[1]][1])

  # Однородность дисперсий (Браун–Форсайт)
  abs_dev <- c(abs(x1 - stats::median(x1)), abs(x2 - stats::median(x2)))
  grp_dev <- factor(c(rep(lvls[1], length(x1)), rep(lvls[2], length(x2))))
  levene_p <- summary(stats::aov(abs_dev ~ grp_dev))[[1]][["Pr(>F)"]][1]

  desc_tbl <- data.frame(
    group = lvls,
    n = c(length(x1), length(x2)),
    mean = round(c(mean(x1), mean(x2)), 3),
    sd = round(c(stats::sd(x1), stats::sd(x2)), 3),
    median = round(c(stats::median(x1), stats::median(x2)), 3),
    iqr = round(c(stats::IQR(x1), stats::IQR(x2)), 3)
  )

  fmt_ci <- function(row) {
    sprintf("[%.3f; %.3f]", row$lower.ci[1], row$upper.ci[1])
  }

  effects_tbl <- data.frame(
    effect = c(
      "d Коэна",
      "wilcoxonZ (Z)",
      "wilcoxonR (r = Z/√N)",
      "wilcoxonRG (rg Гласса)",
      "cliffDelta (δ Клиффа)",
      "vda (A Варга–Делани)"
    ),
    value = round(c(cohens_d, unname(wz), wr_val, wrg_val, cd_val, vda_val), 3),
    ci_95 = c("—", "—", fmt_ci(wr_ci), fmt_ci(wrg_ci), fmt_ci(cd_ci), fmt_ci(vda_ci))
  )

  p <- ggstatsplot::ggbetweenstats(
    data = sub,
    x = g,
    y = y,
    type = "parametric",
    var.equal = FALSE,
    conf.level = conf,
    bf.message = FALSE,
    xlab = group_var,
    ylab = outcome,
    title = paste0("Сравнение групп: ", outcome, " × ", group_var),
    caption = sprintf("d = %.2f | r = %.3f, rg = %.3f, δ = %.3f, A = %.3f",
                      cohens_d, wr_val, wrg_val, cd_val, vda_val)
  )

  list(
    tables = list(descriptives = desc_tbl, effects = effects_tbl),
    plot = p,
    apa = sprintf(
      "t(%.2f) = %.2f, p = %s, d = %.2f; U = %.1f, Z = %.2f, p = %s, r = %.3f %s, rg = %.3f %s, δ = %.3f %s, A = %.3f %s.",
      t_res$parameter, t_res$statistic, format.pval(t_res$p.value, digits = 3, eps = .001), cohens_d,
      unname(w_res$statistic), unname(wz), format.pval(w_res$p.value, digits = 3, eps = .001),
      wr_val, fmt_ci(wr_ci), wrg_val, fmt_ci(wrg_ci),
      cd_val, fmt_ci(cd_ci), vda_val, fmt_ci(vda_ci)
    ),
    excluded_missing = excluded,
    sample_size = nrow(sub)
  )
}