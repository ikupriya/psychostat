# Неизменяемый шаблон: independent_groups (v1.4.0)
# Назначение: Сравнение двух независимых групп (t-Уэлча, Манн–Уитни + effectsize + rcompanion + ggstatsplot::ggbetweenstats)
# Правило выбора размера эффекта: при n < 20 основной — Hedges' g (unbiased), при n >= 20 — Cohen's d (biased).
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
  n_tot <- nrow(sub)
  conf <- 1 - alpha
  use_hedges <- n_tot < 20

  # Параметрический t-критерий Уэлча и effectsize (pooled_sd = FALSE для Уэлча)
  t_res <- stats::t.test(x1, x2, var.equal = FALSE, conf.level = conf)
  es_d <- effectsize::cohens_d(y ~ g, data = sub, pooled_sd = FALSE, ci = conf)
  es_g <- effectsize::hedges_g(y ~ g, data = sub, pooled_sd = FALSE, ci = conf)
  d_val <- es_d$Cohens_d[1]
  g_val <- es_g$Hedges_g[1]
  d_interp <- as.character(effectsize::interpret_cohens_d(d_val))
  g_interp <- as.character(effectsize::interpret_hedges_g(g_val))

  primary_label <- if (use_hedges) "g Хеджеса" else "d Коэна"
  primary_val <- if (use_hedges) g_val else d_val
  primary_ci <- if (use_hedges) sprintf("[%.3f; %.3f]", es_g$CI_low[1], es_g$CI_high[1]) else sprintf("[%.3f; %.3f]", es_d$CI_low[1], es_d$CI_high[1])
  primary_interp <- if (use_hedges) g_interp else d_interp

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

  wr_interp <- as.character(effectsize::interpret_r(wr_val))
  wrg_interp <- as.character(effectsize::interpret_rank_biserial(wrg_val))
  cd_interp <- as.character(effectsize::interpret_rank_biserial(cd_val))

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
      if (use_hedges) "effectsize::hedges_g (основной, n < 20)" else "effectsize::hedges_g",
      if (!use_hedges) "effectsize::cohens_d (основной, n >= 20)" else "effectsize::cohens_d",
      "wilcoxonZ (Z)",
      "wilcoxonR (r = Z/√N)",
      "wilcoxonRG (rg Гласса)",
      "cliffDelta (δ Клиффа)",
      "vda (A Варга–Делани)"
    ),
    value = round(c(g_val, d_val, unname(wz), wr_val, wrg_val, cd_val, vda_val), 3),
    ci_95 = c(
      sprintf("[%.3f; %.3f]", es_g$CI_low[1], es_g$CI_high[1]),
      sprintf("[%.3f; %.3f]", es_d$CI_low[1], es_d$CI_high[1]),
      "—", fmt_ci(wr_ci), fmt_ci(wrg_ci), fmt_ci(cd_ci), fmt_ci(vda_ci)
    ),
    interpretation = c(
      paste0(g_interp, " (cohen1988)"),
      paste0(d_interp, " (cohen1988)"),
      "—",
      paste0(wr_interp, " (funder2019)"),
      paste0(wrg_interp, " (funder2019)"),
      paste0(cd_interp, " (funder2019)"),
      "—"
    )
  )

  p <- ggstatsplot::ggbetweenstats(
    data = sub,
    x = g,
    y = y,
    type = "parametric",
    var.equal = FALSE,
    effsize.type = if (use_hedges) "unbiased" else "biased",
    conf.level = conf,
    bf.message = FALSE,
    xlab = group_var,
    ylab = outcome,
    title = paste0("Сравнение групп: ", outcome, " × ", group_var),
    caption = sprintf("%s = %.2f (%s, %s) | r = %.3f, rg = %.3f, δ = %.3f, A = %.3f",
                      primary_label, primary_val, primary_interp,
                      if (use_hedges) "n < 20" else "n >= 20",
                      wr_val, wrg_val, cd_val, vda_val)
  )

  list(
    tables = list(descriptives = desc_tbl, effects = effects_tbl),
    plot = p,
    apa = sprintf(
      "t(%.2f) = %.2f, p = %s, %s = %.2f %s (%s); U = %.1f, Z = %.2f, p = %s, r = %.3f %s (%s), rg = %.3f %s, δ = %.3f %s (%s), A = %.3f %s.",
      t_res$parameter, t_res$statistic, format.pval(t_res$p.value, digits = 3, eps = .001),
      primary_label, primary_val, primary_ci, primary_interp,
      unname(w_res$statistic), unname(wz), format.pval(w_res$p.value, digits = 3, eps = .001),
      wr_val, fmt_ci(wr_ci), wr_interp, wrg_val, fmt_ci(wrg_ci),
      cd_val, fmt_ci(cd_ci), cd_interp, vda_val, fmt_ci(vda_ci)
    ),
    excluded_missing = excluded,
    sample_size = n_tot
  )
}