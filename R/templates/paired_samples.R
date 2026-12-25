# Неизменяемый шаблон: paired_samples (v1.4.0)
# Назначение: Парные измерения (до/после) + effectsize + rcompanion + ggstatsplot::ggwithinstats
# Правило выбора размера эффекта: при n < 20 основной — Hedges' g (unbiased), при n >= 20 — Cohen's d_z (biased).
# ВНИМАНИЕ: файл заморожен для целей воспроизводимости исследования.

run_paired_samples <- function(df, params, alpha = 0.05) {
  stopifnot(is.data.frame(df))
  pre_var <- params$pre
  post_var <- params$post
  stopifnot(pre_var %in% names(df), post_var %in% names(df))

  sub <- data.frame(
    pre = suppressWarnings(as.numeric(df[[pre_var]])),
    post = suppressWarnings(as.numeric(df[[post_var]]))
  )
  excluded <- sum(!stats::complete.cases(sub))
  sub <- sub[stats::complete.cases(sub), , drop = FALSE]
  n <- nrow(sub)
  stopifnot(n >= 3)
  conf <- 1 - alpha
  use_hedges <- n < 20

  diff_val <- sub$post - sub$pre
  t_res <- stats::t.test(sub$post, sub$pre, paired = TRUE, conf.level = conf)
  w_res <- stats::wilcox.test(sub$post, sub$pre, paired = TRUE, exact = FALSE)
  es_d <- effectsize::cohens_d(sub$post, sub$pre, paired = TRUE, ci = conf)
  es_g <- effectsize::hedges_g(sub$post, sub$pre, paired = TRUE, ci = conf)
  d_val <- es_d$Cohens_d[1]
  g_val <- es_g$Hedges_g[1]
  d_interp <- as.character(effectsize::interpret_cohens_d(d_val))
  g_interp <- as.character(effectsize::interpret_hedges_g(g_val))

  primary_label <- if (use_hedges) "g Хеджеса" else "d_z Коэна"
  primary_val <- if (use_hedges) g_val else d_val
  primary_ci <- if (use_hedges) sprintf("[%.3f; %.3f]", es_g$CI_low[1], es_g$CI_high[1]) else sprintf("[%.3f; %.3f]", es_d$CI_low[1], es_d$CI_high[1])
  primary_interp <- if (use_hedges) g_interp else d_interp

  # rcompanion: Z-статистика и парные величины эффекта с 95% ДИ
  vals <- c(sub$post, sub$pre)
  grp <- factor(rep(c("post", "pre"), each = n), levels = c("post", "pre"))
  wz <- rcompanion::wilcoxonZ(sub$post, sub$pre, paired = TRUE, exact = FALSE)
  set.seed(20261221)
  wpr_ci <- rcompanion::wilcoxonPairedR(vals, grp, cases = TRUE, ci = TRUE, conf = conf, R = 1000)
  wprc_ci <- rcompanion::wilcoxonPairedRC(vals, grp, ci = TRUE, conf = conf, R = 1000)

  wpr_val <- as.numeric(wpr_ci[[1]][1])
  wprc_val <- as.numeric(wprc_ci[[1]][1])
  wpr_interp <- as.character(effectsize::interpret_r(wpr_val))
  wprc_interp <- as.character(effectsize::interpret_rank_biserial(wprc_val))

  long_df <- data.frame(
    id = rep(seq_len(n), 2),
    time = factor(rep(c(pre_var, post_var), each = n), levels = c(pre_var, post_var)),
    value = c(sub$pre, sub$post)
  )

  p <- ggstatsplot::ggwithinstats(
    data = long_df,
    x = time,
    y = value,
    subject.id = id,
    type = "parametric",
    effsize.type = if (use_hedges) "unbiased" else "biased",
    conf.level = conf,
    bf.message = FALSE,
    xlab = "Этап измерения",
    ylab = "Баллы",
    title = paste0("Динамика измерений: ", pre_var, " → ", post_var),
    caption = sprintf("В тексте (После − До): %s = %.2f (%s) | на графике: До − После | Уилкоксон: Z = %.2f, r = %.3f, rc = %.3f",
                      primary_label, primary_val, primary_interp, unname(wz), wpr_val, wprc_val)
  )

  effects_tbl <- data.frame(
    effect = c(
      if (use_hedges) "effectsize::hedges_g (основной, n < 20)" else "effectsize::hedges_g",
      if (!use_hedges) "effectsize::cohens_d (основной, n >= 20)" else "effectsize::cohens_d",
      "wilcoxonZ (Z)",
      "wilcoxonPairedR (r = Z/√n)",
      "wilcoxonPairedRC (rc)"
    ),
    value = round(c(g_val, d_val, unname(wz), wpr_val, wprc_val), 3),
    ci_95 = c(
      sprintf("[%.3f; %.3f]", es_g$CI_low[1], es_g$CI_high[1]),
      sprintf("[%.3f; %.3f]", es_d$CI_low[1], es_d$CI_high[1]),
      "—",
      sprintf("[%.3f; %.3f]", wpr_ci$lower.ci[1], wpr_ci$upper.ci[1]),
      sprintf("[%.3f; %.3f]", wprc_ci$lower.ci[1], wprc_ci$upper.ci[1])
    ),
    interpretation = c(
      paste0(g_interp, " (cohen1988)"),
      paste0(d_interp, " (cohen1988)"),
      "—",
      paste0(wpr_interp, " (funder2019)"),
      paste0(wprc_interp, " (funder2019)")
    )
  )

  list(
    tables = list(
      descriptives = data.frame(
        measure = c(pre_var, post_var, "Разность (После − До)"),
        n = n,
        mean = round(c(mean(sub$pre), mean(sub$post), mean(diff_val)), 3),
        sd = round(c(stats::sd(sub$pre), stats::sd(sub$post), stats::sd(diff_val)), 3),
        median = round(c(stats::median(sub$pre), stats::median(sub$post), stats::median(diff_val)), 3)
      ),
      effects = effects_tbl
    ),
    plot = p,
    apa = sprintf(
      "t(%d) = %.2f, p = %s, %s = %.2f %s (%s); Уилкоксон: V = %.1f, Z = %.2f, p = %s, r = %.3f [%.3f; %.3f] (%s), rc = %.3f [%.3f; %.3f] (%s).",
      t_res$parameter, t_res$statistic, format.pval(t_res$p.value, digits = 3, eps = .001),
      primary_label, primary_val, primary_ci, primary_interp,
      unname(w_res$statistic), unname(wz), format.pval(w_res$p.value, digits = 3, eps = .001),
      wpr_val, wpr_ci$lower.ci[1], wpr_ci$upper.ci[1], wpr_interp,
      wprc_val, wprc_ci$lower.ci[1], wprc_ci$upper.ci[1], wprc_interp
    ),
    excluded_missing = excluded,
    sample_size = n
  )
}