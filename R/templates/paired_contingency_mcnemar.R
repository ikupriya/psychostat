# Неизменяемый шаблон: paired_contingency_mcnemar (v1.2.0)
# Назначение: Парные таблицы 2×2 — Мак-Немар, effectsize::cohens_g (|g|), rcompanion::cohenG (g со знаком), OR = b/c и ggstatsplot::ggbarstats(paired = TRUE)
# Для таблицы 2×2: a и d — конкордантные ячейки, b и c — дискордантные; P = b/(b+c); g(rcompanion) = P - 0.5; |g|(effectsize) = |P - 0.5|; OR = b/c.
# ВНИМАНИЕ: файл заморожен для целей воспроизводимости исследования.

run_paired_contingency_mcnemar <- function(df, params, alpha = 0.05) {
  stopifnot(is.data.frame(df))
  pre_var <- params$pre_var
  post_var <- params$post_var
  stopifnot(pre_var %in% names(df), post_var %in% names(df))
  conf <- 1 - alpha

  sub <- data.frame(
    pre = as.factor(df[[pre_var]]),
    post = as.factor(df[[post_var]])
  )
  excluded <- sum(!stats::complete.cases(sub))
  sub <- sub[stats::complete.cases(sub), , drop = FALSE]
  lvls <- sort(unique(c(as.character(sub$pre), as.character(sub$post))))
  stopifnot(length(lvls) == 2)
  sub$pre <- factor(sub$pre, levels = lvls)
  sub$post <- factor(sub$post, levels = lvls)
  tab <- table(sub$pre, sub$post)
  n <- sum(tab)

  a <- tab[1, 1]; b <- tab[1, 2]; c <- tab[2, 1]; d <- tab[2, 2]
  mc <- suppressWarnings(stats::mcnemar.test(tab, correct = FALSE))
  mc_yates <- suppressWarnings(stats::mcnemar.test(tab, correct = TRUE))
  exact_p <- if ((b + c) > 0) stats::binom.test(b, b + c, p = 0.5)$p.value else 1

  # effectsize::cohens_g (|P - 0.5|, согласован с ggstatsplot::ggbarstats)
  es_cg <- effectsize::cohens_g(tab, ci = conf)
  es_g_val <- es_cg$Cohens_g[1]
  es_g_ci <- sprintf("[%.3f; %.3f]", es_cg$CI_low[1], es_cg$CI_high[1])
  es_g_interp <- as.character(effectsize::interpret_cohens_g(es_g_val))

  # rcompanion: g Коэна со знаком (P - 0.5) и отношение шансов (OR = b/c) с 95% ДИ
  set.seed(20261221)
  cg <- rcompanion::cohenG(tab, ci = TRUE, conf = conf, R = 1000)
  cg_signed <- cg$Global.statistics$Value[cg$Global.statistics$Statistic == "g"][1]

  effects_tbl <- data.frame(
    effect = c("effectsize::cohens_g (|g|, как на графике)", "rcompanion::cohenG (g = P − 0.5, со знаком)"),
    value = round(c(es_g_val, cg_signed), 3),
    ci_95 = c(
      es_g_ci,
      sprintf("[%.3f; %.3f]",
              cg$Global.statistics$lower.ci[cg$Global.statistics$Statistic == "g"][1],
              cg$Global.statistics$upper.ci[cg$Global.statistics$Statistic == "g"][1])
    ),
    interpretation = c(
      paste0(es_g_interp, " (cohen1988)"),
      paste0(as.character(effectsize::interpret_cohens_g(cg_signed)), " (cohen1988)")
    )
  )

  count_df <- as.data.frame(tab)
  names(count_df) <- c("pre_level", "post_level", "count")

  p <- ggstatsplot::ggbarstats(
    data = sub,
    x = post,
    y = pre,
    paired = TRUE,
    conf.level = conf,
    bf.message = FALSE,
    xlab = pre_var,
    legend.title = post_var,
    title = paste0("Парная таблица 2×2 (Мак-Немар): ", pre_var, " → ", post_var),
    caption = sprintf("b = %d, c = %d | OR = %.2f, P = %.3f | effectsize::cohens_g = %.3f (%s); rcompanion g = %.3f",
                      b, c, if (c > 0) b / c else Inf,
                      if ((b + c) > 0) b / (b + c) else NA_real_,
                      es_g_val, es_g_interp, cg_signed)
  )

  list(
    tables = list(counts = count_df, effects = effects_tbl, cohenG = cg$Global.statistics),
    plot = p,
    apa = sprintf(
      "Мак-Немар: χ²(1, N = %d) = %.2f, p = %s (точный бином. p = %s). Дискордантные пары: b = %d, c = %d, P = %.3f, OR = %.2f, effectsize::cohens_g = %.3f %s (%s, cohen1988; направленный g = %.3f).",
      n, unname(mc$statistic), format.pval(mc$p.value, digits = 3, eps = .001),
      format.pval(exact_p, digits = 3, eps = .001), b, c,
      if ((b + c) > 0) b / (b + c) else 0.5,
      if (c > 0) b / c else Inf,
      es_g_val, es_g_ci, es_g_interp, cg_signed
    ),
    excluded_missing = excluded,
    sample_size = n
  )
}