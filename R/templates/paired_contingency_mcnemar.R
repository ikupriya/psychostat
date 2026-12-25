# Неизменяемый шаблон: paired_contingency_mcnemar (v1.1.0)
# Назначение: Парные таблицы 2×2 — Мак-Немар, rcompanion::cohenG, OR = b/c и ggstatsplot::ggbarstats(paired = TRUE)
# Для таблицы 2×2: a и d — конкордантные ячейки, b и c — дискордантные; P = b/(b+c); g = P - 0.5; OR = b/c.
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

  # rcompanion: g Коэна (P - 0.5) и отношение шансов (OR = b/c) с 95% ДИ
  set.seed(20261221)
  cg <- rcompanion::cohenG(tab, ci = TRUE, conf = conf, R = 1000)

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
    caption = sprintf("b = %d, c = %d | OR = %.2f, P = %.3f, g Коэна = %.3f",
                      b, c, if (c > 0) b / c else Inf,
                      if ((b + c) > 0) b / (b + c) else NA_real_,
                      cg$Global.statistics$Value[cg$Global.statistics$Statistic == "g"][1])
  )

  list(
    tables = list(counts = count_df, cohenG = cg$Global.statistics),
    plot = p,
    apa = sprintf(
      "Мак-Немар: χ²(1, N = %d) = %.2f, p = %s (точный бином. p = %s). Дискордантные пары: b = %d, c = %d, P = %.3f, OR = %.2f, g Коэна = %.3f.",
      n, unname(mc$statistic), format.pval(mc$p.value, digits = 3, eps = .001),
      format.pval(exact_p, digits = 3, eps = .001), b, c,
      if ((b + c) > 0) b / (b + c) else 0.5,
      if (c > 0) b / c else Inf,
      cg$Global.statistics$Value[cg$Global.statistics$Statistic == "g"][1]
    ),
    excluded_missing = excluded,
    sample_size = n
  )
}