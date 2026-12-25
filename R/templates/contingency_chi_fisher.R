# Неизменяемый шаблон: contingency_chi_fisher (v1.4.0)
# Назначение: Таблицы сопряжённости — χ², точный тест Фишера, effectsize::cramers_v (с поправкой Бергсма),
#             rcompanion (cramerV, cohenW, phi, cohenH) + interpret_*() + ggstatsplot::ggbarstats
# Примечание: для 2×2 без поправки выполняется тождество V = w = |φ|.
# Для согласия с ggstatsplot::ggbarstats основным V является effectsize::cramers_v(adjust = TRUE).
# ВНИМАНИЕ: файл заморожен для целей воспроизводимости исследования.

run_contingency_chi_fisher <- function(df, params, alpha = 0.05) {
  stopifnot(is.data.frame(df))
  row_var <- params$row_var
  col_var <- params$col_var
  stopifnot(row_var %in% names(df), col_var %in% names(df))

  sub <- data.frame(
    r = as.factor(df[[row_var]]),
    c = as.factor(df[[col_var]])
  )
  excluded <- sum(!stats::complete.cases(sub))
  sub <- sub[stats::complete.cases(sub), , drop = FALSE]
  tab <- table(sub$r, sub$c)
  stopifnot(nrow(tab) >= 2, ncol(tab) >= 2)
  conf <- 1 - alpha
  n <- sum(tab)
  is_2x2 <- all(dim(tab) == c(2, 2))

  chi_plain <- suppressWarnings(stats::chisq.test(tab, correct = FALSE))
  chi_yates <- if (is_2x2) suppressWarnings(stats::chisq.test(tab, correct = TRUE)) else NULL
  fisher_res <- if (is_2x2) stats::fisher.test(tab, conf.level = conf) else stats::fisher.test(tab, simulate.p.value = TRUE, B = 10000)
  min_exp <- min(chi_plain$expected)

  # Основная оценка V Крамера с поправкой на смещение Бергсма (как в ggstatsplot::ggbarstats)
  es_cv <- effectsize::cramers_v(tab, adjust = TRUE, ci = conf)
  cv_adj <- es_cv$Cramers_v_adjusted[1]
  cv_adj_ci <- sprintf("[%.3f; %.3f]", es_cv$CI_low[1], es_cv$CI_high[1])
  cv_adj_interp <- as.character(effectsize::interpret_cramers_v(cv_adj))

  # rcompanion величины эффекта с bootstrap ДИ (perc и norm)
  set.seed(20261221)
  cv_perc <- rcompanion::cramerV(tab, ci = TRUE, conf = conf, type = "perc", R = 1000)
  cv_norm <- rcompanion::cramerV(tab, ci = TRUE, conf = conf, type = "norm", R = 1000)
  cw_perc <- rcompanion::cohenW(tab, ci = TRUE, conf = conf, type = "perc", R = 1000)
  cw_norm <- rcompanion::cohenW(tab, ci = TRUE, conf = conf, type = "norm", R = 1000)

  cv_val <- as.numeric(cv_perc[[1]][1])
  cw_val <- as.numeric(cw_perc[[1]][1])
  cv_raw_interp <- as.character(effectsize::interpret_cramers_v(cv_val))

  effects_rows <- list(
    data.frame(
      effect = "effectsize::cramers_v (V adj., поправка Бергсма)",
      value = round(cv_adj, 3),
      ci_perc = cv_adj_ci,
      ci_norm = "—",
      interpretation = paste0(cv_adj_interp, " (funder2019)")
    ),
    data.frame(
      effect = "rcompanion::cramerV (V без поправки)",
      value = round(cv_val, 3),
      ci_perc = sprintf("[%.3f; %.3f]", cv_perc$lower.ci[1], cv_perc$upper.ci[1]),
      ci_norm = sprintf("[%.3f; %.3f]", cv_norm$lower.ci[1], cv_norm$upper.ci[1]),
      interpretation = paste0(cv_raw_interp, " (funder2019)")
    ),
    data.frame(
      effect = "cohenW (w Коэна)",
      value = round(cw_val, 3),
      ci_perc = sprintf("[%.3f; %.3f]", cw_perc$lower.ci[1], cw_perc$upper.ci[1]),
      ci_norm = sprintf("[%.3f; %.3f]", cw_norm$lower.ci[1], cw_norm$upper.ci[1]),
      interpretation = if (is_2x2) paste0(as.character(effectsize::interpret_phi(cw_val)), " (2×2: w = |φ|)") else "—"
    )
  )

  phi_val <- NA_real_
  ch_val <- NA_real_
  ch_ci_perc <- "—"
  ch_ci_norm <- "—"
  if (is_2x2) {
    phi_val <- as.numeric(rcompanion::phi(tab, digits = 4))
    phi_interp <- as.character(effectsize::interpret_phi(phi_val))
    # rcompanion::cohenH не принимает аргументы ci/conf/R — считаем сам h через rcompanion,
    # а bootstrap 95% ДИ вычисляем воспроизводимо по формуле Phi2 - Phi1
    ch_val <- as.numeric(rcompanion::cohenH(tab, observation = "row", verbose = FALSE, digits = 4))
    boot_h <- replicate(1000, {
      idx <- sample.int(n, size = n, replace = TRUE)
      btab <- table(sub$r[idx], sub$c[idx])
      if (all(dim(btab) == c(2, 2)) && all(rowSums(btab) > 0)) {
        p1 <- btab[1, 1] / (btab[1, 1] + btab[1, 2])
        p2 <- btab[2, 1] / (btab[2, 1] + btab[2, 2])
        2 * asin(sqrt(p2)) - 2 * asin(sqrt(p1))
      } else {
        NA_real_
      }
    })
    boot_h <- boot_h[is.finite(boot_h)]
    if (length(boot_h) >= 100) {
      qs <- stats::quantile(boot_h, probs = c(alpha / 2, 1 - alpha / 2), names = FALSE)
      ch_ci_perc <- sprintf("[%.3f; %.3f]", qs[1], qs[2])
      z_c <- stats::qnorm(1 - alpha / 2)
      sd_h <- stats::sd(boot_h)
      ch_ci_norm <- sprintf("[%.3f; %.3f]", ch_val - z_c * sd_h, ch_val + z_c * sd_h)
    }

    effects_rows[[4]] <- data.frame(
      effect = "phi (φ, без поправки: V = w = |φ|)",
      value = round(phi_val, 3),
      ci_perc = "—",
      ci_norm = "—",
      interpretation = paste0(phi_interp, " (funder2019)")
    )
    effects_rows[[5]] <- data.frame(
      effect = "cohenH (h Коэна, по строкам)",
      value = round(ch_val, 3),
      ci_perc = ch_ci_perc,
      ci_norm = ch_ci_norm,
      interpretation = "—"
    )
  }

  count_df <- as.data.frame(tab)
  names(count_df) <- c("row_level", "col_level", "count")

  p <- ggstatsplot::ggbarstats(
    data = sub,
    x = c,
    y = r,
    paired = FALSE,
    conf.level = conf,
    bf.message = FALSE,
    xlab = row_var,
    legend.title = col_var,
    title = paste0("Таблица сопряжённости: ", row_var, " × ", col_var),
    caption = sprintf("Фишер p = %s | V(adj.) = %.3f (%s), w = %.3f%s",
                      format.pval(fisher_res$p.value, digits = 3, eps = .001),
                      cv_adj, cv_adj_interp, cw_val,
                      if (is_2x2) sprintf(", φ = %.3f, h = %.3f", phi_val, ch_val) else "")
  )

  list(
    tables = list(counts = count_df, effects = do.call(rbind, effects_rows)),
    plot = p,
    apa = sprintf(
      "χ²(%d, N = %d) = %.2f, p = %s, V(adj.) = %.3f %s (%s, funder2019; без поправки V = %.3f), w = %.3f%s. Точный тест Фишера: p = %s. Мин. ожид. частота = %.2f.",
      unname(chi_plain$parameter), n, unname(chi_plain$statistic),
      format.pval(chi_plain$p.value, digits = 3, eps = .001),
      cv_adj, cv_adj_ci, cv_adj_interp, cv_val,
      cw_val,
      if (is_2x2) sprintf(", φ = %.3f, h = %.3f %s", phi_val, ch_val, ch_ci_perc) else "",
      format.pval(fisher_res$p.value, digits = 3, eps = .001), min_exp
    ),
    excluded_missing = excluded,
    sample_size = n
  )
}