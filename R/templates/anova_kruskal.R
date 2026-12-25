# Неизменяемый шаблон: anova_kruskal (v1.4.0)
# Назначение: Однофакторный ANOVA (effectsize: eta_squared, omega_squared, epsilon_squared + интерпретации + 95% ДИ),
#             Краскел–Уоллис (rcompanion: epsilonSquared, ordinalEtaSquared, multiVDA) и ggstatsplot::ggbetweenstats
# ВНИМАНИЕ: файл заморожен для целей воспроизводимости исследования.

run_anova_kruskal <- function(df, params, alpha = 0.05) {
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
  k <- nlevels(sub$g)
  stopifnot(k >= 3)
  conf <- 1 - alpha

  fit <- stats::aov(y ~ g, data = sub)
  sm <- summary(fit)[[1]]
  ss_between <- sm[["Sum Sq"]][1]
  ss_within <- sm[["Sum Sq"]][2]
  df_between <- sm[["Df"]][1]
  df_within <- sm[["Df"]][2]
  ms_within <- sm[["Mean Sq"]][2]
  f_val <- sm[["F value"]][1]
  p_anova <- sm[["Pr(>F)"]][1]

  # Величины эффекта ANOVA через пакет effectsize с доверительными интервалами и интерпретациями
  set.seed(20261221)
  es_eta <- effectsize::eta_squared(fit, partial = FALSE, ci = conf, alternative = "two.sided")
  es_omega <- effectsize::omega_squared(fit, partial = FALSE, ci = conf, alternative = "two.sided")
  es_eps_anova <- effectsize::epsilon_squared(fit, partial = FALSE, ci = conf, alternative = "two.sided")

  eta_sq <- es_eta$Eta2[1]
  omega_sq <- es_omega$Omega2[1]
  eps_sq_anova <- es_eps_anova$Epsilon2[1]

  eta_interp <- as.character(effectsize::interpret_eta_squared(eta_sq))
  omega_interp <- as.character(effectsize::interpret_omega_squared(omega_sq))
  eps_anova_interp <- as.character(effectsize::interpret_epsilon_squared(eps_sq_anova))

  # Краскел–Уоллис и величины эффекта rcompanion (bootstrap 95% ДИ)
  kw_res <- stats::kruskal.test(y ~ g, data = sub)
  n <- nrow(sub)
  set.seed(20261221)
  eps_ci <- rcompanion::epsilonSquared(x = sub$y, g = sub$g, ci = TRUE, conf = conf, R = 1000)
  ord_eta_ci <- rcompanion::ordinalEtaSquared(x = sub$y, g = sub$g, ci = TRUE, conf = conf, R = 1000)
  mvda <- rcompanion::multiVDA(y ~ g, data = sub)$pairs

  eps_val <- as.numeric(eps_ci[[1]][1])
  ord_eta_val <- as.numeric(ord_eta_ci[[1]][1])
  eps_kw_interp <- as.character(effectsize::interpret_epsilon_squared(eps_val))
  ord_eta_interp <- as.character(effectsize::interpret_eta_squared(ord_eta_val))

  # Однородность дисперсий (Браун–Форсайт)
  meds <- stats::ave(sub$y, sub$g, FUN = stats::median)
  levene_p <- summary(stats::aov(abs(sub$y - meds) ~ sub$g))[[1]][["Pr(>F)"]][1]

  tukey_tbl <- as.data.frame(stats::TukeyHSD(fit, conf.level = conf)$g)
  tukey_tbl$comparison <- rownames(tukey_tbl)

  p <- ggstatsplot::ggbetweenstats(
    data = sub,
    x = g,
    y = y,
    type = "parametric",
    var.equal = TRUE,
    pairwise.comparisons = TRUE,
    pairwise.display = "significant",
    p.adjust.method = "holm",
    conf.level = conf,
    bf.message = FALSE,
    xlab = group_var,
    ylab = outcome,
    title = paste0("Сравнение групп (ANOVA / Краскел–Уоллис): ", outcome),
    caption = sprintf(
      "effectsize: η² = %.3f (%s), ω² = %.3f (%s), ε² = %.3f | Краскел–Уоллис: H(%d) = %.2f, p = %s, ord. η² = %.3f",
      eta_sq, eta_interp, omega_sq, omega_interp, eps_sq_anova,
      k - 1, unname(kw_res$statistic),
      format.pval(kw_res$p.value, digits = 3, eps = .001),
      ord_eta_val
    )
  )

  list(
    tables = list(
      anova = data.frame(
        source = c("Между группами", "Внутри групп"),
        df = c(df_between, df_within),
        SS = round(c(ss_between, ss_within), 3),
        MS = round(c(sm[["Mean Sq"]][1], ms_within), 3),
        F = c(round(f_val, 3), NA_real_),
        p_value = c(round(p_anova, 4), NA_real_),
        eta_sq = c(round(eta_sq, 3), NA_real_),
        omega_sq = c(round(omega_sq, 3), NA_real_),
        epsilon_sq = c(round(eps_sq_anova, 3), NA_real_)
      ),
      anova_effects_effectsize = data.frame(
        effect = c(
          "effectsize::eta_squared (η²)",
          "effectsize::omega_squared (ω²)",
          "effectsize::epsilon_squared (ε²)"
        ),
        value = round(c(eta_sq, omega_sq, eps_sq_anova), 3),
        ci_95 = c(
          sprintf("[%.3f; %.3f]", es_eta$CI_low[1], es_eta$CI_high[1]),
          sprintf("[%.3f; %.3f]", es_omega$CI_low[1], es_omega$CI_high[1]),
          sprintf("[%.3f; %.3f]", es_eps_anova$CI_low[1], es_eps_anova$CI_high[1])
        ),
        interpretation = c(
          paste0(eta_interp, " (field2013)"),
          paste0(omega_interp, " (field2013)"),
          paste0(eps_anova_interp, " (field2013)")
        )
      ),
      kruskal_effects_rcompanion = data.frame(
        effect = c("rcompanion::epsilonSquared (ε²)", "rcompanion::ordinalEtaSquared (η² орд.)"),
        value = round(c(eps_val, ord_eta_val), 3),
        ci_95 = c(
          sprintf("[%.3f; %.3f]", eps_ci$lower.ci[1], eps_ci$upper.ci[1]),
          sprintf("[%.3f; %.3f]", ord_eta_ci$lower.ci[1], ord_eta_ci$upper.ci[1])
        ),
        interpretation = c(
          paste0(eps_kw_interp, " (field2013)"),
          paste0(ord_eta_interp, " (field2013)")
        )
      ),
      multiVDA = mvda,
      tukey = tukey_tbl
    ),
    plot = p,
    apa = sprintf(
      "ANOVA: F(%d, %d) = %.2f, p = %s, η² = %.3f [%.3f; %.3f] (%s), ω² = %.3f [%.3f; %.3f] (%s), ε² = %.3f [%.3f; %.3f] (%s) (effectsize). Краскел–Уоллис: H(%d) = %.2f, p = %s, ε² = %.3f [%.3f; %.3f] (%s), ord. η² = %.3f [%.3f; %.3f] (%s) (rcompanion).",
      df_between, df_within, f_val, format.pval(p_anova, digits = 3, eps = .001),
      eta_sq, es_eta$CI_low[1], es_eta$CI_high[1], eta_interp,
      omega_sq, es_omega$CI_low[1], es_omega$CI_high[1], omega_interp,
      eps_sq_anova, es_eps_anova$CI_low[1], es_eps_anova$CI_high[1], eps_anova_interp,
      k - 1, unname(kw_res$statistic),
      format.pval(kw_res$p.value, digits = 3, eps = .001),
      eps_val, eps_ci$lower.ci[1], eps_ci$upper.ci[1], eps_kw_interp,
      ord_eta_val, ord_eta_ci$lower.ci[1], ord_eta_ci$upper.ci[1], ord_eta_interp
    ),
    excluded_missing = excluded,
    sample_size = n
  )
}