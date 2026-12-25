# Неизменяемый шаблон: paired_samples (v1.3.1)
# Назначение: Парные измерения (до/после) + rcompanion + ggstatsplot::ggwithinstats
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

  diff_val <- sub$post - sub$pre
  t_res <- stats::t.test(sub$post, sub$pre, paired = TRUE, conf.level = conf)
  w_res <- stats::wilcox.test(sub$post, sub$pre, paired = TRUE, exact = FALSE)
  cohens_dz <- mean(diff_val) / stats::sd(diff_val)

  # rcompanion: Z-статистика и парные величины эффекта с 95% ДИ
  vals <- c(sub$post, sub$pre)
  grp <- factor(rep(c("post", "pre"), each = n), levels = c("post", "pre"))
  wz <- rcompanion::wilcoxonZ(sub$post, sub$pre, paired = TRUE, exact = FALSE)
  set.seed(20261221)
  wpr_ci <- rcompanion::wilcoxonPairedR(vals, grp, cases = TRUE, ci = TRUE, conf = conf, R = 1000)
  wprc_ci <- rcompanion::wilcoxonPairedRC(vals, grp, ci = TRUE, conf = conf, R = 1000)

  wpr_val <- as.numeric(wpr_ci[[1]][1])
  wprc_val <- as.numeric(wprc_ci[[1]][1])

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
    conf.level = conf,
    bf.message = FALSE,
    xlab = "Этап измерения",
    ylab = "Баллы",
    title = paste0("Динамика измерений: ", pre_var, " → ", post_var),
    caption = sprintf("d_z = %.2f | Уилкоксон: Z = %.2f, r = %.3f, rc = %.3f",
                      cohens_dz, unname(wz), wpr_val, wprc_val)
  )

  effects_tbl <- data.frame(
    effect = c("d_z Коэна", "wilcoxonZ (Z)", "wilcoxonPairedR (r = Z/√n)", "wilcoxonPairedRC (rc)"),
    value = round(c(cohens_dz, unname(wz), wpr_val, wprc_val), 3),
    ci_95 = c(
      "—", "—",
      sprintf("[%.3f; %.3f]", wpr_ci$lower.ci[1], wpr_ci$upper.ci[1]),
      sprintf("[%.3f; %.3f]", wprc_ci$lower.ci[1], wprc_ci$upper.ci[1])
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
      "t(%d) = %.2f, p = %s, d_z = %.2f; Уилкоксон: V = %.1f, Z = %.2f, p = %s, r = %.3f [%.3f; %.3f], rc = %.3f [%.3f; %.3f].",
      t_res$parameter, t_res$statistic, format.pval(t_res$p.value, digits = 3, eps = .001), cohens_dz,
      unname(w_res$statistic), unname(wz), format.pval(w_res$p.value, digits = 3, eps = .001),
      wpr_val, wpr_ci$lower.ci[1], wpr_ci$upper.ci[1],
      wprc_val, wprc_ci$lower.ci[1], wprc_ci$upper.ci[1]
    ),
    excluded_missing = excluded,
    sample_size = n
  )
}