# Неизменяемый шаблон: friedman_kendall (v1.2.0)
# Назначение: Критерий Фридмана (3+ зависимых измерений), rcompanion::kendallW, effectsize::interpret_kendalls_w() и ggstatsplot::ggwithinstats
# ВНИМАНИЕ: файл заморожен для целей воспроизводимости исследования.

run_friedman_kendall <- function(df, params, alpha = 0.05) {
  stopifnot(is.data.frame(df))
  vars <- params$measures
  stopifnot(length(vars) >= 3, all(vars %in% names(df)))
  conf <- 1 - alpha

  mat <- as.data.frame(lapply(vars, function(v) suppressWarnings(as.numeric(df[[v]]))))
  names(mat) <- vars
  excluded <- sum(!stats::complete.cases(mat))
  clean <- mat[stats::complete.cases(mat), , drop = FALSE]
  n <- nrow(clean)
  k <- ncol(clean)
  stopifnot(n >= 4)

  m_raw <- as.matrix(clean)
  fr <- stats::friedman.test(m_raw)
  # kendallW ожидает матрицу: строки = эксперты/условия (или transpose)
  set.seed(20261221)
  kw_ci <- rcompanion::kendallW(t(m_raw), correct = TRUE, ci = TRUE, conf = conf, R = 1000)

  kw_val <- as.numeric(kw_ci[[1]][1])
  kw_interp <- as.character(effectsize::interpret_kendalls_w(kw_val))

  rank_mat <- t(apply(m_raw, 1, rank))
  mean_ranks <- colMeans(rank_mat)

  cond_tbl <- data.frame(
    measure = vars,
    n = n,
    mean = round(colMeans(clean), 3),
    sd = round(apply(clean, 2, stats::sd), 3),
    median = round(apply(clean, 2, stats::median), 3),
    mean_rank = round(mean_ranks, 3)
  )

  effects_tbl <- data.frame(
    effect = "rcompanion::kendallW (W Кендалла)",
    value = round(kw_val, 3),
    ci_95 = sprintf("[%.3f; %.3f]", kw_ci$lower.ci[1], kw_ci$upper.ci[1]),
    interpretation = paste0(kw_interp, " (landis1977)")
  )

  long_df <- data.frame(
    id = rep(seq_len(n), times = k),
    condition = factor(rep(vars, each = n), levels = vars),
    value = as.vector(m_raw)
  )

  p <- ggstatsplot::ggwithinstats(
    data = long_df,
    x = condition,
    y = value,
    subject.id = id,
    type = "nonparametric",
    pairwise.comparisons = TRUE,
    pairwise.display = "significant",
    conf.level = conf,
    bf.message = FALSE,
    xlab = "Условие / срез",
    ylab = "Баллы",
    title = "Повторные измерения (критерий Фридмана)",
    caption = sprintf("rcompanion::kendallW = %.3f, 95%% ДИ [%.3f; %.3f] (%s)",
                      kw_val, kw_ci$lower.ci[1], kw_ci$upper.ci[1], kw_interp)
  )

  list(
    tables = list(conditions = cond_tbl, effects = effects_tbl),
    plot = p,
    apa = sprintf(
      "Критерий Фридмана: χ²(%d, N = %d) = %.2f, p = %s, W Кендалла = %.3f, 95%% ДИ [%.3f; %.3f] (%s, landis1977).",
      unname(fr$parameter), n, unname(fr$statistic),
      format.pval(fr$p.value, digits = 3, eps = .001),
      kw_val, kw_ci$lower.ci[1], kw_ci$upper.ci[1], kw_interp
    ),
    excluded_missing = excluded,
    sample_size = n
  )
}