# Закрытый реестр поддерживаемых статистических шаблонов
# Сгенерировано приложением «ПсихоСтат Студио»
# Все вычисления привязаны к неизменяемым файлам в R/templates/ и их SHA-256.

METHOD_REGISTRY <- list(
  descriptives_normality = list(
    id = "descriptives_normality",
    title = "Описательная статистика и проверка нормальности",
    short_title = "Описательная статистика",
    category = "Описательные методы",
    summary = "Среднее, стандартное отклонение, медиана, межквартильный размах, асимметрия, эксцесс и критерий нормальности (визуализация ggstatsplot::gghistostats).",
    version = "1.1.0",
    file = "R/templates/descriptives_normality.R",
    fn = "run_descriptives_normality",
    sha256 = "9dab86222adeea53fb8dbbd298e977f307a5cd2bb01f936fc71bb8549d3450fd",
    when_to_use = "Первичный разведочный анализ одной числовой шкалы, проверка формы распределения перед выбором параметрического или непараметрического критерия.",
    visualization = "ggstatsplot::gghistostats с нормальной кривой",
    assumptions = c("Числовая или непрерывная шкала измерения", "Не менее 3 валидных наблюдений"),
    effect_sizes = c("Асимметрия", "Эксцесс"),
    roles = list(
        list(key = "variable", label = "Числовая переменная", description = "Показатель тестирования для оценки распределения", kind = "single", required = TRUE, allowed = c("numeric"))
    )
  ),

  independent_groups = list(
    id = "independent_groups",
    title = "Сравнение двух независимых групп (t-Уэлча и Манн–Уитни)",
    short_title = "2 независимые группы",
    category = "Сравнение групп",
    summary = "t-Уэлча (Hedges g при n < 20, Cohen d при n ≥ 20), Манн–Уитни, величины эффекта effectsize/rcompanion с интерпретациями и графиком ggstatsplot::ggbetweenstats.",
    version = "1.4.0",
    file = "R/templates/independent_groups.R",
    fn = "run_independent_groups",
    sha256 = "aaf23314276b0e6f5eb3c40bfbf418a98f524497bc10fb6ca874a85ef88165ca",
    when_to_use = "Сравнение среднего или рангового уровня показателя между двумя непересекающимися группами (например, экспериментальная и контрольная).",
    visualization = "ggstatsplot::ggbetweenstats (скрипичная + коробчатая диаграмма)",
    assumptions = c("Независимость наблюдений между группами", "Ровно 2 категории в группирующей переменной", "При n < 20 основным параметрическим эффектом является Hedges g, при n ≥ 20 — Cohen d"),
    effect_sizes = c("Hedges g (n < 20) / d Коэна (n ≥ 20)", "wilcoxonZ", "wilcoxonR (r)", "wilcoxonRG (rg)", "cliffDelta (δ)", "vda (A Варга–Делани)"),
    roles = list(
        list(key = "outcome", label = "Зависимая переменная", description = "Числовой показатель тестирования", kind = "single", required = TRUE, allowed = c("numeric")),
        list(key = "group", label = "Группирующая переменная (2 группы)", description = "Бинарный признак принадлежности к группе", kind = "single", required = TRUE, allowed = c("binary", "categorical"))
    )
  ),

  paired_samples = list(
    id = "paired_samples",
    title = "Сравнение двух зависимых выборок (до / после)",
    short_title = "Зависимые выборки",
    category = "Сравнение групп",
    summary = "Парный t-критерий (Hedges g при n < 20, Cohen d_z при n ≥ 20) и T-критерий Уилкоксона с эффектами effectsize/rcompanion, интерпретациями и графиком ggstatsplot::ggwithinstats.",
    version = "1.4.0",
    file = "R/templates/paired_samples.R",
    fn = "run_paired_samples",
    sha256 = "1c92410cb2675c614127d6764cea767eeec1ae96d242a5d837e917319801eae7",
    when_to_use = "Оценка динамики одного и того же показателя у тех же испытуемых в двух точках времени (например, до и после терапии).",
    visualization = "ggstatsplot::ggwithinstats (парные траектории)",
    assumptions = c("Пары измерений принадлежат одним и тем же испытуемым", "Не менее 3 полных пар без пропусков", "При n < 20 основным параметрическим эффектом является Hedges g, при n ≥ 20 — Cohen d_z"),
    effect_sizes = c("Hedges g (n < 20) / d_z Коэна (n ≥ 20)", "wilcoxonZ", "wilcoxonPairedR (r)", "wilcoxonPairedRC (rc)"),
    roles = list(
        list(key = "pre", label = "Первое измерение (До)", description = "Числовая переменная исходного среза", kind = "single", required = TRUE, allowed = c("numeric")),
        list(key = "post", label = "Второе измерение (После)", description = "Числовая переменная контрольного среза", kind = "single", required = TRUE, allowed = c("numeric"))
    )
  ),

  anova_kruskal = list(
    id = "anova_kruskal",
    title = "Сравнение 3+ групп: ANOVA (effectsize: η², ω², ε²) и Краскел–Уоллис",
    short_title = "ANOVA и Краскел–Уоллис",
    category = "Сравнение групп",
    summary = "ANOVA с effectsize::eta_squared, omega_squared и epsilon_squared (+ 95% ДИ), Краскел–Уоллис (rcompanion: epsilonSquared, ordinalEtaSquared, multiVDA) и график ggstatsplot::ggbetweenstats.",
    version = "1.4.0",
    file = "R/templates/anova_kruskal.R",
    fn = "run_anova_kruskal",
    sha256 = "2891ae78e255f330683fd8b1a070ccbce2e3ce0651ce2c78b5edd2e17060e4dd",
    when_to_use = "Сравнение одного числового показателя между тремя и более независимыми группами (условиями, возрастными когортами, уровнями образования).",
    visualization = "ggstatsplot::ggbetweenstats (3+ групп с попарными сравнениями)",
    assumptions = c("Независимость наблюдений", "3 и более непустых групп", "Нормальность остатков и однородность дисперсий для ANOVA", "set.seed() фиксирован для воспроизводимости; effectsize считает ДИ аналитически по нецентральному F, rcompanion — через bootstrap"),
    effect_sizes = c("effectsize::eta_squared (η²)", "effectsize::omega_squared (ω²)", "effectsize::epsilon_squared (ε²)", "rcompanion::epsilonSquared", "rcompanion::ordinalEtaSquared", "multiVDA (A, δ, rg)"),
    roles = list(
        list(key = "outcome", label = "Зависимая переменная", description = "Числовой результат тестирования", kind = "single", required = TRUE, allowed = c("numeric")),
        list(key = "group", label = "Фактор (3 и более групп)", description = "Категориальная переменная с тремя и более уровнями", kind = "single", required = TRUE, allowed = c("categorical"))
    )
  ),

  correlation_analysis = list(
    id = "correlation_analysis",
    title = "Корреляционный анализ Пирсона и Спирмена",
    short_title = "Корреляции (r и ρ)",
    category = "Связи и модели",
    summary = "Попарные коэффициенты Пирсона (r) и Спирмена (ρ) с 95% ДИ, интерпретациями effectsize::interpret_r() и коррелограммой ggstatsplot::ggcorrmat.",
    version = "1.2.0",
    file = "R/templates/correlation_analysis.R",
    fn = "run_correlation_analysis",
    sha256 = "8cb1cdc706ff9b0a8e145c61a140194427265d327548583dfd85cc492707582e",
    when_to_use = "Проверка силы и направления линейной или монотонной связи между двумя и более числовыми психологическими шкалами.",
    visualization = "ggstatsplot::ggcorrmat (матрица корреляций)",
    assumptions = c("Числовые или порядковые переменные", "Отсутствие грубых нелинейных зависимостей для Пирсона r"),
    effect_sizes = c("r Пирсона", "ρ Спирмена", "R²"),
    roles = list(
        list(key = "variables", label = "Переменные (минимум 2)", description = "Числовые шкалы для расчёта матрицы корреляций", kind = "multi", required = TRUE, allowed = c("numeric"))
    )
  ),

  reliability_cronbach = list(
    id = "reliability_cronbach",
    title = "Надёжность шкал: альфа Кронбаха (α)",
    short_title = "Альфа Кронбаха",
    category = "Психометрика",
    summary = "Оценка внутренней согласованности опросника: общий коэффициент α Кронбаха с 95% ДИ, корреляции пунктов с остатком шкалы и α при удалении каждого пункта.",
    version = "1.0.0",
    file = "R/templates/reliability_cronbach.R",
    fn = "run_reliability_cronbach",
    sha256 = "7f729b9f97ae37c9a5a9359ab1e78f6d3b0d343347342e37d41df696633bdde9",
    when_to_use = "Психометрическая валидизация или первичная проверка согласованности пунктов нового или адаптируемого опросника.",
    visualization = "Профиль изменения α Кронбаха при удалении пунктов (ggplot2)",
    assumptions = c("Не менее 3 пунктов одной шкалы", "Все пункты кодированы в одном направлении (без неперевёрнутых обратных пунктов)"),
    effect_sizes = c("α Кронбаха", "r пункт–итог"),
    roles = list(
        list(key = "items", label = "Пункты опросника (минимум 3)", description = "Числовые ответы испытуемых на отдельные утверждения шкалы", kind = "multi", required = TRUE, allowed = c("numeric"))
    )
  ),

  linear_regression = list(
    id = "linear_regression",
    title = "Простая и множественная линейная регрессия (OLS)",
    short_title = "Линейная регрессия",
    category = "Связи и модели",
    summary = "Линейная прогностическая модель (B, SE, β, t, R², R² скорр., F, interpret_r2), график ggstatsplot::ggcoefstats и диагностика модели performance::check_model().",
    version = "1.3.0",
    file = "R/templates/linear_regression.R",
    fn = "run_linear_regression",
    sha256 = "f0ef6cfa9e696068c4fbd1131d5895b2aa3ed3ee7d6ede6685d9d888ea7eba09",
    when_to_use = "Оценка вклада одного или нескольких числовых предикторов в предсказание психологического исхода.",
    visualization = "ggstatsplot::ggcoefstats + диагностика performance::check_model()",
    assumptions = c("Линейность связи", "Нормальность и гомоскедастичность остатков", "Отсутствие строгой мультиколлинеарности предикторов", "Отсутствие критически влиятельных выбросов"),
    effect_sizes = c("R²", "R² скорр.", "β стандартизованный"),
    roles = list(
        list(key = "outcome", label = "Зависимая переменная (Y)", description = "Предсказываемый числовой показатель", kind = "single", required = TRUE, allowed = c("numeric")),
        list(key = "predictors", label = "Предикторы (X)", description = "Один или несколько числовых предикторов", kind = "multi", required = TRUE, allowed = c("numeric"))
    )
  ),

  contingency_chi_fisher = list(
    id = "contingency_chi_fisher",
    title = "Таблицы сопряжённости: χ², Фишер, cramerV, cohenW, φ и cohenH",
    short_title = "χ² и точный тест Фишера",
    category = "Категориальные данные",
    summary = "χ² Пирсона, Фишер, effectsize::cramers_v (с поправкой Бергсма, как на графике), rcompanion (cramerV, cohenW, phi, cohenH) с интерпретациями и ggstatsplot::ggbarstats.",
    version = "1.4.0",
    file = "R/templates/contingency_chi_fisher.R",
    fn = "run_contingency_chi_fisher",
    sha256 = "21c36af0b4bb1477179b7de60de800086c087e6e3856b704ba936ef800fb389c",
    when_to_use = "Сравнение частот/долей между независимыми категориями; при малых ожидаемых частотах (< 5) ориентироваться на точный тест Фишера.",
    visualization = "ggstatsplot::ggbarstats (нормированные доли)",
    assumptions = c("Независимые наблюдения; для 2×2 без поправки выполняется V = w = |φ|", "Основным V в тексте и на графике ggbarstats является скорректированный по Бергсма effectsize::cramers_v(adjust = TRUE)", "Положительные меры: bootstrap ДИ типа \"perc\" не пересекает 0 (не для проверки гипотез); \"norm\" может пересекать 0"),
    effect_sizes = c("effectsize::cramers_v (V adj.)", "rcompanion::cramerV (V raw)", "cohenW (w)", "phi (φ, 2×2)", "cohenH (h, 2×2)", "OR (Фишер)"),
    roles = list(
        list(key = "row_var", label = "Строки таблицы (фактор 1)", description = "Первая категориальная или бинарная переменная", kind = "single", required = TRUE, allowed = c("binary", "categorical")),
        list(key = "col_var", label = "Столбцы таблицы (фактор 2)", description = "Вторая категориальная или бинарная переменная", kind = "single", required = TRUE, allowed = c("binary", "categorical"))
    )
  ),

  friedman_kendall = list(
    id = "friedman_kendall",
    title = "Повторные измерения (3+): критерий Фридмана и W Кендалла",
    short_title = "Фридман и W Кендалла",
    category = "Сравнение групп",
    summary = "Непараметрический критерий Фридмана для 3+ зависимых измерений, rcompanion::kendallW (95% ДИ) с интерпретацией effectsize::interpret_kendalls_w() и график ggstatsplot::ggwithinstats.",
    version = "1.2.0",
    file = "R/templates/friedman_kendall.R",
    fn = "run_friedman_kendall",
    sha256 = "09000f3217705ea1c093b6ff53f678835c8d17772c8ee40bde23f5d16ee73efc",
    when_to_use = "Сравнение одного показателя у тех же испытуемых в 3 и более временных точках или условиях при порядковых шкалах или ненормальных распределениях.",
    visualization = "ggstatsplot::ggwithinstats (непараметрический профиль)",
    assumptions = c("Не менее 3 повторных измерений на одних и тех же участниках", "Не менее 4 полных наблюдений без пропусков"),
    effect_sizes = c("kendallW (W Кендалла)"),
    roles = list(
        list(key = "measures", label = "Повторные измерения (минимум 3)", description = "Числовые или порядковые срезы у одних и тех же испытуемых", kind = "multi", required = TRUE, allowed = c("numeric"))
    )
  ),

  paired_contingency_mcnemar = list(
    id = "paired_contingency_mcnemar",
    title = "Парные таблицы 2×2: Мак-Немар, g Коэна (effectsize / rcompanion) и OR",
    short_title = "Мак-Немар и g Коэна",
    category = "Категориальные данные",
    summary = "Анализ парных бинарных исходов (до/после): критерий Мак-Немара, effectsize::cohens_g (|g|), rcompanion::cohenG (g со знаком), OR = b/c и ggstatsplot::ggbarstats(paired = TRUE).",
    version = "1.2.0",
    file = "R/templates/paired_contingency_mcnemar.R",
    fn = "run_paired_contingency_mcnemar",
    sha256 = "dca6e0cb9dd1b40c9b2cb63b107fb1d17efc2e016b23fc7c938072fb52f4a1df",
    when_to_use = "Сравнение бинарного признака (например, наличие/отсутствие симптома) у одних и тех же испытуемых до и после вмешательства.",
    visualization = "ggstatsplot::ggbarstats (paired = TRUE)",
    assumptions = c("Обе переменные бинарные и измерены на одних и тех же участниках", "effectsize::cohens_g возвращает |P − 0.5| (как на графике), rcompanion::cohenG — направленный P − 0.5"),
    effect_sizes = c("effectsize::cohens_g (|g|)", "rcompanion::cohenG (g)", "OR = b/c", "P = b/(b+c)"),
    roles = list(
        list(key = "pre_var", label = "Бинарный исход (До)", description = "Первая бинарная переменная", kind = "single", required = TRUE, allowed = c("binary", "categorical")),
        list(key = "post_var", label = "Бинарный исход (После)", description = "Вторая бинарная переменная", kind = "single", required = TRUE, allowed = c("binary", "categorical"))
    )
  )
)
