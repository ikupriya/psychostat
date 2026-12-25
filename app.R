# ПсихоСтат Студио — R + Shiny приложение для воспроизводимого анализа данных
# Внешний вид, структура вкладок и ручной/LLM выбор методов полностью согласованы с веб-версией.
# Запуск: shiny::runApp() из корня проекта в RStudio

library(shiny)
library(bslib)
library(DT)
library(ggplot2)
library(ggstatsplot)
library(effectsize)
library(performance)
library(see)
library(patchwork)
library(readxl)
library(rmarkdown)
library(digest)
library(jsonlite)
library(httr2)
library(rcompanion)

source("R/method_registry.R", encoding = "UTF-8")
source("R/run_template.R", encoding = "UTF-8")
source("R/llm_client.R", encoding = "UTF-8")

# --- Встроенные примеры исследований ---
SAMPLE_STUDIES_R <- list(
  cbt_anxiety = list(
    id = "cbt_anxiety",
    title = "КПТ и снижение тревожности (n = 40)",
    desc = "Две независимые группы, измерения до/после и бинарный исход улучшения.",
    file = "data/cbt_anxiety.csv",
    study_title = "Эффективность краткосрочной КПТ при повышенной тревожности",
    study_desc = "Рандомизированное исследование 40 взрослых участников (20 КПТ, 20 контроль). Измерялась тревожность до и после 8 недель.",
    hypothesis = "Участники группы КПТ продемонстрируют статистически значимо большее снижение тревожности по сравнению с контрольной группой.",
    template_id = "independent_groups",
    params = list(outcome = "Снижение_тревожности", group = "Группа")
  ),
  burnout_personality = list(
    id = "burnout_personality",
    title = "Выгорание по стажу работы (n = 36)",
    desc = "Три группы стажа для ANOVA (η² и ω²), нейротизм и поддержка коллег.",
    file = "data/burnout_personality.csv",
    study_title = "Связь стажа работы, нейротизма и эмоционального истощения",
    study_desc = "Обследованы 36 специалистов в трёх когортах стажа (до 2 лет, 3–7 лет, более 7 лет).",
    hypothesis = "Средний уровень эмоционального истощения различается между специалистами с разным стажем работы.",
    template_id = "anova_kruskal",
    params = list(outcome = "Эмоциональное_истощение", group = "Стаж_группа")
  ),
  stress_reliability = list(
    id = "stress_reliability",
    title = "Надёжность опросника стресса (n = 30)",
    desc = "8 пунктов шкалы Ликерта (1–5) с одним обратным пунктом для α Кронбаха.",
    file = "data/stress_reliability.csv",
    study_title = "Проверка внутренней согласованности краткой шкалы воспринимаемого стресса",
    study_desc = "Пилотная апробация 8-пунктной шкалы воспринимаемого стресса (ответы 1–5) на 30 респондентах.",
    hypothesis = "Шкала обладает приемлемой согласованностью (α >= 0,70), а удаление обратного пункта повышает α.",
    template_id = "reliability_cronbach",
    params = list(items = c("Пункт_1", "Пункт_2", "Пункт_3", "Пункт_4", "Пункт_5", "Пункт_6", "Пункт_7", "Пункт_8"))
  ),
  therapy_outcomes_small = list(
    id = "therapy_outcomes_small",
    title = "Малая клиническая выборка 2×2 (n = 18)",
    desc = "Низкие ожидаемые частоты (< 5) для точного теста Фишера и χ².",
    file = "data/therapy_outcomes_small.csv",
    study_title = "Связь формата сопровождения с достижением ремиссии",
    study_desc = "Пилотные наблюдения по 18 пациентам (очный формат vs только онлайн). Ожидаемые частоты ниже 5.",
    hypothesis = "Доля пациентов в ремиссии выше при очном сопровождении с дневником по сравнению с онлайн-форматом.",
    template_id = "contingency_chi_fisher",
    params = list(row_var = "Формат_терапии", col_var = "Клиническая_ремиссия")
  ),
  friedman_waves = list(
    id = "friedman_waves",
    title = "Лонгитюд 4 среза: Фридман (n = 24)",
    desc = "Четыре повторных измерения для критерия Фридмана и kendallW с 95% ДИ.",
    file = "data/friedman_waves.csv",
    study_title = "Динамика уровня стресса в 4 временных точках программы",
    study_desc = "Повторные измерения воспринимаемого стресса у 24 участников до начала программы (Неделя 0) и на 4-й, 8-й и 12-й неделях.",
    hypothesis = "Уровень воспринимаемого стресса статистически значимо снижается в ходе прохождения 12-недельной программы.",
    template_id = "friedman_kendall",
    params = list(measures = c("Неделя_0", "Неделя_4", "Неделя_8", "Неделя_12"))
  ),
  mcnemar_symptoms = list(
    id = "mcnemar_symptoms",
    title = "Парные бинарные исходы 2×2 (n = 32)",
    desc = "Наличие симптома до/после для критерия Мак-Немара, cohenG и OR = b/c.",
    file = "data/mcnemar_symptoms.csv",
    study_title = "Снижение клинического симптома бессонницы после интервенции",
    study_desc = "У 32 пациентов фиксировали наличие/отсутствие бессонницы («Есть» / «Нет») до и после краткосрочной КПТ.",
    hypothesis = "Доля пациентов с исчезновением симптома значимо превышает долю обратных переходов (cohenG ≠ 0).",
    template_id = "paired_contingency_mcnemar",
    params = list(pre_var = "Симптом_до", post_var = "Симптом_после")
  )
)

template_choices <- stats::setNames(
  names(METHOD_REGISTRY),
  vapply(METHOD_REGISTRY, function(m) m$short_title, character(1))
)

type_label_ru <- function(tp) {
  switch(tp,
    numeric = "Числовой",
    binary = "Бинарный",
    categorical = "Категориальный",
    id = "Идентификатор",
    "Текст"
  )
}

guess_roles_r <- function(df, template_id) {
  meta <- METHOD_REGISTRY[[template_id]]
  cols <- names(df)
  types <- vapply(cols, function(nm) detect_column_type(nm, df[[nm]]), character(1))
  used <- character(0)
  out <- list()
  for (role in meta$roles) {
    cands <- cols[(types %in% role$allowed) & !(cols %in% used)]
    if (identical(role$kind, "single")) {
      fallback <- cols[types %in% role$allowed]
      pick <- if (length(cands) > 0) cands[1] else if (length(fallback) > 0) fallback[1] else cols[1]
      out[[role$key]] <- pick
      used <- c(used, pick)
    } else {
      pool <- cols[types %in% role$allowed]
      if (length(pool) == 0) pool <- cols
      lim <- if (identical(role$key, "items")) min(length(pool), 12) else min(length(pool), 4)
      out[[role$key]] <- pool[seq_len(lim)]
    }
  }
  out
}

# --- Пользовательская тема «ПсихоСтат Студио» (полное соответствие веб-версии) ---
psychostat_theme <- bs_theme(
  version = 5,
  bg = "#F6F8FA",
  fg = "#14202B",
  primary = "#0F5C6E",
  secondary = "#4F6070",
  success = "#047857",
  warning = "#B45309",
  danger = "#BE123C",
  base_font = font_google("Manrope", local = FALSE),
  heading_font = font_google("Source Serif 4", local = FALSE),
  code_font = font_google("JetBrains Mono", local = FALSE),
  "card-bg" = "#FFFFFF",
  "card-border-color" = "#D8E0E8",
  "card-border-radius" = "0.5rem",
  "border-color" = "#D8E0E8",
  "input-bg" = "#F6F8FA",
  "input-border-color" = "#D8E0E8",
  "navbar-bg" = "#FFFFFF"
)

CUSTOM_CSS <- "
  body { background-color: #F6F8FA; color: #14202B; }
  .navbar { background-color: #FFFFFF !important; border-bottom: 1px solid #D8E0E8 !important; padding: 0.65rem 1.5rem; box-shadow: none !important; }
  .navbar-brand { font-family: 'Source Serif 4', Georgia, serif !important; font-size: 1.25rem !important; font-weight: 600 !important; color: #14202B !important; letter-spacing: -0.01em; margin-right: 2rem; }
  .navbar .nav-link { font-size: 0.9rem; font-weight: 500; color: #4F6070 !important; border-bottom: 2px solid transparent; padding: 0.5rem 0.25rem !important; margin-right: 1.5rem; transition: color 150ms ease, border-color 150ms ease; }
  .navbar .nav-link:hover { color: #14202B !important; }
  .navbar .nav-link.active { color: #14202B !important; border-bottom-color: #0F5C6E !important; background: transparent !important; }
  .ps-container { max-width: 1360px; margin: 0 auto; padding: 1.5rem 1.25rem 2.5rem; }
  .ps-hero-title { font-family: 'Source Serif 4', Georgia, serif; font-size: 2rem; font-weight: 600; color: #14202B; letter-spacing: -0.015em; margin-bottom: 0.5rem; line-height: 1.2; }
  .ps-hero-sub { font-size: 0.95rem; color: #4F6070; max-width: 68ch; line-height: 1.6; margin-bottom: 1.5rem; }
  .ps-card { background: #FFFFFF; border: 1px solid #D8E0E8; border-radius: 8px; padding: 1.25rem 1.5rem; margin-bottom: 1.25rem; }
  .ps-card-flush { background: #FFFFFF; border: 1px solid #D8E0E8; border-radius: 8px; overflow: hidden; margin-bottom: 1.25rem; }
  .ps-card-head { padding: 0.9rem 1.25rem; border-bottom: 1px solid #D8E0E8; background: #FFFFFF; display: flex; justify-content: space-between; align-items: center; gap: 0.75rem; }
  .ps-card-title { font-size: 0.95rem; font-weight: 600; color: #14202B; margin: 0; }
  .ps-muted { color: #4F6070; font-size: 0.82rem; }
  .ps-subtle { color: #6E8091; font-size: 0.76rem; }
  .ps-mono { font-family: 'JetBrains Mono', monospace; font-variant-numeric: tabular-nums; }
  .ps-sample-grid { display: grid; grid-template-columns: repeat(2, minmax(0, 1fr)); gap: 0.75rem; }
  @media (max-width: 640px) { .ps-sample-grid { grid-template-columns: 1fr; } }
  .ps-sample-btn { text-align: left !important; background: #FFFFFF !important; border: 1px solid #D8E0E8 !important; border-radius: 8px !important; padding: 0.9rem 1rem !important; color: #14202B !important; transition: border-color 150ms ease, background 150ms ease; width: 100%; }
  .ps-sample-btn:hover { border-color: #0F5C6E !important; background: #E6F1F4 !important; }
  .ps-sample-btn .ps-stitle { font-weight: 600; font-size: 0.86rem; display: block; margin-bottom: 0.25rem; color: #14202B; }
  .ps-sample-btn .ps-sdesc { font-weight: 400; font-size: 0.75rem; color: #4F6070; line-height: 1.45; display: block; white-space: normal; }
  .btn-primary { background-color: #0F5C6E !important; border-color: #0F5C6E !important; font-weight: 500; font-size: 0.88rem; padding: 0.5rem 1.1rem; border-radius: 6px; }
  .btn-primary:hover { background-color: #0B4755 !important; border-color: #0B4755 !important; }
  .btn-outline-ps { background: #FFFFFF !important; border: 1px solid #C2CDD8 !important; color: #14202B !important; font-weight: 500; font-size: 0.86rem; padding: 0.5rem 1rem; border-radius: 6px; }
  .btn-outline-ps:hover { background: #EFF3F6 !important; color: #14202B !important; }
  .ps-apa-box { font-family: 'JetBrains Mono', monospace; font-size: 0.78rem; background: #EFF3F6; border-radius: 6px; padding: 0.75rem 0.95rem; color: #14202B; line-height: 1.55; white-space: pre-wrap; border: none; }
  .ps-code-dark { background: #0F1B24 !important; color: #DCE6EE !important; font-family: 'JetBrains Mono', monospace !important; font-size: 0.76rem !important; line-height: 1.6 !important; padding: 1.1rem 1.25rem !important; margin: 0 !important; border: none !important; border-radius: 0 !important; max-height: 440px; overflow: auto; white-space: pre; }
  .ps-hash-line { font-family: 'JetBrains Mono', monospace; font-size: 0.71rem; color: #6E8091; word-break: break-all; }
  .ps-report-sheet { max-width: 920px; margin: 0 auto; background: #FFFFFF; border: 1px solid #D8E0E8; border-radius: 8px; padding: 2.25rem 2.75rem; }
  .ps-table table { width: 100%; border-collapse: collapse; font-size: 0.82rem; }
  .ps-table thead th { background: #EFF3F6; color: #14202B; font-weight: 600; padding: 0.55rem 0.75rem; border-bottom: 1px solid #D8E0E8; text-align: left; }
  .ps-table tbody td { padding: 0.45rem 0.75rem; border-bottom: 1px solid #E8EEF3; font-family: 'JetBrains Mono', monospace; font-variant-numeric: tabular-nums; font-size: 0.78rem; }
  .ps-lib-item { width: 100%; text-align: left !important; background: #FFFFFF !important; border: 1px solid #D8E0E8 !important; border-radius: 8px !important; padding: 0.85rem 1rem !important; margin-bottom: 0.6rem; color: #14202B !important; }
  .ps-lib-item:hover { border-color: #0F5C6E !important; background: #F0F7F9 !important; }
  .ps-lib-item.is-selected { border-color: #0F5C6E !important; background: #E6F1F4 !important; }
  .ps-rationale { background: #F6F8FA; border: 1px solid #D8E0E8; border-radius: 6px; padding: 0.75rem 0.9rem; font-size: 0.8rem; color: #4F6070; line-height: 1.5; margin-top: 0.75rem; }
  .ps-warn { background: #FFFBEB; border: 1px solid #FDE68A; border-radius: 6px; padding: 0.65rem 0.85rem; font-size: 0.78rem; color: #78350F; margin-top: 0.5rem; }
  .ps-footer { border-top: 1px solid #D8E0E8; background: #FFFFFF; padding: 0.85rem 1.5rem; font-size: 0.76rem; color: #6E8091; margin-top: 2rem; }
  .bslib-sidebar-layout { background: transparent !important; border: none !important; }
  .bslib-sidebar-layout > .sidebar { background: transparent !important; border-right: none !important; padding: 0 0.75rem 0 0; }
"

ui <- page_navbar(
  id = "main_nav",
  title = "ПсихоСтат Студио",
  theme = psychostat_theme,
  fillable = FALSE,
  header = tags$head(tags$style(HTML(CUSTOM_CSS))),

  # -------------------- ВКЛАДКА 1: ДАННЫЕ --------------------
  nav_panel(
    title = "Данные",
    value = "data",
    div(
      class = "ps-container",
      h1(class = "ps-hero-title", "Воспроизводимый анализ психологических данных"),
      p(
        class = "ps-hero-sub",
        "Загрузите таблицу результатов тестирования и сформулируйте гипотезу. Вы можете подобрать статистический метод через LLM или выбрать его вручную из закрытого реестра замороженных R-шаблонов с проверкой SHA-256."
      ),
      fluidRow(
        column(
          width = 6,
          div(
            class = "ps-card",
            h4(class = "ps-card-title", "01. Таблица с данными"),
            p(class = "ps-muted mt-1 mb-3", "Поддерживаются CSV, TSV (UTF-8) и Excel (.xlsx, .xls). Данные обрабатываются локально в текущей сессии."),
            fileInput("data_file", NULL,
              buttonLabel = "Выбрать файл…",
              placeholder = "CSV, TSV или XLSX",
              accept = c(".csv", ".tsv", ".xlsx", ".xls")
            ),
            uiOutput("dataset_status_line")
          ),
          div(
            class = "mt-3",
            h6(style = "font-weight:600; font-size:0.88rem; margin-bottom:0.65rem;", "Встроенные примеры исследований"),
            div(
              class = "ps-sample-grid",
              actionButton("sample_cbt", tagList(
                span(class = "ps-stitle", SAMPLE_STUDIES_R$cbt_anxiety$title),
                span(class = "ps-sdesc", SAMPLE_STUDIES_R$cbt_anxiety$desc)
              ), class = "ps-sample-btn"),
              actionButton("sample_burnout", tagList(
                span(class = "ps-stitle", SAMPLE_STUDIES_R$burnout_personality$title),
                span(class = "ps-sdesc", SAMPLE_STUDIES_R$burnout_personality$desc)
              ), class = "ps-sample-btn"),
              actionButton("sample_reliability", tagList(
                span(class = "ps-stitle", SAMPLE_STUDIES_R$stress_reliability$title),
                span(class = "ps-sdesc", SAMPLE_STUDIES_R$stress_reliability$desc)
              ), class = "ps-sample-btn"),
              actionButton("sample_fisher", tagList(
                span(class = "ps-stitle", SAMPLE_STUDIES_R$therapy_outcomes_small$title),
                span(class = "ps-sdesc", SAMPLE_STUDIES_R$therapy_outcomes_small$desc)
              ), class = "ps-sample-btn"),
              actionButton("sample_friedman", tagList(
                span(class = "ps-stitle", SAMPLE_STUDIES_R$friedman_waves$title),
                span(class = "ps-sdesc", SAMPLE_STUDIES_R$friedman_waves$desc)
              ), class = "ps-sample-btn"),
              actionButton("sample_mcnemar", tagList(
                span(class = "ps-stitle", SAMPLE_STUDIES_R$mcnemar_symptoms$title),
                span(class = "ps-sdesc", SAMPLE_STUDIES_R$mcnemar_symptoms$desc)
              ), class = "ps-sample-btn")
            )
          )
        ),
        column(
          width = 6,
          div(
            class = "ps-card",
            h4(class = "ps-card-title", "02. Описание и научная гипотеза"),
            p(class = "ps-muted mt-1 mb-3", "Эти сведения помогают LLM подобрать критерий и сформулировать отчёт APA 7. Для ручного выбора заполнять поля необязательно."),
            fluidRow(
              column(8, textInput("study_title", "Название исследования", value = SAMPLE_STUDIES_R$cbt_anxiety$study_title, width = "100%")),
              column(4, selectInput("alpha", "Уровень α", choices = c("0.05" = 0.05, "0.01" = 0.01, "0.001" = 0.001), selected = 0.05, width = "100%"))
            ),
            textAreaInput("study_desc", "Описание данных и дизайна", value = SAMPLE_STUDIES_R$cbt_anxiety$study_desc, rows = 3, width = "100%"),
            textAreaInput("hypothesis", "Научная гипотеза", value = SAMPLE_STUDIES_R$cbt_anxiety$hypothesis, rows = 3, width = "100%"),
            div(
              class = "d-flex flex-wrap gap-2 mt-3",
              actionButton("btn_llm_select", "Подобрать метод через LLM", class = "btn btn-primary"),
              actionButton("btn_go_manual", "Выбрать метод вручную →", class = "btn btn-outline-ps")
            )
          )
        )
      ),
      div(
        class = "ps-card-flush mt-3",
        div(class = "ps-card-head", h5(class = "ps-card-title", "Профиль столбцов")),
        div(class = "p-3 ps-table", tableOutput("column_profile_table"))
      ),
      div(
        class = "ps-card-flush",
        div(class = "ps-card-head", h5(class = "ps-card-title", "Предпросмотр таблицы данных")),
        div(class = "p-3", DTOutput("preview_table"))
      )
    )
  ),

  # -------------------- ВКЛАДКА 2: АНАЛИЗ --------------------
  nav_panel(
    title = "Анализ",
    value = "analysis",
    div(
      class = "ps-container",
      fluidRow(
        column(
          width = 4,
          div(
            class = "ps-card",
            div(
              class = "d-flex justify-content-between align-items-center mb-2",
              h5(class = "ps-card-title", "Шаблон анализа"),
              actionLink("btn_llm_select_2", "Подобрать через LLM", style = "font-size:0.78rem; color:#0F5C6E; text-decoration:none; font-weight:500;")
            ),
            selectInput("template_id", label = NULL, choices = template_choices, selected = "independent_groups", width = "100%"),
            uiOutput("template_meta_box")
          ),
          div(
            class = "ps-card",
            h5(class = "ps-card-title mb-2", "Роли переменных"),
            uiOutput("role_selectors"),
            actionButton("btn_run", "Выполнить неизменяемый шаблон", class = "btn btn-primary w-100 mt-3")
          )
        ),
        column(
          width = 8,
          div(
            class = "ps-card",
            uiOutput("result_headline_ui"),
            div(class = "ps-apa-box mt-3", textOutput("apa_output"))
          ),
          div(
            class = "ps-card-flush",
            div(
              class = "ps-card-head",
              h5(class = "ps-card-title", "Научная визуализация"),
              actionLink("btn_go_report", "Перейти к отчёту и PDF →", style = "font-size:0.8rem; color:#0F5C6E; text-decoration:none; font-weight:500;")
            ),
            div(class = "p-3", plotOutput("result_plot", height = "370px"))
          ),
          uiOutput("diagnostics_plot_card"),
          uiOutput("result_tables_ui"),
          div(
            class = "ps-card-flush",
            div(
              class = "ps-card-head",
              div(
                h5(class = "ps-card-title", "Неизменяемый код R для воспроизводимости"),
                uiOutput("readonly_hash_label")
              ),
              downloadButton("btn_download_r", "Скачать .R", class = "btn btn-outline-ps btn-sm")
            ),
            tags$pre(class = "ps-code-dark", textOutput("readonly_r_code"))
          )
        )
      )
    )
  ),

  # -------------------- ВКЛАДКА 3: ОТЧЁТ И PDF --------------------
  nav_panel(
    title = "Отчёт и PDF",
    value = "report",
    div(
      class = "ps-container",
      div(
        class = "ps-card d-flex flex-wrap justify-content-between align-items-center gap-3",
        div(
          h5(class = "ps-card-title", "Текстовая интерпретация и экспорт PDF"),
          p(class = "ps-muted mb-0 mt-1", "На втором этапе LLM получает только готовые численные результаты. Любой раздел можно отредактировать вручную перед сохранением PDF.")
        ),
        div(
          class = "d-flex flex-wrap gap-2",
          actionButton("btn_llm_interpret", "Сформировать описание (LLM)", class = "btn btn-primary"),
          downloadButton("btn_download_pdf", "Сохранить в PDF", class = "btn btn-outline-ps")
        )
      ),
      div(
        class = "ps-report-sheet",
        h2(style = "font-family:'Source Serif 4', serif; font-size:1.75rem; font-weight:600; margin-bottom:0.25rem;", textOutput("report_title_preview")),
        p(class = "ps-muted mb-4", textOutput("report_meta_preview")),
        textAreaInput("rep_summary", "1. Краткий итог проверки гипотезы", rows = 3, width = "100%"),
        textAreaInput("rep_apa", "2. Статистический отчёт (формат APA 7)", rows = 3, width = "100%"),
        textAreaInput("rep_assumptions", "3. Анализ статистических допущений", rows = 3, width = "100%"),
        textAreaInput("rep_interp", "4. Психологическая интерпретация", rows = 4, width = "100%"),
        textAreaInput("rep_limits", "5. Ограничения и рекомендации", rows = 3, width = "100%"),
        checkboxInput("include_r_in_pdf", "Включить неизменяемый R-код в приложение PDF", value = TRUE)
      )
    )
  ),

  # -------------------- ВКЛАДКА 4: БИБЛИОТЕКА R --------------------
  nav_panel(
    title = "Библиотека R",
    value = "library",
    div(
      class = "ps-container",
      h1(class = "ps-hero-title", style = "font-size:1.75rem;", "Библиотека неизменяемых R-шаблонов"),
      p(class = "ps-hero-sub", "Все 10 статистических процедур заморожены в коде и снабжены контрольной суммой SHA-256. Визуализации построены на ggstatsplot (9 из 10 шаблонов; reliability_cronbach — ggplot2), диагностика линейной регрессии — через performance::check_model() (see + patchwork), величины эффекта ANOVA — через effectsize, непараметрические и сопряжённости — через rcompanion."),
      fluidRow(
        column(5, uiOutput("library_list_ui")),
        column(7, uiOutput("library_detail_ui"))
      )
    )
  ),

  # -------------------- ВКЛАДКА 5: СРЕДА И ПАКЕТЫ R --------------------
  nav_panel(
    title = "Пакеты R",
    value = "environment",
    div(
      class = "ps-container",
      h1(class = "ps-hero-title", style = "font-size:1.75rem;", "Среда и использованные пакеты R"),
      p(class = "ps-hero-sub", "Точная версия интерпретатора R и актуальные версии всех установленных пакетов текущей сессии для обеспечения воспроизводимости исследования."),
      div(
        class = "ps-card",
        uiOutput("r_runtime_summary_ui")
      ),
      div(
        class = "ps-card-flush",
        div(
          class = "ps-card-head",
          h5(class = "ps-card-title", "Список пакетов R и их версии"),
          div(
            class = "d-flex flex-wrap gap-2",
            downloadButton("btn_download_pkgs_csv", "Скачать CSV", class = "btn btn-outline-ps btn-sm"),
            downloadButton("btn_download_session_info", "Скачать sessionInfo.txt", class = "btn btn-primary btn-sm")
          )
        ),
        div(class = "p-3 ps-table", tableOutput("r_packages_table"))
      ),
      div(
        class = "ps-card-flush",
        div(class = "ps-card-head", h5(class = "ps-card-title", "Полный вывод sessionInfo()")),
        tags$pre(class = "ps-code-dark", textOutput("session_info_text"))
      )
    )
  ),

  footer = div(
    class = "ps-footer",
    div(
      style = "max-width:1360px; margin:0 auto; display:flex; justify-content:space-between; flex-wrap:wrap; gap:0.5rem;",
      span("ПсихоСтат Студио · воспроизводимые шаблоны R + Shiny с проверкой SHA-256"),
      span("Данные обрабатываются локально в вашей сессии R")
    )
  )
)

server <- function(input, output, session) {
  rv <- reactiveValues(
    df = NULL,
    dataset_name = "",
    result = NULL,
    selection_source = "manual",
    rationale = METHOD_REGISTRY$independent_groups$when_to_use,
    warnings = character(0),
    alternatives = c("paired_samples", "contingency_chi_fisher"),
    pending_params = NULL,
    lib_selected = "contingency_chi_fisher"
  )

  load_sample_by_id <- function(sample_id, silent = FALSE) {
    s <- SAMPLE_STUDIES_R[[sample_id]]
    if (is.null(s) || !file.exists(s$file)) return(invisible(NULL))
    df <- utils::read.csv(s$file, check.names = FALSE, fileEncoding = "UTF-8")
    rv$df <- df
    rv$dataset_name <- basename(s$file)
    updateTextInput(session, "study_title", value = s$study_title)
    updateTextAreaInput(session, "study_desc", value = s$study_desc)
    updateTextAreaInput(session, "hypothesis", value = s$hypothesis)
    rv$pending_params <- s$params
    rv$selection_source <- "manual"
    rv$rationale <- METHOD_REGISTRY[[s$template_id]]$when_to_use
    rv$warnings <- character(0)
    rv$alternatives <- character(0)
    updateSelectInput(session, "template_id", selected = s$template_id)

    tryCatch({
      rv$result <- run_registered_template(df, s$template_id, s$params, as.numeric(input$alpha %||% 0.05))
      updateTextAreaInput(session, "rep_apa", value = rv$result$apa)
    }, error = function(e) {
      rv$result <- NULL
    })
    if (!silent) {
      showNotification(paste0("Загружен пример «", s$title, "»"), type = "message")
    }
  }

  # Автозагрузка первого примера при старте (как в веб-превью)
  observe({
    if (is.null(rv$df)) {
      isolate(load_sample_by_id("cbt_anxiety", silent = TRUE))
    }
  })

  # Кнопки встроенных примеров
  observeEvent(input$sample_cbt, load_sample_by_id("cbt_anxiety"))
  observeEvent(input$sample_burnout, load_sample_by_id("burnout_personality"))
  observeEvent(input$sample_reliability, load_sample_by_id("stress_reliability"))
  observeEvent(input$sample_fisher, load_sample_by_id("therapy_outcomes_small"))
  observeEvent(input$sample_friedman, load_sample_by_id("friedman_waves"))
  observeEvent(input$sample_mcnemar, load_sample_by_id("mcnemar_symptoms"))

  # Загрузка пользовательского файла
  observeEvent(input$data_file, {
    req(input$data_file)
    ext <- tolower(tools::file_ext(input$data_file$name))
    df <- tryCatch({
      if (ext %in% c("xlsx", "xls")) {
        as.data.frame(readxl::read_excel(input$data_file$datapath))
      } else if (ext == "tsv") {
        utils::read.delim(input$data_file$datapath, check.names = FALSE, fileEncoding = "UTF-8")
      } else {
        utils::read.csv(input$data_file$datapath, check.names = FALSE, fileEncoding = "UTF-8")
      }
    }, error = function(e) {
      showNotification(paste("Ошибка чтения файла:", e$message), type = "error")
      NULL
    })
    if (!is.null(df)) {
      rv$df <- df
      rv$dataset_name <- input$data_file$name
      rv$result <- NULL
      rv$pending_params <- guess_roles_r(df, input$template_id)
      showNotification(sprintf("Таблица «%s» загружена (%d строк)", input$data_file$name, nrow(df)), type = "message")
    }
  })

  # Кнопки навигации (включая РУЧНОЙ выбор метода!)
  observeEvent(input$btn_go_manual, {
    nav_select("main_nav", "analysis")
  })
  observeEvent(input$btn_go_report, {
    nav_select("main_nav", "report")
  })

  output$dataset_status_line <- renderUI({
    req(rv$df)
    tags$div(
      class = "pt-2 mt-2 border-top d-flex justify-content-between flex-wrap gap-2 ps-mono",
      style = "font-size:0.75rem; color:#4F6070;",
      span(style = "font-weight:600; color:#14202B;", rv$dataset_name),
      span(sprintf("%d строк · %d столбцов", nrow(rv$df), ncol(rv$df)))
    )
  })

  output$column_profile_table <- renderTable({
    req(rv$df)
    profs <- profile_dataframe(rv$df)
    data.frame(
      "Столбец" = vapply(profs, function(p) p$name, character(1)),
      "Тип" = vapply(profs, function(p) type_label_ru(p$type), character(1)),
      "Валидных" = vapply(profs, function(p) p$valid_count, integer(1)),
      "Пропуски" = vapply(profs, function(p) p$missing_count, integer(1)),
      "Уник." = vapply(profs, function(p) p$unique_count, integer(1)),
      "Примеры значений" = vapply(profs, function(p) paste(p$sample_values, collapse = ", "), character(1)),
      check.names = FALSE
    )
  }, striped = FALSE, hover = TRUE, width = "100%")

  output$preview_table <- renderDT({
    req(rv$df)
    datatable(rv$df, options = list(pageLength = 8, scrollX = TRUE, language = list(search = "Поиск:")))
  })

  # При ручной смене шаблона обновляем описание
  observeEvent(input$template_id, {
    meta <- METHOD_REGISTRY[[input$template_id]]
    if (!is.null(meta) && is.null(rv$pending_params)) {
      rv$selection_source <- "manual"
      rv$rationale <- meta$when_to_use
      rv$warnings <- character(0)
      rv$alternatives <- character(0)
    }
  }, ignoreInit = TRUE)

  output$template_meta_box <- renderUI({
    req(input$template_id)
    meta <- METHOD_REGISTRY[[input$template_id]]
    tagList(
      div(class = "ps-hash-line mt-1", sprintf("v%s · SHA-256 %s", meta$version, substr(meta$sha256, 1, 16))),
      if (nzchar(rv$rationale)) {
        div(
          class = "ps-rationale",
          tags$div(style = "font-weight:600; color:#14202B; margin-bottom:0.25rem;",
            if (identical(rv$selection_source, "llm")) "Обоснование выбора (LLM)" else "Описание выбранного метода"
          ),
          rv$rationale
        )
      },
      if (length(rv$warnings) > 0) {
        div(class = "ps-warn", lapply(rv$warnings, function(w) tags$div(paste("•", w))))
      }
    )
  })

  output$role_selectors <- renderUI({
    req(rv$df, input$template_id)
    meta <- METHOD_REGISTRY[[input$template_id]]
    cols <- names(rv$df)
    defaults <- if (!is.null(rv$pending_params)) rv$pending_params else guess_roles_r(rv$df, input$template_id)
    isolate({ rv$pending_params <- NULL })

    lapply(meta$roles, function(role) {
      sel <- defaults[[role$key]]
      if (!is.null(sel)) sel <- intersect(as.character(sel), cols)
      if (identical(role$kind, "multi")) {
        checkboxGroupInput(
          inputId = paste0("role_", role$key),
          label = tagList(
            tags$span(style = "font-weight:600; font-size:0.82rem;", role$label),
            tags$div(class = "ps-subtle", role$description)
          ),
          choices = cols,
          selected = sel
        )
      } else {
        selectInput(
          inputId = paste0("role_", role$key),
          label = tagList(
            tags$span(style = "font-weight:600; font-size:0.82rem;", role$label),
            tags$div(class = "ps-subtle", role$description)
          ),
          choices = cols,
          selected = if (length(sel) > 0) sel[1] else cols[1],
          width = "100%"
        )
      }
    })
  })

  # Этап 1 LLM (доступен с обеих вкладок)
  trigger_llm_select <- function() {
    req(rv$df)
    withProgress(message = "Обращение к LLM для подбора метода…", {
      tryCatch({
        sel <- llm_select_method(rv$df, input$study_desc, input$hypothesis)
        rv$selection_source <- "llm"
        rv$rationale <- sel$rationale %||% METHOD_REGISTRY[[sel$template_id]]$when_to_use
        rv$warnings <- unlist(sel$warnings %||% character(0))
        rv$alternatives <- unlist(sel$alternatives %||% character(0))
        rv$pending_params <- sel$params
        updateSelectInput(session, "template_id", selected = sel$template_id)
        nav_select("main_nav", "analysis")
        showNotification(paste("Рекомендован метод:", METHOD_REGISTRY[[sel$template_id]]$short_title), type = "message")
      }, error = function(e) {
        showNotification(paste("LLM недоступна:", e$message), type = "warning", duration = 8)
      })
    })
  }
  observeEvent(input$btn_llm_select, trigger_llm_select())
  observeEvent(input$btn_llm_select_2, trigger_llm_select())

  # Выполнение неизменяемого шаблона с проверкой SHA-256
  observeEvent(input$btn_run, {
    req(rv$df, input$template_id)
    meta <- METHOD_REGISTRY[[input$template_id]]
    params <- list()
    for (role in meta$roles) {
      params[[role$key]] <- input[[paste0("role_", role$key)]]
    }
    tryCatch({
      rv$result <- run_registered_template(
        df = rv$df,
        template_id = input$template_id,
        params = params,
        alpha = as.numeric(input$alpha)
      )
      updateTextAreaInput(session, "rep_apa", value = rv$result$apa)
      showNotification("Расчёт по неизменяемому шаблону выполнен.", type = "message")
    }, error = function(e) {
      showNotification(paste("Ошибка расчёта:", e$message), type = "error", duration = 8)
    })
  })

  output$result_headline_ui <- renderUI({
    if (is.null(rv$result)) {
      return(tagList(
        h4(style = "font-family:'Source Serif 4', serif; font-weight:600;", "Готово к запуску расчёта"),
        p(class = "ps-muted mb-0", "Проверьте выбранный метод и роли переменных слева, затем нажмите «Выполнить неизменяемый шаблон».")
      ))
    }
    tagList(
      div(class = "ps-subtle ps-mono", sprintf("%s · n = %d · исключено пропусков: %d · α = %s",
        rv$result$meta$short_title, rv$result$sample_size, rv$result$excluded_missing, input$alpha)),
      h3(style = "font-family:'Source Serif 4', serif; font-size:1.45rem; font-weight:600; margin-top:0.35rem; margin-bottom:0;",
        rv$result$meta$title)
    )
  })

  output$apa_output <- renderText({
    if (is.null(rv$result)) "После расчёта здесь появится готовая строка статистики в формате APA 7." else rv$result$apa
  })

  output$result_plot <- renderPlot({
    req(rv$result)
    rv$result$plot
  }, res = 110)

  output$diagnostics_plot <- renderPlot({
    req(rv$result, rv$result$diagnostics_plot)
    rv$result$diagnostics_plot
  }, res = 100)

  output$diagnostics_plot_card <- renderUI({
    req(rv$result)
    if (is.null(rv$result$diagnostics_plot)) return(NULL)
    div(
      class = "ps-card-flush",
      div(
        class = "ps-card-head",
        h5(class = "ps-card-title", "Диагностика модели (performance::check_model)"),
        span(class = "ps-subtle", "пакеты performance · see · patchwork")
      ),
      div(class = "p-3", plotOutput("diagnostics_plot", height = "660px"))
    )
  })

  output$result_tables_ui <- renderUI({
    req(rv$result)
    lapply(names(rv$result$tables), function(nm) {
      div(
        class = "ps-card-flush",
        div(class = "ps-card-head", h5(class = "ps-card-title", nm)),
        div(class = "p-3 ps-table", renderTable(rv$result$tables[[nm]], hover = TRUE, width = "100%"))
      )
    })
  })

  output$readonly_hash_label <- renderUI({
    req(input$template_id)
    meta <- METHOD_REGISTRY[[input$template_id]]
    div(class = "ps-hash-line", sprintf("%s · SHA-256: %s", meta$file, meta$sha256))
  })

  output$readonly_r_code <- renderText({
    req(input$template_id)
    meta <- METHOD_REGISTRY[[input$template_id]]
    read_template_utf8(meta$file)
  })

  output$btn_download_r <- downloadHandler(
    filename = function() paste0(input$template_id, ".R"),
    content = function(file) {
      meta <- METHOD_REGISTRY[[input$template_id]]
      writeLines(read_template_utf8(meta$file), file, useBytes = TRUE)
    }
  )

  # --- Вкладка 3: Отчёт и PDF ---
  output$report_title_preview <- renderText({ input$study_title })
  output$report_meta_preview <- renderText({
    if (is.null(rv$result)) {
      "Выполните расчёт на вкладке «Анализ», чтобы привязать статистики и SHA-256 к отчёту."
    } else {
      sprintf("Метод: %s (v%s) · SHA-256: %s… · n = %d",
        rv$result$meta$short_title, rv$result$meta$version,
        substr(rv$result$meta$sha256, 1, 16), rv$result$sample_size)
    }
  })

  observeEvent(input$btn_llm_interpret, {
    req(rv$result)
    withProgress(message = "Подготовка академического описания…", {
      tryCatch({
        rep <- llm_interpret_results(input$hypothesis, rv$result)
        updateTextAreaInput(session, "rep_summary", value = rep$executive_summary %||% "")
        updateTextAreaInput(session, "rep_apa", value = rep$apa_statement %||% rv$result$apa)
        updateTextAreaInput(session, "rep_assumptions", value = rep$assumptions_discussion %||% "")
        updateTextAreaInput(session, "rep_interp", value = rep$psychological_interpretation %||% "")
        updateTextAreaInput(session, "rep_limits", value = rep$limitations %||% "")
        showNotification("Текстовое описание сформировано.", type = "message")
      }, error = function(e) {
        showNotification(paste("Ошибка LLM:", e$message), type = "warning", duration = 8)
      })
    })
  })

  output$btn_download_pdf <- downloadHandler(
    filename = function() paste0("psychostat_report_", Sys.Date(), ".pdf"),
    content = function(file) {
      req(rv$result)
      temp_rmd <- file.path(tempdir(), "report_template.Rmd")
      file.copy("report_template.Rmd", temp_rmd, overwrite = TRUE)
      rmarkdown::render(
        input = temp_rmd,
        output_file = file,
        params = list(
          study_title = input$study_title,
          hypothesis = input$hypothesis,
          result = rv$result,
          rep_summary = input$rep_summary,
          rep_apa = input$rep_apa,
          rep_assumptions = input$rep_assumptions,
          rep_interp = input$rep_interp,
          rep_limits = input$rep_limits,
          include_r_code = isTRUE(input$include_r_in_pdf)
        ),
        envir = new.env(parent = globalenv())
      )
    }
  )

  # --- Вкладка 4: Библиотека R ---
  output$library_list_ui <- renderUI({
    lapply(names(METHOD_REGISTRY), function(id) {
      m <- METHOD_REGISTRY[[id]]
      is_sel <- identical(rv$lib_selected, id)
      actionButton(
        inputId = paste0("lib_pick_", id),
        label = tagList(
          div(class = "d-flex justify-content-between ps-subtle ps-mono",
            span(paste0(m$category, " · v", m$version)),
            span(substr(m$sha256, 1, 8))
          ),
          div(style = "font-weight:600; font-size:0.88rem; margin-top:0.2rem; color:#14202B;", m$short_title),
          div(style = "font-size:0.75rem; color:#4F6070; margin-top:0.15rem; white-space:normal; line-height:1.4;", m$summary)
        ),
        class = paste("ps-lib-item", if (is_sel) "is-selected" else "")
      )
    })
  })

  lapply(names(METHOD_REGISTRY), function(id) {
    observeEvent(input[[paste0("lib_pick_", id)]], {
      rv$lib_selected <- id
    })
  })

  output$library_detail_ui <- renderUI({
    m <- METHOD_REGISTRY[[rv$lib_selected]]
    req(m)
    div(
      class = "ps-card-flush",
      div(
        class = "p-4 border-bottom",
        div(class = "ps-subtle ps-mono", sprintf("Неизменяемый код · %s · v%s", m$file, m$version)),
        h3(style = "font-family:'Source Serif 4', serif; font-size:1.35rem; font-weight:600; margin-top:0.35rem;", m$title),
        p(class = "ps-muted", style = "line-height:1.55;", m$when_to_use),
        fluidRow(
          column(6, div(style = "font-size:0.78rem;", tags$strong("Размеры эффекта: "), paste(m$effect_sizes, collapse = " · "))),
          column(6, div(style = "font-size:0.78rem;", tags$strong("Визуализация: "), m$visualization))
        ),
        div(
          class = "mt-2",
          style = "font-size:0.78rem;",
          tags$strong("Допущения:"),
          tags$ul(class = "mb-2 mt-1", lapply(m$assumptions, function(a) tags$li(a)))
        ),
        div(class = "ps-hash-line mb-3", paste("SHA-256:", m$sha256)),
        actionButton("btn_lib_apply", "Применить к текущим данным →", class = "btn btn-primary btn-sm")
      ),
      tags$pre(class = "ps-code-dark", read_template_utf8(m$file))
    )
  })

  observeEvent(input$btn_lib_apply, {
    req(rv$lib_selected)
    if (!is.null(rv$df)) {
      rv$pending_params <- guess_roles_r(rv$df, rv$lib_selected)
    }
    updateSelectInput(session, "template_id", selected = rv$lib_selected)
    nav_select("main_nav", "analysis")
  })

  # --- Вкладка 5: Среда и пакеты R ---
  get_r_packages_df <- function() {
    rows <- lapply(R_PACKAGES_INFO, function(p) {
      ver <- tryCatch(
        if (requireNamespace(p$name, quietly = TRUE)) as.character(utils::packageVersion(p$name)) else "Не установлен",
        error = function(e) "Не установлен"
      )
      data.frame(
        "Пакет" = p$name,
        "Версия" = ver,
        "Категория" = p$category,
        "Назначение" = p$purpose,
        "Где используется" = p$used_in,
        check.names = FALSE,
        stringsAsFactors = FALSE
      )
    })
    do.call(rbind, rows)
  }

  output$r_runtime_summary_ui <- renderUI({
    pkgs_df <- get_r_packages_df()
    installed_n <- sum(pkgs_df[["Версия"]] != "Не установлен")
    fluidRow(
      column(
        4,
        div(class = "ps-subtle", "ВЕРСИЯ R"),
        div(class = "ps-mono", style = "font-size:1.05rem; font-weight:600; margin-top:0.25rem;", R.version.string),
        div(class = "ps-muted mt-1", sprintf("Релиз: %s-%s-%s", R.version$year, R.version$month, R.version$day))
      ),
      column(
        4,
        div(class = "ps-subtle", "ПЛАТФОРМА / СИСТЕМА"),
        div(class = "ps-mono", style = "font-size:0.9rem; font-weight:600; margin-top:0.25rem;", R.version$platform),
        div(class = "ps-muted mt-1", Sys.info()[["sysname"]])
      ),
      column(
        4,
        div(class = "ps-subtle", "УСТАНОВЛЕНО ПАКЕТОВ"),
        div(class = "ps-mono", style = "font-size:1.05rem; font-weight:600; margin-top:0.25rem;", sprintf("%d из %d", installed_n, nrow(pkgs_df))),
        div(class = "ps-muted mt-1", paste("Проверка:", format(Sys.time(), "%d.%m.%Y %H:%M")))
      )
    )
  })

  output$r_packages_table <- renderTable({
    get_r_packages_df()
  }, striped = FALSE, hover = TRUE, width = "100%")

  output$session_info_text <- renderText({
    paste(utils::capture.output(utils::sessionInfo()), collapse = "\n")
  })

  output$btn_download_pkgs_csv <- downloadHandler(
    filename = function() paste0("r_packages_versions_", Sys.Date(), ".csv"),
    content = function(file) {
      utils::write.csv(get_r_packages_df(), file, row.names = FALSE, fileEncoding = "UTF-8")
    }
  )

  output$btn_download_session_info <- downloadHandler(
    filename = function() paste0("sessionInfo_", Sys.Date(), ".txt"),
    content = function(file) {
      lines <- c(
        paste0("ПсихоСтат Студио — информация о среде R (", format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"), ")"),
        R.version.string,
        "",
        utils::capture.output(utils::sessionInfo())
      )
      writeLines(lines, file, useBytes = TRUE)
    }
  )
}

R_PACKAGES_INFO <- list(
  list(name = "base", category = "Базовые пакеты R", purpose = "Базовые структуры данных, матричные операции и управление воспроизводимостью (set.seed).", used_in = "Все шаблоны", required = TRUE),
  list(name = "stats", category = "Базовые пакеты R", purpose = "Базовые критерии и модели: t.test, wilcox.test, aov, lm, cor.test, chisq.test, fisher.test, mcnemar.test, friedman.test, shapiro.test.", used_in = "Все шаблоны", required = TRUE),
  list(name = "utils", category = "Базовые пакеты R", purpose = "Чтение и экспорт таблиц CSV/TSV, извлечение версий пакетов и sessionInfo().", used_in = "Приложение и экспорт", required = TRUE),
  list(name = "grDevices", category = "Базовые пакеты R", purpose = "Графические устройства и вспомогательные расчёты (правило Стёрджеса для гистограмм).", used_in = "descriptives_normality", required = TRUE),
  list(name = "ggstatsplot", category = "Визуализация", purpose = "Публикационные графики со встроенной статистикой: gghistostats, ggbetweenstats, ggwithinstats, ggcorrmat, ggcoefstats, ggbarstats.", used_in = "9 из 10 шаблонов", required = TRUE),
  list(name = "ggplot2", category = "Визуализация", purpose = "Основа визуализации и столбчатый график α Кронбаха при удалении пункта.", used_in = "reliability_cronbach и графические слои", required = TRUE),
  list(name = "effectsize", category = "Аналитика", purpose = "Величины эффекта для дисперсионного анализа: eta_squared(), omega_squared(), epsilon_squared() с 95% ДИ (нецентральное F-распределение).", used_in = "anova_kruskal", required = TRUE),
  list(name = "rcompanion", category = "Аналитика", purpose = "Непараметрические величины эффекта и меры для таблиц сопряжённости с bootstrap 95% ДИ: cliffDelta, vda, multiVDA, wilcoxonZ/R/RG/PairedR/PairedRC, epsilonSquared, ordinalEtaSquared, kendallW, cramerV, cohenW, phi, cohenH, cohenG.", used_in = "independent_groups, paired_samples, anova_kruskal, contingency_chi_fisher, friedman_kendall, paired_contingency_mcnemar", required = TRUE),
  list(name = "performance", category = "Аналитика", purpose = "Комплексная диагностика регрессионной модели: performance::check_model() (линейность, гомогенность дисперсии, нормальность остатков, влиятельные наблюдения, коллинеарность VIF).", used_in = "linear_regression", required = TRUE),
  list(name = "see", category = "Визуализация", purpose = "Метод отрисовки plot() и академические темы для объектов easystats / performance::check_model().", used_in = "linear_regression", required = TRUE),
  list(name = "patchwork", category = "Визуализация", purpose = "Компоновка нескольких диагностических панелей performance::check_model() в единую сетку графиков.", used_in = "linear_regression", required = TRUE),
  list(name = "shiny", category = "Приложение Shiny", purpose = "Реактивный веб-интерфейс экспортируемого проекта R + Shiny.", used_in = "app.R", required = TRUE),
  list(name = "bslib", category = "Приложение Shiny", purpose = "Светлая академическая тема Bootstrap 5 со шрифтами Source Serif 4, Manrope и JetBrains Mono.", used_in = "app.R", required = TRUE),
  list(name = "DT", category = "Приложение Shiny", purpose = "Интерактивный предпросмотр загруженных таблиц данных с поиском и пагинацией.", used_in = "app.R", required = TRUE),
  list(name = "readxl", category = "Приложение Shiny", purpose = "Импорт пользовательских файлов Excel (.xlsx, .xls) без внешних зависимостей.", used_in = "app.R", required = TRUE),
  list(name = "digest", category = "Отчёт и API", purpose = "Вычисление и проверка контрольной суммы SHA-256 неизменяемых R-шаблонов перед запуском.", used_in = "R/run_template.R", required = TRUE),
  list(name = "rmarkdown", category = "Отчёт и API", purpose = "Компиляция воспроизводимого отчёта (report_template.Rmd) с графиками и кодом R в PDF.", used_in = "report_template.Rmd", required = TRUE),
  list(name = "tinytex", category = "Отчёт и API", purpose = "Лёгкий дистрибутив XeLaTeX для генерации PDF-отчётов с поддержкой кириллицы.", used_in = "Экспорт PDF", required = FALSE),
  list(name = "jsonlite", category = "Отчёт и API", purpose = "Сериализация и разбор структурированных JSON-ответов при работе с LLM.", used_in = "R/llm_client.R", required = TRUE),
  list(name = "httr2", category = "Отчёт и API", purpose = "HTTP-запросы к Gemini API или OpenAI-совместимым эндпоинтам (только при настроенном ключе).", used_in = "R/llm_client.R", required = TRUE)
)


`%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a

shinyApp(ui, server)
