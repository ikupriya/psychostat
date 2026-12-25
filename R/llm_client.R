# Универсальный клиент LLM для выбора шаблона и подготовки текстового отчёта
# Поддерживает Gemini API и любые OpenAI-совместимые эндпоинты через .Renviron
# НИКОГДА не храните ключи API в исходном коде.

library(httr2)
library(jsonlite)

llm_complete_json <- function(system_prompt, user_prompt) {
  provider <- tolower(Sys.getenv("LLM_PROVIDER", unset = "gemini"))

  if (provider == "gemini") {
    api_key <- trimws(Sys.getenv("GEMINI_API_KEY", unset = ""))
    if (!nzchar(api_key)) {
      stop("Не задан GEMINI_API_KEY в .Renviron. Вы можете выбрать метод вручную на вкладке «Анализ».")
    }
    model <- sub("^models/", "", trimws(Sys.getenv("GEMINI_MODEL", unset = "gemini-helium")))
    if (!nzchar(model)) model <- "gemini-helium"
    url <- sprintf(
      "https://generativelanguage.googleapis.com/v1beta/models/%s:generateContent",
      model
    )
    body <- list(
      system_instruction = list(parts = list(list(text = system_prompt))),
      contents = list(list(role = "user", parts = list(list(text = user_prompt)))),
      generationConfig = list(responseMimeType = "application/json")
    )
    raw_resp <- httr2::request(url) |>
      httr2::req_headers("x-goog-api-key" = api_key) |>
      httr2::req_body_json(body, auto_unbox = TRUE) |>
      httr2::req_timeout(60) |>
      httr2::req_retry(
        max_tries = 3,
        is_transient = function(resp) httr2::resp_status(resp) %in% c(429, 500, 502, 503, 504)
      ) |>
      httr2::req_error(is_error = function(resp) FALSE) |>
      httr2::req_perform()

    status <- httr2::resp_status(raw_resp)
    if (status >= 400) {
      err_txt <- tryCatch({
        parsed_err <- httr2::resp_body_json(raw_resp)
        msg <- parsed_err$error$message
        if (!is.null(msg) && nzchar(msg)) msg else httr2::resp_body_string(raw_resp)
      }, error = function(e) httr2::resp_body_string(raw_resp))
      stop(sprintf("Gemini API HTTP %d (модель '%s'): %s", status, model, err_txt))
    }

    resp <- httr2::resp_body_json(raw_resp)
    text <- resp$candidates[[1]]$content$parts[[1]]$text
    cleaned <- gsub("^\\s*```(?:json)?\\s*|\\s*```\\s*$", "", text)
    return(jsonlite::fromJSON(cleaned, simplifyVector = FALSE))
  }

  # OpenAI-совместимый провайдер (например, локальная модель vLLM / Ollama / OpenAI)
  base_url <- Sys.getenv("OPENAI_BASE_URL", unset = "https://api.openai.com/v1")
  api_key <- Sys.getenv("OPENAI_API_KEY", unset = "")
  model <- Sys.getenv("OPENAI_MODEL", unset = "gpt-4o-mini")
  if (!nzchar(api_key)) {
    stop("Не задан OPENAI_API_KEY в .Renviron. Вы можете выбрать метод вручную на вкладке «Анализ».")
  }
  url <- paste0(sub("/$", "", base_url), "/chat/completions")
  body <- list(
    model = model,
    response_format = list(type = "json_object"),
    messages = list(
      list(role = "system", content = system_prompt),
      list(role = "user", content = user_prompt)
    )
  )
  resp <- httr2::request(url) |>
    httr2::req_headers(Authorization = paste("Bearer", api_key)) |>
    httr2::req_body_json(body, auto_unbox = TRUE) |>
    httr2::req_timeout(60) |>
    httr2::req_perform() |>
    httr2::resp_body_json()

  text <- resp$choices[[1]]$message$content
  cleaned <- gsub("^\\s*```(?:json)?\\s*|\\s*```\\s*$", "", text)
  jsonlite::fromJSON(cleaned, simplifyVector = FALSE)
}

detect_column_type <- function(nm, col) {
  non_na <- col[!is.na(col)]
  if (length(non_na) == 0) return("text")
  uniq <- unique(non_na)
  n_uniq <- length(uniq)
  lower_nm <- tolower(nm)
  if (grepl("^(id|participant|subj|code|код|№|номер|респондент|участник)", lower_nm) &&
      n_uniq >= max(5, floor(length(non_na) * 0.9))) {
    return("id")
  }
  if (is.numeric(col)) {
    if (n_uniq == 2 && !grepl("score|балл|шкал|возраст|age|пре|пост|pre|post|q[0-9]|item|пункт", lower_nm)) {
      return("binary")
    }
    return("numeric")
  }
  if (n_uniq == 2) return("binary")
  if (n_uniq <= min(12, max(4, floor(length(col) * 0.35)))) return("categorical")
  "text"
}

profile_dataframe <- function(df) {
  lapply(names(df), function(nm) {
    col <- df[[nm]]
    non_na <- col[!is.na(col)]
    ctype <- detect_column_type(nm, col)
    list(
      name = nm,
      type = ctype,
      valid_count = length(non_na),
      missing_count = sum(is.na(col)),
      unique_count = length(unique(non_na)),
      sample_values = utils::head(as.character(unique(non_na)), 5)
    )
  })
}

llm_select_method <- function(df, description, hypothesis) {
  catalog <- lapply(METHOD_REGISTRY, function(m) {
    list(id = m$id, title = m$title, when_to_use = m$when_to_use, roles = m$roles)
  })
  sys <- paste(
    "Ты строгий методолог в области психологии.",
    "Выбери ровно один template_id из закрытого списка и заполни params точными именами столбцов.",
    "Если таблица 2x2 или малые частоты (независимые группы) — выбирай contingency_chi_fisher (точный тест Фишера, cramerV, cohenW, phi, cohenH).",
    "Если парная таблица 2x2 (до/после, одни и те же участники) — выбирай paired_contingency_mcnemar (Мак-Немар, cohenG, OR).",
    "Если 3+ независимых групп — выбирай anova_kruskal (η², ω², epsilonSquared, ordinalEtaSquared, multiVDA).",
    "Если 3+ повторных измерений у тех же участников — выбирай friedman_kendall (критерий Фридмана и kendallW).",
    "ЗАПРЕЩЕНО генерировать код R.",
    "Верни JSON: {template_id, params: {<role_key>: <col или [cols]>}, rationale, warnings: [...], alternatives: [template_id]}."
  )
  usr <- jsonlite::toJSON(list(
    n = nrow(df),
    description = description,
    hypothesis = hypothesis,
    columns = profile_dataframe(df),
    allowed_templates = catalog
  ), auto_unbox = TRUE, pretty = TRUE)

  res <- llm_complete_json(sys, usr)
  if (!(res$template_id %in% names(METHOD_REGISTRY))) {
    stop("LLM вернула недопустимый идентификатор шаблона.")
  }
  res
}

llm_interpret_results <- function(hypothesis, result_obj) {
  sys <- paste(
    "Ты научный редактор психологического журнала.",
    "Подготовь структурированный JSON-отчёт на русском языке (APA 7) строго по переданным цифрам.",
    "Для ANOVA указывай величины эффекта пакета effectsize (eta_squared, omega_squared, epsilon_squared) с 95% ДИ (отличая epsilon_squared для ANOVA от rcompanion::epsilonSquared для Краскела–Уоллиса).",
    "Включай все переданные величины эффекта rcompanion и их 95% ДИ (для cramerV и cohenW поясни различие perc vs norm ДИ; для 2x2 укажи V = w = |phi|).",
    "Поля: executive_summary, apa_statement, assumptions_discussion, psychological_interpretation, limitations."
  )
  usr <- jsonlite::toJSON(list(
    hypothesis = hypothesis,
    method = result_obj$meta$title,
    sha256 = result_obj$meta$sha256,
    apa = result_obj$apa,
    sample_size = result_obj$sample_size,
    tables = result_obj$tables
  ), auto_unbox = TRUE, pretty = TRUE)
  llm_complete_json(sys, usr)
}
