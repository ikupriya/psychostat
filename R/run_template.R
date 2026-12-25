# Безопасный запуск неизменяемого статистического шаблона с проверкой целостности
# ВАЖНО: здесь никогда не используется eval(parse(...)) для кода от LLM.

library(digest)

read_template_utf8 <- function(tpl_path) {
  raw_lines <- readLines(tpl_path, warn = FALSE, encoding = "UTF-8")
  text <- paste(raw_lines, collapse = "\n")
  gsub("\r\n", "\n", text, fixed = TRUE)
}

run_registered_template <- function(df, template_id, params, alpha = 0.05) {
  if (!(template_id %in% names(METHOD_REGISTRY))) {
    stop(sprintf("Шаблон '%s' не входит в белый список поддерживаемых методов.", template_id))
  }

  meta <- METHOD_REGISTRY[[template_id]]
  tpl_path <- meta$file
  if (!file.exists(tpl_path)) {
    stop(sprintf("Файл неизменяемого шаблона не найден: %s", tpl_path))
  }

  # Проверка контрольной суммы SHA-256 (нормализация переносов строк LF)
  raw_code <- read_template_utf8(tpl_path)
  actual_hash <- digest::digest(raw_code, algo = "sha256", serialize = FALSE)

  if (!identical(tolower(actual_hash), tolower(meta$sha256))) {
    stop(sprintf(
      "Нарушена целостность шаблона '%s'! Ожидалось %s, получено %s.",
      template_id, meta$sha256, actual_hash
    ))
  }

  # Изолированное окружение для вызова замороженной функции
  env <- new.env(parent = globalenv())
  source(tpl_path, local = env, encoding = "UTF-8")

  fn <- get(meta$fn, envir = env, inherits = FALSE)
  res <- fn(df = df, params = params, alpha = alpha)

  res$meta <- list(
    template_id = meta$id,
    title = meta$title,
    short_title = meta$short_title,
    version = meta$version,
    sha256 = actual_hash,
    file = meta$file,
    r_code = raw_code,
    executed_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z")
  )
  res
}
