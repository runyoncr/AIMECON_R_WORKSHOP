library(jsonlite)
library(httr2)

old_key <- Sys.getenv("ANTHROPIC_API_KEY", unset = NA_character_)
Sys.setenv(ANTHROPIC_API_KEY = "test-key")

make_response <- function(blocks, reason = "end_turn", status = 200) {
  body <- toJSON(list(content = blocks, stop_reason = reason,
                      error = list(message = "test error")), auto_unbox = TRUE)
  httr2::response(status_code = status,
                  headers = list("content-type" = "application/json"),
                  body = charToRaw(body))
}

text <- list(type = "text", text = "answer")
thinking <- list(type = "thinking", thinking = "", signature = "signature")
response <- make_response(list(thinking, text, list(type = "text", text = "!")))
last_request <- NULL
mock <- function(req) {
  last_request <<- req
  response
}

expect_error <- function(expr, pattern) {
  error <- tryCatch(force(expr), error = identity)
  stopifnot(inherits(error, "error"))
  if (!grepl(pattern, conditionMessage(error))) {
    stop("Unexpected error: ", conditionMessage(error))
  }
}

check_result <- function(call) {
  response <<- make_response(list(thinking, text, list(type = "text", text = "!")))
  stopifnot(identical(call(), "answer!"))
  response <<- make_response(list(text), reason = "max_tokens")
  warned <- FALSE
  result <- withCallingHandlers(call(), warning = function(w) {
    warned <<- grepl("max_tokens", conditionMessage(w))
    invokeRestart("muffleWarning")
  })
  stopifnot(warned, identical(result, "answer"))
  response <<- make_response(list(thinking), reason = "max_tokens")
  expect_error(suppressWarnings(call()), "no text response")
  response <<- make_response(list(), status = 400)
  expect_error(call(), "test error")
}

check_request <- function(body, headers) {
  stopifnot(identical(body$model, "claude-sonnet-5-5"),
            identical(body$output_config$effort, "low"),
            identical(as.numeric(body$max_tokens), 4096),
            is.null(body$temperature), is.null(body$top_p), is.null(body$top_k),
            identical(unname(headers[["anthropic-version"]]), "2026-10-21"))
}

extract_function <- function(path, name, env) {
  lines <- readLines(path, warn = FALSE, encoding = "UTF-8")
  start <- grep(paste0("^", name, " <- function\\("), lines)
  stopifnot(length(start) == 1L)
  end <- start + which(lines[(start + 1L):length(lines)] == "}")[1L]
  eval(parse(text = lines[start:end]), envir = env)
}

pdf <- tempfile(fileext = ".pdf")
docx <- tempfile(fileext = ".docx")
writeBin(charToRaw("%PDF-1.4 test"), pdf)
print(officer::body_add_par(officer::read_docx(), "Document text"), target = docx)

httr2::with_mocked_responses(mock, {
  helper <- new.env(parent = globalenv())
  sys.source("downloads/call_claude_JMU.R", envir = helper)
  check_result(function() helper$call_claude("Hello"))
  response <- make_response(list(text))
  helper$call_claude("Hello", system = "Be concise")
  check_request(last_request$body$data, last_request$headers)
  stopifnot(identical(last_request$body$data$system, "Be concise"))

  for (path in c("downloads/call_claude_doc.R",
                 "21-activity-prompt-chaining.qmd",
                 "downloads/activity-prompt-chaining.Rmd")) {
    env <- new.env(parent = globalenv())
    extract_function(path, "call_claude_doc", env)
    check_result(function() env$call_claude_doc("Summarize", pdf))
    response <- make_response(list(text))
    env$call_claude_doc("Summarize", pdf)
    check_request(last_request$body$data, last_request$headers)
    stopifnot(identical(last_request$body$data$messages[[1]]$content[[1]]$type,
                        "document"))
    env$call_claude_doc("Summarize", docx)
    stopifnot(grepl("Document text",
                    last_request$body$data$messages[[1]]$content[[1]]$text))
  }
})

check_download_bundle <- function() {
  archive <- "downloads/workshop-notebooks.zip"
  entries <- utils::unzip(archive, list = TRUE)$Name
  files <- c("call_claude_JMU.R", "activity-batch-processing.Rmd",
             "activity-iterative-prompt-development.Rmd",
             "activity-prompt-chaining.Rmd", "sab_test.R", "score_essay.R")
  stopifnot(all(files %in% entries), !("call_claude_AIMECON26.R" %in% entries))
  unpacked <- tempfile()
  dir.create(unpacked)
  on.exit(unlink(unpacked, recursive = TRUE))
  utils::unzip(archive, files = files, exdir = unpacked)
  for (file in files) {
    original <- readBin(file.path("downloads", file), "raw",
                        n = file.info(file.path("downloads", file))$size)
    bundled <- readBin(file.path(unpacked, file), "raw",
                       n = file.info(file.path(unpacked, file))$size)
    stopifnot(identical(original, bundled))
  }
  env <- new.env(parent = globalenv())
  sys.source(file.path(unpacked, "call_claude_JMU.R"), envir = env)
  stopifnot(is.function(env$call_claude))
}
check_download_bundle()

legacy <- c("downloads/call_claude.R", "downloads/call_claude_NCME26.R",
            "AIMECON26_workshop_setup.Rmd", "NCME26_workshop_setup.Rmd",
            "practical_tools_notebook.Rmd")
if (file.exists("JMU_PSYC604_Setup.Rmd")) {
  legacy <- c(legacy, "JMU_PSYC604_Setup.Rmd")
}
for (path in c(legacy, "downloads/call_claude_pdf.R")) {
  env <- new.env(parent = globalenv())
  name <- if (grepl("_pdf\\.R$", path)) "call_claude_pdf" else "call_claude"
  extract_function(path, name, env)
  env$toJSON <- jsonlite::toJSON
  env$fromJSON <- jsonlite::fromJSON
  env$add_headers <- function(...) list(...)
  env$POST <- function(url, headers, body) {
    last_request <<- list(headers = headers, body = fromJSON(body, simplifyVector = FALSE))
    response
  }
  env$http_status <- function(resp) {
    list(category = if (resp$status_code == 200) "Success" else "Client error",
         message = "Bad Request")
  }
  env$content <- function(resp, ...) rawToChar(resp$body)
  call <- if (name == "call_claude_pdf") {
    function() env$call_claude_pdf("Hello", pdf)
  } else {
    function() env$call_claude("Hello")
  }
  check_result(call)
  response <- make_response(list(text))
  call()
  check_request(last_request$body, last_request$headers)
  if (name == "call_claude_pdf") {
    stopifnot(identical(last_request$body$messages[[1]]$content[[1]]$type,
                        "document"))
  }
}

for (path in c("18-activity-batch-processing.qmd",
               "downloads/activity-batch-processing.Rmd")) {
  env <- new.env(parent = globalenv())
  extract_function(path, "create_batch_requests", env)
  extract_function(path, "create_multi_rep_requests", env)
  essays <- data.frame(id = 1, scoring_prompt = "Score this essay")
  batch <- env$create_batch_requests(essays)
  reps <- env$create_multi_rep_requests(essays, n_reps = 2)
  for (request in c(batch, reps)) {
    stopifnot(identical(request$params$model, "claude-sonnet-5-5"),
              identical(request$params$output_config$effort, "low"),
              identical(as.numeric(request$params$max_tokens), 4096))
  }
}

if (requireNamespace("ellmer", quietly = TRUE)) {
  chat <- ellmer::chat_anthropic(
    model = "claude-sonnet-5-5",
    params = ellmer::params(reasoning_effort = "low", max_tokens = 4096),
    credentials = function() "test-key"
  )
  body <- ellmer:::chat_body(chat$get_provider(), chat$get_model_object(),
                             stream = FALSE)
  stopifnot(identical(body$model, "claude-sonnet-5-5"),
            identical(body$output_config$effort, "low"),
            identical(as.numeric(body$max_tokens), 4096))
} else {
  warning("Skipped ellmer request check: ellmer is not installed.")
}

unlink(c(pdf, docx))
if (is.na(old_key)) Sys.unsetenv("ANTHROPIC_API_KEY") else Sys.setenv(ANTHROPIC_API_KEY = old_key)
cat("Claude helper request and response checks passed.\n")
