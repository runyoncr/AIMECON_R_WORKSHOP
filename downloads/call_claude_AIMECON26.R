library(httr2)

call_claude <- function(prompt,
                        model = "claude-sonnet-5-5",
                        system = NULL,
                        max_tokens = 4096,
                        effort = "low") {
  
  # Get API key from environment
  api_key <- Sys.getenv("ANTHROPIC_API_KEY")
  
  request_body <- list(
    model = model,
    messages = list(list(role = "user", content = prompt)),
    max_tokens = max_tokens,
    output_config = list(effort = effort)
  )
  
  # Add system prompt if provided
  if (!is.null(system)) {
    request_body$system <- system
  }
  
  response <- request("https://api.anthropic.com/v1/messages") |>
    req_headers(
      "x-api-key" = api_key,
      "anthropic-version" = "2026-10-21"
    ) |>
    req_body_json(request_body) |>
    req_error(body = function(resp) resp_body_string(resp)) |>
    req_perform()

  result <- resp_body_json(response, simplifyVector = FALSE)
  if (identical(result$stop_reason, "max_tokens")) {
    warning("The response reached max_tokens and may be incomplete.")
  }
  text_blocks <- Filter(function(block) identical(block$type, "text"),
                        result$content)
  if (length(text_blocks) == 0) {
    stop("The API returned no text response. Stop reason: ",
         if (is.null(result$stop_reason)) "unknown" else result$stop_reason)
  }
  paste(vapply(text_blocks, function(block) block$text, character(1)),
        collapse = "")
  
}
