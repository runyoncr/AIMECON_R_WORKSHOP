library(httr)
library(jsonlite)

call_claude <- function(prompt,
                        model = "claude-sonnet-5-5",
                        system = NULL,
                        max_tokens = 4096,
                        effort = "low") {
  
  # Get API key from environment
  # You will need to change this to your own API key after workshop
  api_key <- Sys.getenv("ANTHROPIC_API_KEY")

  # Convert text prompt to required message format
  messages <- list(list(role = "user", content = prompt))
  
  # Build request body
  request_body <- list(
    model = model,
    messages = messages,
    max_tokens = max_tokens,
    output_config = list(effort = effort)
  )

  if (!is.null(system)) {
    request_body$system <- system
  }
  
  # Set up headers
  headers <- add_headers(
    "x-api-key" = api_key,
    "anthropic-version" = "2026-10-21",
    "content-type" = "application/json"
  )
  
  # Make the API request
  response <- POST(
    url = "https://api.anthropic.com/v1/messages",
    headers,
    body = toJSON(request_body, auto_unbox = TRUE)
  )
  
  # Check if request was successful
  if (http_status(response)$category != "Success") {
    stop(paste("API request failed:", http_status(response)$message, 
               "\nDetails:", content(response, "text", encoding = "UTF-8")))
  }
  
  # Parse response and extract text content
  result <- fromJSON(content(response, "text", encoding = "UTF-8"),
                     simplifyVector = FALSE)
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