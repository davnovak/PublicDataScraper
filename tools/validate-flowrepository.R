# Run with Rscript tools/validate-flowrepository.R
# Uses only ordinary HTTPS validation. Do not disable certificate checks.
suppressPackageStartupMessages(library(httr2))
base <- 'https://flowrepository.org/'
client <- Sys.getenv('FLOWREPOSITORY_CLIENT_ID')
probe <- function(path, params = list()) {
  req <- request(paste0(base, path)) |>
    req_user_agent('PublicDataScraper-validation') |>
    req_timeout(30)
  if (length(params)) req <- req_url_query(req, !!!params)
  tryCatch({
    response <- req_perform(req)
    cat(path, ': HTTP ', resp_status(response), '\n', sep = '')
    response
  }, error = function(e) {
    cat(path, ': FAILED: ', conditionMessage(e), '\n', sep = '')
    NULL
  })
}
response <- probe('developers')
if (is.null(response)) {
  cat('Not ready for integration: HTTPS connectivity validation failed.\n')
  quit(status = 1L)
}
if (!nzchar(client)) {
  cat('HTTPS passed. Set your own FLOWREPOSITORY_CLIENT_ID to test API search.\n',
    'Metadata and an FCS download must also pass before adding an adapter.\n', sep = '')
  quit(status = 1L)
}
response <- probe('apisearch', list(client = client, query_term = 'cytometry'))
if (is.null(response)) quit(status = 1L)
cat('Search response received. Inspect its XML and validate a returned dataset\n',
  'through /list/{FR-FCM-accession}?client=..., followed by its FCS URL.\n',
  'A successful search alone does not qualify this service for integration.\n', sep = '')
