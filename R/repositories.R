# Requests used by the new adapters fail explicitly, rather than turning
# failed pages or inaccessible metadata into apparently complete results.
repository_request <- function(url, params = list(), body = NULL) {
  req <- request(url) %>% req_user_agent('PublicDataScraper') %>%
    req_timeout(60) %>% req_retry(max_tries = 3) %>%
    req_throttle(rate = 1, realm = sub('https?://([^/]+).*', '\\1', url))
  if (length(params)) req <- req_url_query(req, !!!params)
  if (!is.null(body)) req <- req_body_json(req, body, auto_unbox = TRUE)
  req %>% req_perform() %>% resp_body_json(simplifyVector = FALSE)
}

repository_limit <- function(x) {
  if (length(x) != 1L || is.na(x) || !is.finite(x) || x < 1 ||
      x >= .Machine$integer.max || x != floor(x)) {
    stop('max_records must be a positive finite integer', call. = FALSE)
  }
  as.integer(x)
}

osf_collection <- function(url, max_records = 10000L) {
  rows <- list()
  seen <- character()
  while (!is.null(url) && nzchar(url)) {
    if (url %in% seen) stop('OSF returned a repeated pagination link', call. = FALSE)
    seen <- c(seen, url)
    page <- repository_request(url)
    rows <- c(rows, page$data %||% list())
    url <- page$links$`next`
    if (length(rows) >= max_records && !is.null(url)) {
      stop('OSF traversal exceeds max_nodes; increase max_nodes', call. = FALSE)
    }
  }
  rows
}

related_url <- function(x, relationship) {
  x$relationships[[relationship]]$links$related$href %||%
    x$relationships[[relationship]]$links$related
}

repository_id <- function(id, database) {
  if (length(id) != 1L || is.na(id) || !nzchar(id)) {
    stop('id must be one non-empty record identifier', call. = FALSE)
  }
  id <- sub('/+$', '', as.character(id))
  if (database == 'OSF') id <- sub('^https://(?:api\\.)?osf\\.io/(?:v2/nodes/|v2/registrations/)?', '', id)
  if (database == 'Figshare') id <- sub('^https://api\\.figshare\\.com/v[23]/(?:articles|items)/', '', id)
  pattern <- switch(database, OSF = '^[[:alnum:]]+$', Figshare = '^[0-9]+$',
    '^[A-Za-z0-9][A-Za-z0-9._-]*$')
  if (!grepl(pattern, id, perl = TRUE)) stop('Invalid ', database, ' id: ', id, call. = FALSE)
  id
}

#' Retrieve full native metadata for a repository record
#'
#' @param id Record identifier: OSF GUID, Figshare numeric item ID, or
#'   BioStudies/ArrayExpress accession.
#' @param database One of OSF, Figshare, BioStudies, or ArrayExpress.
#' @return A list preserving the repository's native metadata. OSF also
#'   includes bibliographic contributors; BioStudies includes storage information.
#' @export
get_metadata <- function(id, database = repository_databases()) {
  database <- match.arg(database)
  id <- repository_id(id, database)
  switch(database,
    OSF = {
      node <- tryCatch(
        repository_request(paste0('https://api.osf.io/v2/nodes/', id, '/'))$data,
        httr2_http_404 = function(e) {
          repository_request(paste0('https://api.osf.io/v2/registrations/', id, '/'))$data
        }
      )
      url <- related_url(node, 'bibliographic_contributors')
      if (!is.null(url)) url <- paste0(url, '?embed=users')
      contributors <- if (is.null(url)) list() else osf_collection(url)
      list(node = node, contributors = contributors)
    },
    Figshare = tryCatch(
      repository_request(paste0('https://api.figshare.com/v3/items/', id)),
      error = function(e) {
        # Some institutional public items still expose their detail schema
        # only through v2. This is a public API fallback, not authentication.
        if (!inherits(e, 'httr2_http_403') && !inherits(e, 'httr2_http_404')) stop(e)
        repository_request(paste0('https://api.figshare.com/v2/articles/', id))
      }
    ),
    {
      base <- paste0('https://www.ebi.ac.uk/biostudies/api/v1/studies/', id)
      study <- repository_request(base)
      info <- repository_request(paste0(base, '/info'))
      if (database == 'ArrayExpress') {
        collection <- biostudies_values(study, '^AttachTo$')
        if (!any(tolower(collection) == 'arrayexpress')) {
          stop(id, ' does not belong to the ArrayExpress collection', call. = FALSE)
        }
      }
      list(study = study, info = info)
    }
  )
}

biostudies_sections <- function(x) {
  out <- list()
  walk <- function(n) {
    if (!is.list(n)) return(invisible(NULL))
    if (!is.null(n$type)) out[[length(out) + 1L]] <<- n
    if (is.null(names(n))) for (s in n) walk(s)
    if (!is.null(n$section)) walk(n$section)
    if (!is.null(n$subsections)) walk(n$subsections)
  }
  walk(x)
  out
}

biostudies_values <- function(x, pattern) {
  sections <- c(list(x), biostudies_sections(x))
  attrs <- unlist(map(sections, function(s) s$attributes %||% list()), recursive = FALSE)
  vals <- map_chr(keep(attrs, function(a) {
    grepl(pattern, a$name %||% '', ignore.case = TRUE)
  }), function(a) chr1(a$value))
  unique(vals[!is.na(vals)])
}

repository_description <- function(metadata, id, database) {
  if (database == 'OSF') {
    node <- metadata$node
    a <- node$attributes
    creators <- map_chr(metadata$contributors, function(c) {
        chr1(c$embeds$users$data$attributes$full_name %||% c$attributes$full_name %||%
          c$attributes$unregistered_contributor)
    })
    return(tibble(Id = id, Accession = id, Title = chr1(a$title),
      PubDate = substr(chr1(a$date_created), 1, 10), RecordType = chr1(a$category),
      Description = strip_html(a$description), Keywords = collapse_chr(a$tags),
      Creators = collapse_chr(creators), RecordUrl = chr1(node$links$html)))
  }
  if (database == 'Figshare') {
    m <- metadata$fields %||% metadata
    return(tibble(Id = id, Accession = chr1(metadata$doi %||% id),
      Doi = chr1(metadata$doi), Title = strip_html(m$title),
      Description = strip_html(m$description),
      Creators = collapse_chr(map(m$authors %||% list(), function(a) {
        a$full_name %||% paste(a$first_name %||% '', a$last_name %||% '')
      })), Keywords = collapse_chr(c(m$keywords, map(m$categories %||% list(), 'title'))),
      PubDate = substr(chr1(metadata$published_date), 1, 10),
      RecordType = chr1(metadata$item_type_name %||% metadata$defined_type_name),
      FileTypes = file_types(map_chr(metadata$files %||% list(), 'name')),
      RecordUrl = chr1(metadata$url_public_html)))
  }
  study <- metadata$study
  sections <- biostudies_sections(study)
  authors <- keep(sections, function(s) tolower(s$type) == 'author')
  files <- biostudies_files(study)
  tibble(Id = id, Accession = id,
    Title = chr1(biostudies_values(study, '^Title$')),
    PubDate = chr1(biostudies_values(study, '^ReleaseDate$')),
    RecordType = 'study',
    Description = collapse_chr(biostudies_values(study, '^Description$')),
    Organism = collapse_chr(biostudies_values(study, '^Organism$')),
    AssayType = collapse_chr(biostudies_values(study, 'study type|assay|technology')),
    Keywords = collapse_chr(biostudies_values(study, 'keyword|disease|experimental factor')),
    NSamples = suppressWarnings(as.integer(chr1(biostudies_values(study, '^Sample count$')))),
    Creators = collapse_chr(map(authors, function(a) biostudies_values(a, '^Name$'))),
    FileTypes = file_types(map_chr(files, 'path')),
    RecordUrl = paste0('https://www.ebi.ac.uk/biostudies/studies/', id))
}

fetch_repository_ids <- function(native, database, max_records, verbose) {
  max_records <- repository_limit(max_records)
  ids <- character()
  if (database == 'OSF') {
    url <- 'https://share.osf.io/trove/index-card-search'
    params <- c(unclass(native), list('page[size]' = min(100L, max_records)))
    seen <- character()
    repeat {
      if (url %in% seen) stop('OSF returned a repeated search page', call. = FALSE)
      seen <- c(seen, url)
      page <- repository_request(url, params)
      ids <- union(ids, map_chr(page$data, function(c) {
        repository_id(c[['@id']], 'OSF')
      }))
      next_url <- page$links$`next`
      if (length(ids) >= max_records || is.null(next_url)) break
      url <- next_url
      params <- list()
    }
    more <- !is.null(next_url) || length(ids) > max_records
  } else if (database == 'Figshare') {
    page_number <- 1L
    size <- min(100L, max_records + 1L)
    repeat {
      # v3 shares the finite search window. Never silently claim completeness.
      if ((page_number - 1L) * size >= 1000L) {
        warning('Figshare: search window reached; split the query to retrieve more records', call. = FALSE)
        break
      }
      hits <- repository_request('https://api.figshare.com/v3/items/search',
        body = list(search_for = as.character(native), page = page_number,
          page_size = size))
      ids <- union(ids, map_chr(hits, function(h) as.character(h$id)))
      if (length(ids) >= max_records || length(hits) < size) break
      page_number <- page_number + 1L
    }
    more <- length(ids) >= max_records && length(hits) == size
  } else {
    collection <- if (database == 'ArrayExpress') 'arrayexpress/' else ''
    url <- paste0('https://www.ebi.ac.uk/biostudies/api/v1/', collection, 'search')
    params <- list(query = as.character(native), pagination = 'cursor',
      pageSize = min(100L, max_records))
    seen <- character()
    repeat {
      page <- repository_request(url, params)
      ids <- union(ids, map_chr(page$hits, 'accession'))
      cursor <- page$nextCursor
      if (length(ids) >= max_records || is.null(cursor)) break
      if (cursor %in% seen) stop('BioStudies returned a repeated cursor', call. = FALSE)
      seen <- c(seen, cursor)
      params <- list(cursor = cursor, pageSize = min(100L, max_records))
    }
    more <- !is.null(cursor) || length(ids) > max_records
  }
  if (more) warning(database, ': results limited to ', max_records,
    '; narrow the query or increase max_records', call. = FALSE)
  ids <- head(ids, max_records)
  if (verbose) message(database, ': ', length(ids), ' records retrieved')
  ids
}

search_repository <- function(ast, native, database, max_records, include_files, verbose) {
  ids <- fetch_repository_ids(native, database, max_records, verbose)
  metadata <- map(ids, function(id) {
    tryCatch(get_metadata(id, database), error = function(e) {
      if (!inherits(e, 'httr2_http_404') && !inherits(e, 'httr2_http_403')) stop(e)
      warning(database, ': skipped unavailable record ', id, ': ',
        conditionMessage(e), call. = FALSE)
      NULL
    })
  })
  failed <- ids[map_lgl(metadata, is.null)]
  ids <- ids[!map_lgl(metadata, is.null)]
  metadata <- compact(metadata)
  rows <- map2(metadata, ids, repository_description, database = database)
  result <- standardize_summary(list_rbind(rows), database)
  # Local free-text predicates must also see deposited sample annotations,
  # protocols and other native metadata beyond the display summary columns.
  result$SearchText <- map_chr(metadata, collapse_chr)
  if (include_files || 'file_type' %in% query_fields(ast)) {
    files <- map2(metadata, ids, function(m, id) {
      repository_files(m, id, database, recursive = TRUE, max_nodes = 10000L)
    })
    result$FileTypes <- map_chr(files, function(f) file_types(f$Name))
    if (include_files) result$Files <- files
  }
  attr(result, 'unavailable_records') <- failed
  result
}
