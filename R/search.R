
#' Return first element as character scalar, or NA
#'
chr1 <-
  function(x) {
    # fun: first element as character scalar, or NA
    if (is.null(x) || length(x)==0) { return(NA_character_) }
    val <- as.character(x[[1]])
    if (length(val)==0 || is.na(val) || !nzchar(val)) NA_character_ else val
  }

#' Strip HTML tags and squish whitespace
#'
strip_html <-
  function(x) {
    if (is.null(x) || length(x)==0) { return(NA_character_) }
    x %>%
      unlist() %>%
      paste(collapse = ' ') %>%
      str_remove_all('<[^>]+>') %>%
      str_squish()
  }

#' Flatten character vector to a single string of unique non-empty values
#'
collapse_chr <-
  function(x, sep = '; ') {
    vals <- as.character(unlist(x, use.names = FALSE))
    vals_ok <- unique(vals[!is.na(vals) & nzchar(vals)])
    if (length(vals_ok)==0) NA_character_ else paste(vals_ok, collapse = sep)
  }

#' Perform JSON request with retries, warn on failure
#'
perform_json <-
  function(req, label) {
    tryCatch(
      req %>%
        req_user_agent("PublicDataScraper") %>%
        req_retry(max_tries = 4, backoff = function(i) 2^i) %>%
        req_perform() %>%
        resp_body_json(),
      error = function(e) {
        warning(label, ' request failed: ', conditionMessage(e), call. = FALSE)
        NULL
      }
    )
  }

#' Align database-specific tables to get common columns and types
#'
standardize_summary <-
  function(df, database) {
    summary_template <- tibble(
      'Database' = character(),
      'Id' = character(),
      'Accession' = character(),
      'Doi' = character(),
      'Title' = character(),
      'PubDate' = as.Date(character()),
      'RecordType' = character(),
      'Organism' = character(),
      'AssayType' = character(),
      'NSamples' = integer(),
      'Creators' = character(),
      'Keywords' = character(),
      'FileTypes' = character(),
      'PubmedIds' = character(),
      'RecordUrl' = character(),
      'Description' = character()
    )
    if (is.null(df) || nrow(df)==0) { return(summary_template) }
    df %>%
      mutate(
        'Database' = database,
        'PubDate' = ymd(`PubDate`, quiet = TRUE, truncated = 2)
      ) %>%
      bind_rows(summary_template, .) %>%
      select(all_of(names(summary_template)))
  }

## Zenodo ----

#' Fetch a single page of matching Zenodo results
#'
fetch_zenodo_page <-
  function(query, page, size_per_page, base_url) {
    request(base_url) %>%
      req_url_query(q = query, size = size_per_page, page = page) %>%
      req_throttle(rate = 25/60, realm = 'zenodo') %>%
      perform_json('Zenodo')
  }

#' Fetch all matching Zenodo results
#'
fetch_zenodo <-
  function(
    query, base_url = 'https://zenodo.org/api/records', size_per_page = 25L,
    max_records = 10000L, verbose = TRUE
  ) {
    first <- fetch_zenodo_page(query, 1L, size_per_page, base_url)
    if (is.null(first)) { return(list()) }
    n_total <- first$hits$total %||% 0L
    n_pages <- ceiling(min(n_total, max_records)/size_per_page)
    if (verbose) { message('Zenodo: ', n_total, ' matching records') }
    if (n_total>max_records) {
      warning('Zenodo: only first ', max_records, ' records fetched')
    }
    rest <- if (n_pages>1) {
      map(
        seq.int(2L, n_pages),
        function(pg) {
          fetch_zenodo_page(query, pg, size_per_page, base_url)$hits$hits
        },
        .progress = verbose
      )
    } else {
      list()
    }
    list_c(c(list(first$hits$hits), rest))
  }

#' Describe Zenodo hits as one row per record
#'
desc_zenodo <-
  function(hits) {
    if (length(hits)==0) { return(NULL) }
    rows <- map(hits, function(h) {
      meta <- h$metadata %||% list()
      creators <- map_chr(
        meta$creators %||% list(), function(cr) cr$name %||% NA_character_
      )
      file_names <- map_chr(
        h$files %||% list(), function(f) f$key %||% NA_character_
      )
      res_type <- if (is.list(meta$resource_type)) {
        collapse_chr(
          list(meta$resource_type$type, meta$resource_type$subtype),
          sep = '/'
        )
      } else {
        chr1(meta$resource_type)
      }
      tibble(
        'Id' = chr1(h$id),
        'Accession' = chr1(h$doi %||% meta$doi),
        'Doi' = chr1(h$doi %||% meta$doi),
        'Title' = chr1(meta$title),
        'PubDate' = chr1(meta$publication_date),
        'RecordType' = res_type,
        'Creators' = collapse_chr(creators),
        'Keywords' = collapse_chr(meta$keywords),
        'FileTypes' = collapse_chr(
          str_to_lower(str_extract(file_names, '\\.[^.]+$'))
        ),
        'RecordUrl' = chr1(h$links$self_html %||% h$links$html),
        'Description' = strip_html(meta$description)
      )
    })
    list_rbind(rows)
  }

## GEO ----

#' Return optional NCBI identification if API key available
#'
ncbi_params <-
  function() {
    list(
      'tool' = 'PublicDataScraper',
      'email' = Sys.getenv('NCBI_EMAIL'),
      'api_key' = Sys.getenv('NCBI_API_KEY')
    ) %>%
      discard(function(v) !nzchar(v))
  }

#' Submit an NCBI request for GEO
#'
ncbi_request <-
  function(endpoint, ...) {
    rate <- if (nzchar(Sys.getenv('NCBI_API_KEY'))) 9 else 2.5
    paste0('https://eutils.ncbi.nlm.nih.gov/entrez/eutils/', endpoint) %>%
      request() %>%
      req_url_query(..., retmode = 'json', !!!ncbi_params()) %>%
      req_throttle(rate = rate, realm = 'ncbi')
  }

#' Fetch matching UIDs from GEO
#'
fetch_geo_uids <-
  function(query, retmax = 10000L, verbose = TRUE) {
    resp <- ncbi_request(
      'esearch.fcgi', db = 'gds', term = query, retmax = retmax
    ) %>%
      perform_json('GEO esearch')
    esr <- resp$esearchresult %||% list()
    # Entrez silently drops unknown phrases/fields; surface that
    issues <- unlist(list(esr$errorlist, esr$warninglist))
    if (length(issues)>0) {
      warning(
        'GEO query issues: ',
        paste(names(issues), issues, sep = ' = ', collapse = '; '),
        call. = FALSE
      )
    }
    if (verbose) {
      message('GEO: ', esr$count %||% 0, ' matching series')
      message('GEO query translated as: ', esr$querytranslation %||% '?')
    }
    as.character(unlist(esr$idlist, use.names = FALSE))
  }

#' Fetch summaries of hits from NCBI GEO using UIDs
#'
fetch_geo_summaries <-
  function(uids, batch_size = 200L, verbose = TRUE) {
    if (length(uids)==0) { return(list()) }
    uids %>%
      split(ceiling(seq_along(.)/batch_size)) %>%
      map(
        function(batch) {
          resp <- ncbi_request(
            'esummary.fcgi', db = 'gds', id = paste(batch, collapse = ',')
          ) %>%
            perform_json('GEO esummary')
          docsum <- resp$result %||% list()
          docsum[names(docsum)!='uids']
        },
        .progress = verbose
      ) %>%
      list_flatten()
  }

#' Describe GEO esummary records as one row per Series
#'
desc_geo <-
  function(summaries) {
    if (length(summaries)==0) { return(NULL) }
    rows <- imap(summaries, function(s, uid) {
      acc <- chr1(s$accession)
      tibble(
        'Id' = chr1(s$uid %||% uid),
        'Accession' = acc,
        'Title' = chr1(s$title),
        'PubDate' = chr1(s$pdat),
        'RecordType' = chr1(s$entrytype),
        'Organism' = chr1(s$taxon),
        'AssayType' = chr1(s$gdstype),
        'NSamples' = as.integer(chr1(s$n_samples)),
        'FileTypes' = chr1(s$suppfile),
        'PubmedIds' = collapse_chr(s$pubmedids),
        'RecordUrl' = if (is.na(acc)) NA_character_ else paste0(
          'https://www.ncbi.nlm.nih.gov/geo/query/acc.cgi?acc=', acc
        ),
        'Description' = strip_html(s$summary)
      )
    })
    list_rbind(rows)
  }

## ImmPort ----

#' Fetch all pages for one parameter set from ImmPort
#'
fetch_immport_params <-
  function(params, base_url = 'https://www.immport.org/data/query/api/search/study',
    page_size = 100L, verbose = TRUE) {
    get_page <- function(from) {
      request(base_url) %>%
        req_url_query(!!!params, pageSize = page_size, fromRecord = from) %>%
        req_throttle(rate = 1, realm = 'immport') %>%
        perform_json('ImmPort')
    }
    first <- get_page(0L)
    n_total <- first$hits$total$value %||% 0L
    if (verbose) {
      message(
        'ImmPort [', paste(names(params), params, sep = '=', collapse = '&'),
        ']: ', n_total, ' studies'
      )
    }
    froms <- seq_len(max(0, ceiling(n_total/page_size)-1))*page_size
    rest <- map(froms, function(f) get_page(f)$hits$hits)
    list_c(c(list(first$hits$hits), rest))
  }

#' Describe ImmPort hits as one row per study
#'
desc_immport <-
  function(hits) {
    if (length(hits)==0) { return(NULL) }
    rows <- map(hits, function(h) {
      s <- h$`_source` %||% list()
      acc <- chr1(s$study_accession)
      tibble(
        'Id' = acc,
        'Accession' = acc,
        'Doi' = chr1(s$doi),
        'Title' = chr1(s$brief_title),
        'PubDate' = chr1(s$initial_data_release_date),
        'RecordType' = 'study',
        'Organism' = collapse_chr(s$species),
        'AssayType' = collapse_chr(s$assay_method),
        'NSamples' = as.integer(chr1(s$actual_enrollment)),
        'Creators' = collapse_chr(s$study_pi),
        'Keywords' = collapse_chr(
          list(s$condition_or_disease, s$research_focus)
        ),
        'PubmedIds' = collapse_chr(s$pubmed_id),
        'RecordUrl' = if (is.na(acc)) NA_character_ else paste0(
          'https://www.immport.org/shared/study/', acc
        ),
        'Description' = strip_html(s$brief_description)
      )
    })
    list_rbind(rows) %>% distinct(`Accession`, .keep_all = TRUE)
  }

## Top-level search ----

#' Search one database with a query in the common query language
#' 
#' @param query query string (see README or `field_map()`) or `parse_query()` output
#' @param database Zenodo, GEO, ImmPort, OSF, Figshare, BioStudies, or ArrayExpress.
#' @param immport_vocab ImmPort facet vocabularies; fetched if NULL
#' @param max_records Maximum records from each new repository (positive integer).
#'   Truncation emits a warning. Existing adapters retain their existing limits.
#' @param include_files Include a Files list column for new repositories.
#'   File inventories are fetched automatically for file_type queries.
#' @param verbose Print progress messages.
#' @return standardized tibble w/ `QueryMatch`: the exact query re-applied
#'   locally (TRUE/FALSE, NA = metadata missing). Attributes: `query`,
#'   `native_query`, `local_only` (fields enforced only locally)
search_records <-
  function(
    query, database = c('Zenodo', 'GEO', 'ImmPort', 'OSF', 'Figshare',
      'BioStudies', 'ArrayExpress'), immport_vocab = NULL,
    verbose = TRUE, max_records = 1000L, include_files = FALSE
  ) {
    database <- match.arg(database)
    ast <- if (is.character(query)) parse_query(query) else query
    vocab <- if (database=='ImmPort' && is.null(immport_vocab)) {
      fetch_immport_vocab()
    } else {
      immport_vocab %||% list()
    }
    native <- compile_query(ast, database, immport_vocab = vocab)
    local_only <- attributes(native)$`local_only`
    if (verbose && length(local_only)>0) {
      message(
        database, ': applied locally only: ',
        paste(local_only, collapse = ', ')
      )
    }
    raw <- if (database %in% repository_databases()) {
      search_repository(ast, native, database, max_records, include_files, verbose)
    } else switch(
      database,
      'Zenodo' = desc_zenodo(fetch_zenodo(native, verbose = verbose)),
      'GEO' = native %>%
        fetch_geo_uids(verbose = verbose) %>%
        fetch_geo_summaries(verbose = verbose) %>%
        desc_geo(),
      'ImmPort' = native %>%
        map(function(p) fetch_immport_params(p, verbose = verbose)) %>%
        list_c() %>%
        desc_immport()
    )
    files <- raw[['Files']]
    res <- standardize_summary(raw, database)
    if (database %in% repository_databases()) res$SearchText <- raw[['SearchText']]
    res$QueryMatch <- evaluate_query(ast, res)
    if (include_files && database %in% repository_databases()) res$Files <- files
    attributes(res)$`query` <- format_query(ast)
    attributes(res)$`native_query` <- native
    attributes(res)$`local_only` <- local_only
    if (database %in% repository_databases()) {
      attr(res, 'unavailable_records') <- attr(raw, 'unavailable_records')
    }
    res
  }

#' Search across databases for records of biological datasets
#' 
#' @param query A character string representing the query to be parsed and executed.
#' @param databases Databases to search. ArrayExpress is a subset of BioStudies;
#'   normally select one of these, rather than both.
#' @param immport_vocab A named list representing the ImmPort vocabulary for mapping. Specified by default.
#' @inheritParams search_records
#'
search_all <-
  function(
    query, databases = c('Zenodo', 'GEO', 'ImmPort', 'OSF', 'Figshare', 'BioStudies'),
    immport_vocab = NULL, verbose = TRUE, max_records = 1000L, include_files = FALSE
  ) {
    ast <- parse_query(query)
    vocab <- if ('ImmPort'%in%databases && is.null(immport_vocab)) {
      fetch_immport_vocab()
    } else {
      immport_vocab %||% list()
    }
    databases %>%
      map(function(db) {
        tryCatch(
          search_records(ast, db, immport_vocab = vocab, verbose = verbose,
            max_records = max_records, include_files = include_files),
          error = function(e) {
            warning(db, ' skipped: ', conditionMessage(e), call. = FALSE)
            NULL
          }
        )
      }) %>%
      list_rbind()
  }

