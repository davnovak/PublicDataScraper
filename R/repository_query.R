# Query compilers for repositories with heterogeneous biological metadata.
repository_databases <- function() c('OSF', 'Figshare', 'BioStudies', 'ArrayExpress')

query_quote <- function(x) {
  x <- gsub('\\', '\\\\', x, fixed = TRUE)
  paste0('"', gsub('"', '\\"', x, fixed = TRUE), '"')
}

compile_repository_query <- function(ast, database) {
  local_only <- character()
  relax <- function(n) {
    if (n$type == 'not') {
      local_only <<- union(local_only, query_fields(n))
      return(node_const(TRUE))
    }
    if (n$type %in% c('and', 'or')) {
      return(simplify_query(node_bool(n$type, map(n$args, relax))))
    }
    if (n$type %in% c('term', 'range')) {
      supported <- !is.na(field_info(n$field, database))
      if (n$type == 'range' && n$from == '*' && n$to == '*') {
        local_only <<- union(local_only, n$field)
        return(node_const(TRUE))
      }
      # Only push down wildcard forms whose native meaning is known.
      if (n$type == 'term' && str_detect(n$value, '[*?]')) {
        wildcard_ok <- if (database %in% c('BioStudies', 'ArrayExpress')) {
          grepl('^[[:alnum:]_][[:alnum:]_*?]*$', n$value)
        } else if (database == 'OSF') {
          grepl('^[[:alnum:]_]+\\*$', n$value)
        } else FALSE
        supported <- supported && wildcard_ok
      }
      if (!supported) {
        local_only <<- union(local_only, n$field)
        return(node_const(TRUE))
      }
    }
    n
  }
  relaxed <- relax(ast)
  render <- function(n) {
    switch(n$type,
      'term' = {
        field <- field_info(n$field, database)
        value <- if (database %in% c('BioStudies', 'ArrayExpress') &&
          str_detect(n$value, '[*?]')) n$value else query_quote(n$value)
        # Quoted Figshare titles match the whole title. Search their words
        # unquoted, and enforce the requested phrase on the returned title.
        if (database == 'Figshare' && field == 'title') {
          words <- tolower(str_extract_all(n$value, '[[:alnum:]]+')[[1]])
          if (!length(words)) stop('Figshare: title needs a word', call. = FALSE)
          local_only <<- union(local_only, n$field)
          return(paste0('(', paste0(':title: ', words, collapse = ' AND '), ')'))
        }
        if (database == 'OSF') {
          # All native field clauses are emitted as separate text-search
          # parameters below; complex expressions use a broader text scope.
          return(value)
        }
        if (database == 'Figshare') {
          return(paste0(':', if (field == 'ANY') 'search_term' else field,
            ': ', value))
        }
        if (field == 'ANY') value else paste0(field, ':', value)
      },
      'range' = {
        field <- field_info(n$field, database)
        lower <- if (n$from == '*') NULL else as.Date(ymd(n$from, truncated = 2))
        upper <- if (n$to == '*') NULL else as.Date(ymd(n$to, truncated = 2))
        if (database == 'Figshare') {
          parts <- c(
            if (!is.null(lower)) paste0(':posted_after: ', lower),
            if (!is.null(upper)) paste0(':posted_before: ', upper + 1)
          )
          if (!length(parts)) return('')
          return(paste0('(', paste(parts, collapse = ' AND '), ')'))
        }
        paste0(field, ':[', if (is.null(lower)) '*' else lower, ' TO ',
          if (is.null(upper)) '*' else upper, ']')
      },
      'and' = , 'or' = paste0('(', paste(map_chr(n$args, render),
        collapse = if (n$type == 'and') ' AND ' else ' OR '), ')'),
      'true' = '',
      stop('Unsupported repository query node: ', n$type, call. = FALSE)
    )
  }
  if (relaxed$type == 'true') {
    stop(database, ': nothing in the query can be searched there; add a ',
      'positive text term (wildcards, NOT, sample counts and file types may ',
      'require local filtering)', call. = FALSE)
  }
  query <- render(relaxed)
  if (database == 'OSF') {
    # A fielded single term can use an exact property path. Mixed fields
    # are searched in their union, preserving a superset for local matching.
    paths <- c('title', 'description', 'subject', 'creator.name', 'identifier')
    if (relaxed$type == 'term') {
      field <- field_info(relaxed$field, database)
      if (field != 'ANY') paths <- field
    } else {
      local_only <- union(local_only, query_fields(relaxed))
    }
    # Trove uses +, | and - rather than spelled-out Boolean operators.
    render_osf <- function(n) {
      if (n$type == 'term') {
        return(if (endsWith(n$value, '*')) n$value else query_quote(n$value))
      }
      paste0('(', paste(map_chr(n$args, render_osf),
        collapse = if (n$type == 'and') ' + ' else ' | '), ')')
    }
    query <- setNames(list(render_osf(relaxed)),
      paste0('cardSearchText[', paste(paths, collapse = ','), ']'))
    query[['cardSearchFilter[resourceType]']] <- 'Project,Registration'
    query$acceptMediatype <- 'application/json'
  }
  if (database == 'Figshare' &&
      (nchar(query) > 1000L || str_count(query, ' (AND|OR) ') > 10L)) {
    stop('Figshare: compiled query exceeds 1000 characters or 10 operators; ',
      'split the query into smaller searches', call. = FALSE)
  }
  attr(query, 'local_only') <- local_only
  query
}
