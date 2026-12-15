## Query language for open-data search ----
# One query syntax: parsed once, compiled to each database's native syntax,
# then re-applied locally to the standardized results. See README_query.md.

## Field map ----

#' Searchable fields & their per-database translations
#'
#' One row per field usable as `field:value` in a query.
#' Database columns hold the native field searched server-side:
#'   - a field name/tag: searched in that field
#'   - 'ANY': sent as free text, so it matches anywhere in the record
#'   - NA: not searchable there; applied only by the local filter
#' `Local` is the standardized-results column used by the local filter
#' (NA = all text). Where a database maps a field to 'ANY', the local filter
#' also searches all text, so server & local meaning stay the same.
#' `Kind`: 'text', 'facet' (ImmPort controlled vocabulary), 'id',
#' 'filetype', 'date' & 'number' (the last two accept ranges only).
field_map <-
  function() {
    out <- tribble(
      ~'Field', ~'Kind', ~'Local', ~'Zenodo', ~'GEO', ~'ImmPort',
      'any', 'text', NA, 'ANY', 'ANY', 'ANY',
      'title', 'text', 'Title', 'metadata.title', 'TITL', 'ANY',
      'description', 'text', 'Description', 'metadata.description', 'DESC',
      'ANY',
      'keywords', 'text', 'Keywords', 'metadata.subjects.subject', 'ANY',
      'ANY',
      'author', 'text', 'Creators', 'metadata.creators.person_or_org.name',
      'AUTH', NA,
      'organism', 'facet', 'Organism', 'ANY', 'ORGN', 'species',
      'assay', 'facet', 'AssayType', 'ANY', 'ANY', 'assayMethod',
      'condition', 'facet', 'Keywords', 'ANY', 'ANY', 'conditionOrDisease',
      'accession', 'id', 'Accession', 'ANY', 'ACCN', 'studyAccession',
      'record_type', 'text', 'RecordType', 'metadata.resource_type.id', 'ETYP',
      NA,
      'file_type', 'filetype', 'FileTypes', 'files.entries.key', 'SFIL', NA,
      'date', 'date', 'PubDate', 'metadata.publication_date', 'PDAT', NA,
      'n_samples', 'number', 'NSamples', NA, 'NSAM', NA
    )
    out$OSF <- c('ANY', 'title', 'description', 'ANY', 'ANY', 'ANY',
      'ANY', 'ANY', 'ANY', NA, NA, NA, NA)
    out$Figshare <- c('ANY', 'title', 'description', 'ANY', 'authors',
      'ANY', 'ANY', 'ANY', 'ANY', NA, NA, 'posted_date', NA)
    out$BioStudies <- c('ANY', 'title', 'ANY', 'ANY', 'author', 'ANY',
      'ANY', 'ANY', 'accession', NA, NA, 'release_date', NA)
    out$ArrayExpress <- out$BioStudies
    out
}

field_info <-
  function(field, column) {
    # fun: look up one cell of `field_map()`
    field_map()[[column]][match(field, field_map()$`Field`)]
  }

#' Return controlled vocabularies of ImmPort facets
#'
fetch_immport_vocab <-
  function(base_url = 'https://www.immport.org/data/query/api/search/study') {
    resp <- request(base_url) %>%
      req_url_query(pageSize = 1, sourceFields = 'study_accession') %>%
      perform_json('ImmPort vocabulary')
    params <- field_map() %>%
      dplyr::filter(`Kind`=='facet' & !is.na(`ImmPort`) & `ImmPort`!='ANY') %>%
      pull(`ImmPort`)
    params %>%
      map(function(p) {
        agg <- str_to_lower(str_replace_all(p, '([A-Z])', '_\\1'))
        keys <- map_chr(
          resp$aggregations[[agg]]$buckets %||% list(),
          function(b) chr1(b$key)
        )
        if (length(keys)==0) NULL else keys[!is.na(keys)]
      }) %>%
      set_names(params)
  }

## AST constructors ----
# node types: 'term', 'range', 'and', 'or', 'not', 'true', 'false';
# ImmPort compilation also uses 'facetset' (OR of values of one facet)

node_term <-
  function(value, field = 'any', phrase = FALSE) {
    list('type' = 'term', 'field' = field, 'value' = value, 'phrase' = phrase)
  }

node_range <-
  function(field, from, to) {
    list('type' = 'range', 'field' = field, 'from' = from, 'to' = to)
  }

node_bool <-
  function(op, args) {
    list('type' = op, 'args' = args)
  }

node_not <-
  function(arg) {
    list('type' = 'not', 'arg' = arg)
  }

node_const <-
  function(value) {
    list('type' = if (value) 'true' else 'false')
  }

## Tokenizer & parser ----

tokenize_query <-
  function(query) {
    # fun: split a query string into typed tokens
    patterns <- c(
      'ws' = '^\\s+',
      'lparen' = '^\\(',
      'rparen' = '^\\)',
      'range' = '^([A-Za-z_]+):\\[\\s*([^\\s\\]]+)\\s+TO\\s+([^\\s\\]]+)\\s*\\]',
      'field' = '^([A-Za-z_]+):',
      'phrase' = '^"([^"]*)"',
      'word' = '^[^\\s()"]+'
    )
    tokens <- list()
    rest <- query
    while (nzchar(rest)) {
      idx <- detect_index(patterns, function(p) str_detect(rest, p))
      if (idx==0) {
        stop('Cannot parse query near: ', str_trunc(rest, 40), call. = FALSE)
      }
      kind <- names(patterns)[idx]
      m <- str_match(rest, patterns[[idx]])
      rest <- str_sub(rest, nchar(m[1])+1)
      if (kind=='ws') { next }
      if (kind=='word' && m[1]%in%c('AND', 'OR', 'NOT')) { kind <- 'op' }
      tokens[[length(tokens)+1]] <- list(
        'kind' = kind,
        'text' = m[1],
        'groups' = m[-1]
      )
    }
    tokens
  }

check_field <-
  function(field, kinds = NULL) {
    if (!field%in%field_map()$`Field`) {
      stop(
        'Unknown field "', field, '". Valid fields: ',
        paste(field_map()$`Field`, collapse = ', '), call. = FALSE
      )
    }
    kind <- field_info(field, 'Kind')
    if (!is.null(kinds) && !kind%in%kinds) {
      stop(
        'Field "', field, '" does not accept this kind of value',
        call. = FALSE
      )
    }
    if (is.null(kinds) && kind%in%c('date', 'number')) {
      stop(
        'Field "', field, '" takes a range, e.g. ', field, ':[a TO *]',
        call. = FALSE
      )
    }
    invisible(field)
  }

simplify_query <-
  function(node) {
    # fun: flatten nested AND/OR & fold TRUE/FALSE constants
    if (node$type=='not') {
      arg <- simplify_query(node$arg)
      return(
        switch(
          arg$type,
          'true' = node_const(FALSE),
          'false' = node_const(TRUE),
          'not' = arg$arg,
          node_not(arg)
        )
      )
    }
    if (!node$type%in%c('and', 'or')) { return(node) }
    is_and <- node$type=='and'
    args <- node$args %>%
      map(simplify_query) %>%
      map(function(a) if (a$type==node$type) a$args else list(a)) %>%
      purrr::list_flatten()
    absorbing <- if (is_and) 'false' else 'true'
    neutral <- if (is_and) 'true' else 'false'
    if (any(map_chr(args, 'type')==absorbing)) {
      return(node_const(!is_and))
    }
    args_kept <- discard(args, function(a) a$type==neutral)
    if (length(args_kept)==0) { return(node_const(is_and)) }
    if (length(args_kept)==1) { return(args_kept[[1]]) }
    node_bool(node$type, args_kept)
  }

#' Parse a query string into a syntax tree
#'
#' Grammar (precedence NOT > AND > OR; adjacent terms are ANDed):
#'   word        single term; `*` & `?` are wildcards
#'   "a phrase"  exact phrase
#'   field:term, field:"phrase", field:(sub-query)  restrict to a field
#'   `field:[from TO to]` inclusive range for date/number fields; `*` = open
#'   AND, OR, NOT (upper case), parentheses
#' Fields are listed in `field_map()`.
#'
#' @param query query string
#' @return nested list (AST); print it via `format_query()`
parse_query <-
  function(query) {
    stopifnot(
      '`query` must be one string' = is.character(query) && length(query)==1
    )
    tokens <- tokenize_query(query)
    pos <- 1L
    peek <- function() {
      if (pos<=length(tokens)) tokens[[pos]] else list('kind' = 'eof')
    }
    advance <- function() {
      tok <- peek()
      pos <<- pos+1L
      tok
    }
    is_op <- function(tok, op) tok$kind=='op' && tok$text==op
    starts_operand <- function(tok) {
      tok$kind%in%c('lparen', 'field', 'range', 'phrase', 'word') ||
        is_op(tok, 'NOT')
    }
    expect_rparen <- function() {
      if (advance()$kind!='rparen') {
        stop('Missing closing parenthesis', call. = FALSE)
      }
    }
    parse_or <- function(field) {
      args <- list(parse_and(field))
      while (is_op(peek(), 'OR')) {
        advance()
        args[[length(args)+1]] <- parse_and(field)
      }
      node_bool('or', args)
    }
    parse_and <- function(field) {
      args <- list(parse_not(field))
      repeat {
        if (is_op(peek(), 'AND')) {
          advance()
        } else if (!starts_operand(peek())) {
          break
        }
        args[[length(args)+1]] <- parse_not(field)
      }
      node_bool('and', args)
    }
    parse_not <- function(field) {
      if (is_op(peek(), 'NOT')) {
        advance()
        return(node_not(parse_not(field)))
      }
      parse_primary(field)
    }
    parse_primary <- function(field) {
      tok <- advance()
      switch(
        tok$kind,
        'lparen' = {
          node <- parse_or(field)
          expect_rparen()
          node
        },
        'field' = {
          fld <- tok$groups[1]
          nxt <- advance()
          if (nxt$kind=='lparen') {
            check_field(fld, kinds = c('text', 'facet', 'id', 'filetype'))
            node <- parse_or(fld)
            expect_rparen()
            node
          } else if (nxt$kind%in%c('word', 'phrase')) {
            check_field(fld)
            node_term(
              if (nxt$kind=='phrase') nxt$groups[1] else nxt$text,
              fld, phrase = nxt$kind=='phrase'
            )
          } else {
            stop('Expected a value after "', fld, ':"', call. = FALSE)
          }
        },
        'range' = {
          check_field(tok$groups[1], kinds = c('date', 'number'))
          node_range(tok$groups[1], tok$groups[2], tok$groups[3])
        },
        'phrase' = node_term(tok$groups[1], field, phrase = TRUE),
        'word' = node_term(tok$text, field),
        stop('Unexpected "', tok$text %||% 'end of query', '"', call. = FALSE)
      )
    }
    res <- simplify_query(parse_or('any'))
    if (peek()$kind!='eof') {
      stop('Unexpected "', peek()$text, '"', call. = FALSE)
    }
    res
  }

format_query <-
  function(node) {
    # fun: render AST back in the canonical syntax (for checking parses)
    wrap <- function(n) {
      s <- format_query(n)
      if (n$type%in%c('and', 'or')) paste0('(', s, ')') else s
    }
    switch(
      node$type,
      'term' = paste0(
        if (node$field=='any') '' else paste0(node$field, ':'),
        if (node$phrase) paste0('"', node$value, '"') else node$value
      ),
      'facetset' = paste0(
        node$field, ':{', paste(node$values, collapse = '|'), '}'
      ),
      'range' = paste0(node$field, ':[', node$from, ' TO ', node$to, ']'),
      'not' = paste0('NOT ', wrap(node$arg)),
      'and' = paste(map_chr(node$args, wrap), collapse = ' AND '),
      'or' = paste(map_chr(node$args, wrap), collapse = ' OR '),
      'true' = '<TRUE>',
      'false' = '<FALSE>'
    )
  }

## Relaxation ----
# A database that can't express part of a query gets a broader query
# instead: unsupported parts become TRUE (or FALSE under NOT, so that the
# negation is TRUE). The server result is then a superset & the local
# filter restores the exact meaning. It never narrows the result.

field_supported <-
  function(node, database, positive = TRUE) {
    # fun: can the database search this leaf without narrowing results?
    #      a field sent as free text ('ANY') matches more than the field
    #      itself, which is fine in positive position but narrows under NOT
    native <- field_info(node$field, database)
    if (is.na(native)) { return(FALSE) }
    if (node$type=='range') { return(native!='ANY') }
    positive || native!='ANY' || node$field=='any'
  }

relax_query <-
  function(
    node, database, not_mode = c('any', 'in_and', 'none'), positive = TRUE,
    not_ok = TRUE
  ) {
    # fun: replace unsupported parts by polarity-aware constants;
    #      not_mode: where NOT is allowed ('in_and' = only as an AND
    #      member alongside a positive member, as in Entrez's binary NOT)
    not_mode <- match.arg(not_mode)
    relax_child <- function(n, positive, not_ok) {
      relax_query(n, database, not_mode, positive, not_ok)
    }
    res <- switch(
      node$type,
      'term' = , 'range' = if (field_supported(node, database, positive)) {
        node
      } else {
        node_const(positive)
      },
      'not' = if (not_mode=='none' || !not_ok) {
        node_const(positive)
      } else {
        node_not(relax_child(node$arg, !positive, not_mode=='any'))
      },
      'and' = {
        has_pos <- any(map_chr(node$args, 'type')!='not')
        node_bool('and', map(node$args, function(a) {
          relax_child(a, positive, not_mode=='any' || has_pos)
        }))
      },
      'or' = node_bool('or', map(node$args, function(a) {
        relax_child(a, positive, not_mode=='any')
      })),
      node
    )
    simplify_query(res)
  }

query_fields <-
  function(node) {
    # fun: all fields used in a query
    switch(
      node$type,
      'term' = , 'range' = node$field,
      'not' = query_fields(node$arg),
      'and' = , 'or' = unique(unlist(map(node$args, query_fields))),
      character()
    )
  }

## Compiler: Zenodo ----
# Elasticsearch query-string syntax (InvenioRDM)

zenodo_value <-
  function(node) {
    # fun: format a term value, quoting anything w/ special characters
    special <- str_detect(node$value, '[^A-Za-z0-9_*?.]')
    if (node$phrase || special) {
      paste0('"', str_replace_all(node$value, '"', '\\\\"'), '"')
    } else {
      node$value
    }
  }

compile_zenodo <-
  function(node) {
    wrap <- function(n) {
      s <- compile_zenodo(n)
      if (n$type%in%c('and', 'or')) paste0('(', s, ')') else s
    }
    switch(
      node$type,
      'term' = {
        native <- field_info(node$field, 'Zenodo')
        if (field_info(node$field, 'Kind')=='filetype') {
          paste0(native, ':*.', str_remove(str_to_lower(node$value), '^\\.'))
        } else if (native=='ANY') {
          zenodo_value(node)
        } else {
          paste0(native, ':', zenodo_value(node))
        }
      },
      'range' = paste0(
        field_info(node$field, 'Zenodo'), ':[', node$from, ' TO ', node$to,
        ']'
      ),
      'not' = paste0('NOT ', wrap(node$arg)),
      'and' = paste(map_chr(node$args, wrap), collapse = ' AND '),
      'or' = paste(map_chr(node$args, wrap), collapse = ' OR ')
    )
  }

## Compiler: GEO ----
# Entrez syntax: value[TAG], from:to[TAG] ranges, binary NOT

geo_range_value <-
  function(x, kind, end) {
    if (x!='*') {
      return(if (kind=='date') str_replace_all(x, '-', '/') else x)
    }
    if (kind=='date') {
      if (end=='from') '1800/01/01' else '3000/12/31'
    } else {
      if (end=='from') '0' else '1000000000'
    }
  }

compile_geo <-
  function(node) {
    wrap <- function(n) {
      s <- compile_geo(n)
      if (n$type%in%c('and', 'or')) paste0('(', s, ')') else s
    }
    switch(
      node$type,
      'term' = {
        native <- field_info(node$field, 'GEO')
        val <- if (node$phrase) paste0('"', node$value, '"') else node$value
        if (native=='ANY') val else paste0(val, '[', native, ']')
      },
      'range' = {
        kind <- field_info(node$field, 'Kind')
        paste0(
          geo_range_value(node$from, kind, 'from'), ':',
          geo_range_value(node$to, kind, 'to'),
          '[', field_info(node$field, 'GEO'), ']'
        )
      },
      'and' = {
        is_neg <- map_chr(node$args, 'type')=='not'
        if (all(is_neg)) {
          stop('GEO: NOT must follow a positive term', call. = FALSE)
        }
        pos <- paste(map_chr(node$args[!is_neg], wrap), collapse = ' AND ')
        neg <- map_chr(node$args[is_neg], function(a) {
          paste0(' NOT ', wrap(a$arg))
        })
        paste0(pos, paste(neg, collapse = ''))
      },
      'or' = paste(map_chr(node$args, wrap), collapse = ' OR '),
      'not' = stop('GEO: NOT must follow a positive term', call. = FALSE)
    )
  }

## Compiler: ImmPort ----
# Search API: `term` ANDs all its words; each facet parameter takes
# comma-separated values (OR); term & facets are ANDed. No OR across
# different parts & no NOT, so the query is expanded into a union of
# requests (disjunctive normal form).

collect_facetsets <-
  function(node) {
    # fun: turn OR-groups of values of one ImmPort facet into one node
    if (!node$type%in%c('and', 'or')) { return(node) }
    args <- map(node$args, collect_facetsets)
    leaf_fields <- map_chr(args, function(a) {
      if (a$type=='term') a$field else NA_character_
    })
    native <- field_info(leaf_fields, 'ImmPort')
    is_facet <- !is.na(native) & native!='ANY'
    same_facet <- node$type=='or' && all(!is.na(leaf_fields)) &&
      n_distinct(leaf_fields)==1 && all(is_facet)
    if (same_facet) {
      return(list(
        'type' = 'facetset', 'field' = leaf_fields[1],
        'values' = map_chr(args, 'value')
      ))
    }
    node_bool(node$type, args)
  }

to_dnf <-
  function(node, max_terms = 50L) {
    # fun: expand into a list of conjunctions (each a list of leaves)
    res <- switch(
      node$type,
      'true' = list(list()),
      'false' = list(),
      'or' = list_c(map(node$args, to_dnf, max_terms = max_terms)),
      'and' = reduce(
        map(node$args, to_dnf, max_terms = max_terms),
        function(acc, nxt) {
          combos <- expand_grid('i' = seq_along(acc), 'j' = seq_along(nxt))
          map2(combos$`i`, combos$`j`, function(i, j) {
            c(acc[[i]], nxt[[j]])
          })
        }
      ),
      list(list(node))
    )
    if (length(res)>max_terms) {
      stop(
        'ImmPort: query expands to ', length(res), ' requests (max ',
        max_terms, '). Use facet fields (e.g. assay:) or fewer OR terms.',
        call. = FALSE
      )
    }
    res
  }

expand_facet_values <-
  function(values, vocab) {
    # fun: map query values onto ImmPort's controlled vocabulary using the
    #      same matching as the local filter (e.g. 'cytometry' ->
    #      'Flow Cytometry', 'Spectral Flow Cytometry'); NULL vocab =
    #      unknown, so the facet is skipped server-side (never narrows)
    if (is.null(vocab)) { return(NULL) }
    values %>%
      map(function(v) vocab[str_detect(vocab, term_regex(v))]) %>%
      unlist() %>%
      unique()
  }

compile_immport <-
  function(node, vocab = list()) {
    # fun: list of parameter sets, one request each; results are unioned
    conjunctions <- to_dnf(collect_facetsets(node))
    map(conjunctions, function(leaves) {
      free <- keep(leaves, function(l) {
        l$type=='term' && field_info(l$field, 'ImmPort')=='ANY'
      })
      facets <- discard(leaves, function(l) {
        l$type=='term' && field_info(l$field, 'ImmPort')=='ANY'
      })
      term <- map_chr(free, function(l) {
        if (l$phrase) paste0('"', l$value, '"') else l$value
      })
      params <- list()
      for (f in facets) {
        param <- field_info(f$field, 'ImmPort')
        if (!is.null(params[[param]])) { next } # AND of one facet: keep 1st
        vals <- if (f$type=='facetset') f$values else f$value
        vals_ok <- if (field_info(f$field, 'Kind')=='facet') {
          expand_facet_values(vals, vocab[[param]])
        } else {
          vals
        }
        if (is.null(vals_ok)) { next } # vocabulary unknown: local only
        if (length(vals_ok)==0) { return(NULL) } # no category can match
        params[[param]] <- paste(vals_ok, collapse = ',')
      }
      if (length(term)>0) { params$`term` <- paste(term, collapse = ' ') }
      params
    }) %>%
      compact() %>%
      unique()
  }

#' Compile a parsed query for one database
#'
#' @param ast output of `parse_query()`
#' @param database Zenodo, GEO, ImmPort, OSF, Figshare, BioStudies, or ArrayExpress.
#' @param geo_entry_type Entrez entry type added for GEO unless the query
#'   sets record_type ('gse' = Series)
#' @param immport_vocab named list of ImmPort facet vocabularies, from
#'   `fetch_immport_vocab()`; empty = no value mapping
#' @return Native query string, list of parameters (OSF), or list of
#'   parameter sets (ImmPort),
#'   w/ attribute `local_only`: fields applied only by the local filter
compile_query <-
  function(
    ast, database = c('Zenodo', 'GEO', 'ImmPort', 'OSF', 'Figshare',
      'BioStudies', 'ArrayExpress'), geo_entry_type = 'gse',
    immport_vocab = list()
  ) {
    database <- match.arg(database)
    if (database %in% repository_databases()) {
      return(compile_repository_query(ast, database))
    }
    not_mode <- switch(
      database, 'Zenodo' = 'any', 'GEO' = 'in_and', 'ImmPort' = 'none'
    )
    relaxed <- relax_query(ast, database, not_mode, not_ok = not_mode=='any')
    if (relaxed$type=='true') {
      stop(
        database, ': nothing in the query can be searched there; ',
        'add a term it supports', call. = FALSE
      )
    }
    res <- switch(
      database,
      'Zenodo' = compile_zenodo(relaxed),
      'GEO' = {
        q <- compile_geo(relaxed)
        if ('record_type'%in%query_fields(ast) || is.null(geo_entry_type)) {
          q
        } else {
          paste0(
            if (relaxed$type=='or') paste0('(', q, ')') else q,
            ' AND ', geo_entry_type, '[ETYP]'
          )
        }
      },
      'ImmPort' = compile_immport(relaxed, immport_vocab)
    )
    attributes(res)$`local_only` <- setdiff(
      query_fields(ast), query_fields(relaxed)
    )
    res
  }

## Local evaluation ----

term_regex <-
  function(value) {
    # fun: case-insensitive whole-word pattern; * & ? are wildcards;
    #      spaces & hyphens are interchangeable ('CAR T' = 'CAR-T')
    value %>%
      str_escape() %>%
      str_replace_all('\\\\\\*', '\\\\w*') %>%
      str_replace_all('\\\\\\?', '\\\\w') %>%
      str_replace_all('(\\\\?-|\\s)+', '[-\\\\s]+') %>%
      paste0('(?<!\\w)', ., '(?!\\w)') %>%
      regex(ignore_case = TRUE)
  }

all_text <-
  function(df) {
    # fun: all searchable text of each record, for 'any'-type matching
    cols <- c(
      'Title', 'Description', 'Keywords', 'AssayType', 'Organism',
      'Creators', 'FileTypes', 'Accession', 'Doi', 'RecordType', 'SearchText'
    )
    df[intersect(cols, names(df))] %>%
      mutate(across(everything(), function(x) coalesce(as.character(x), ''))) %>%
      pmap_chr(paste)
  }

#' Evaluate a parsed query on standardized results
#'
#' Applies the exact query to every record the same way regardless of the
#' source database. A field a database maps to 'ANY' is matched against
#' all text of that database's records. Missing metadata gives NA
#' (three-valued logic), so TRUE = matches, FALSE = fails, NA = can't tell.
#'
#' @param ast output of `parse_query()`
#' @param df standardized results (needs `Database` & the `Local` columns)
#' @return logical vector, one value per row
evaluate_query <-
  function(ast, df) {
    text_any <- all_text(df)
    field_text <- function(field) {
      local <- field_info(field, 'Local')
      native <- map_chr(df$`Database`, function(db) {
        field_info(field, db) %||% NA_character_
      })
      col <- if (is.na(local)) text_any else as.character(df[[local]])
      if_else(!is.na(native) & native=='ANY', text_any, col)
    }
    eval_node <- function(node) {
      switch(
        node$type,
        'term' = str_detect(field_text(node$field), term_regex(node$value)),
        'range' = {
          vals <- df[[field_info(node$field, 'Local')]]
          to_val <- function(x) {
            if (x=='*') { return(NA) }
            if (inherits(vals, 'Date')) ymd(x, truncated = 2) else as.numeric(x)
          }
          lo <- to_val(node$from)
          hi <- to_val(node$to)
          (is.na(lo) | vals>=lo) & (is.na(hi) | vals<=hi)
        },
        'not' = !eval_node(node$arg),
        'and' = reduce(map(node$args, eval_node), `&`),
        'or' = reduce(map(node$args, eval_node), `|`),
        'true' = rep(TRUE, nrow(df)),
        'false' = rep(FALSE, nrow(df))
      )
    }
    if (nrow(df)==0) { return(logical()) }
    eval_node(ast)
  }

#' Show how a query is parsed & what each database receives
#'
#' @param query query string
#' @param immport_vocab output of `fetch_immport_vocab()`
#' @param databases Databases whose translations should be shown.
#' @return tibble: Database, NativeQuery, LocalOnly (fields enforced only
#'   by the local filter); the parsed query is printed
explain_query <-
  function(query, immport_vocab = NULL,
    databases = c('Zenodo', 'GEO', 'ImmPort', 'OSF', 'Figshare', 'BioStudies')) {
    # ImmPort facets are skipped unless `immport_vocab` is given
    ast <- parse_query(query)
    if ('ImmPort' %in% databases && is.null(immport_vocab)) {
      immport_vocab <- fetch_immport_vocab()
    }
    message('Parsed as: ', format_query(ast))
    databases %>%
      map(function(db) {
        compiled <- tryCatch(
          compile_query(ast, db, immport_vocab = immport_vocab),
          error = function(e) structure(
            paste('ERROR:', conditionMessage(e)), 'local_only' = character()
          )
        )
        native <- if (db == 'OSF' && is.list(compiled)) {
          paste(names(compiled), unlist(compiled, use.names = FALSE),
            sep = '=', collapse = '&')
        } else if (is.list(compiled)) {
          map_chr(compiled, function(p) {
            paste(names(p), p, sep = '=', collapse = '&')
          }) %>%
            paste(collapse = ' | ')
        } else {
          compiled
        }
        tibble(
          'Database' = db,
          'NativeQuery' = native,
          'LocalOnly' = paste(attributes(compiled)$`local_only`, collapse = ', ')
        )
      }) %>%
      list_rbind()
  }

