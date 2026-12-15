test_that('BioStudies cursor pages are followed and scoped to ArrayExpress', {
  calls <- list()
  local_mocked_bindings(repository_request = function(url, params = list(), body = NULL) {
    calls[[length(calls) + 1L]] <<- list(url = url, params = params)
    if (is.null(params$cursor)) list(hits = list(list(accession = 'E-1')), nextCursor = 'opaque')
    else list(hits = list(list(accession = 'E-2')), nextCursor = NULL)
  })
  expect_equal(fetch_repository_ids('CITE-seq', 'ArrayExpress', 10L, FALSE), c('E-1', 'E-2'))
  expect_match(calls[[1]]$url, '/arrayexpress/search', fixed = TRUE)
  expect_identical(calls[[2]]$params$cursor, 'opaque')
})

test_that('Figshare uses a fixed page size and deduplicates records', {
  sizes <- integer()
  local_mocked_bindings(repository_request = function(url, params = list(), body = NULL) {
    sizes <<- c(sizes, body$page_size)
    ids <- if (body$page == 1L) seq_len(100) else c(100L, 101L)
    map(ids, function(i) list(id = i))
  })
  expect_equal(length(fetch_repository_ids('cytometry', 'Figshare', 150L, FALSE)), 101L)
  expect_identical(sizes, c(100L, 100L))
})

test_that('search failures and repeated cursors cannot masquerade as complete results', {
  local_mocked_bindings(repository_request = function(...) {
    list(hits = list(list(accession = 'E-1')), nextCursor = 'repeat')
  })
  expect_error(fetch_repository_ids('x', 'BioStudies', 10, FALSE), 'repeated cursor')
  expect_error(repository_limit(Inf), 'finite integer')
  expect_error(repository_limit(0), 'positive finite integer')
})

test_that('full metadata retains nested sample and protocol annotations', {
  study <- list(accno = 'E-1', attributes = list(list(name = 'AttachTo', value = 'ArrayExpress'),
    list(name = 'ReleaseDate', value = '2020-01-01')), section = list(type = 'Study',
    attributes = list(list(name = 'Title', value = 'CITE-seq')),
    subsections = list(list(list(type = 'Samples', attributes = list(
      list(name = 'Sample count', value = '2'), list(name = 'Organism', value = 'Homo sapiens')))))))
  local_mocked_bindings(repository_request = function(url, ...) {
    if (endsWith(url, '/info')) list(httpLink = 'https://example.org/root') else study
  })
  m <- get_metadata('E-1', 'ArrayExpress')
  expect_identical(m$study, study)
  d <- repository_description(m, 'E-1', 'ArrayExpress')
  expect_identical(d$NSamples, 2L)
  expect_equal(d$Organism, 'Homo sapiens')
  expect_error(get_metadata('../bad', 'BioStudies'), 'Invalid')
})

test_that('OSF registration records use the registrations endpoint', {
  local_mocked_bindings(repository_request = function(url, ...) {
    if (grepl('/nodes/', url, fixed = TRUE)) {
      rlang::abort('not found', class = 'httr2_http_404')
    }
    list(data = list(id = 'abc', attributes = list(title = 'Registration')))
  })
  expect_equal(get_metadata('abc', 'OSF')$node$attributes$title, 'Registration')
})

test_that('public institutional Figshare details can fall back to v2', {
  local_mocked_bindings(repository_request = function(url, ...) {
    if (grepl('/v3/', url, fixed = TRUE)) {
      rlang::abort('not available through v3', class = 'httr2_http_403')
    }
    list(id = 1, title = 'cytometry', defined_type_name = 'dataset')
  })
  m <- get_metadata('1', 'Figshare')
  expect_equal(repository_description(m, '1', 'Figshare')$RecordType, 'dataset')
})

test_that('one stale OSF search hit does not discard accessible records', {
  local_mocked_bindings(
    fetch_repository_ids = function(...) c('gone', 'live'),
    get_metadata = function(id, database) {
      if (id == 'gone') rlang::abort('not found', class = 'httr2_http_404')
      list(node = list(attributes = list(title = 'cytometry', date_created = '2020-01-01')))
    }
  )
  expect_warning(x <- search_records('cytometry', 'OSF', verbose = FALSE), 'skipped unavailable')
  expect_equal(x$Id, 'live')
  expect_equal(attr(x, 'unavailable_records'), 'gone')
  expect_true(x$QueryMatch)
})

test_that('file predicates hydrate inventories before local evaluation', {
  local_mocked_bindings(
    fetch_repository_ids = function(...) '1',
    get_metadata = function(...) list(fields = list(title = 'cytometry')),
    repository_files = function(...) manifest_row('Figshare', '1', '2', 'protein.mtx.gz')
  )
  x <- search_records('cytometry AND file_type:mtx', 'Figshare', verbose = FALSE)
  expect_true(x$QueryMatch)
  expect_false('Files' %in% names(x))
  x <- search_records('cytometry', 'Figshare', verbose = FALSE, include_files = TRUE)
  expect_equal(x$Files[[1]]$Name, 'protein.mtx.gz')
})

test_that('empty new-repository searches retain typed results and file columns', {
  local_mocked_bindings(fetch_repository_ids = function(...) character())
  for (db in repository_databases()) {
    x <- search_records('cytometry', db, verbose = FALSE, include_files = TRUE)
    expect_equal(nrow(x), 0L)
    expect_type(x$QueryMatch, 'logical')
    expect_type(x$Files, 'list')
  }
})

test_that('existing adapters still dispatch and evaluate correctly', {
  local_mocked_bindings(fetch_zenodo = function(...) list(list(
    id = 1, metadata = list(title = 'cytometry', publication_date = '2020-01-01'),
    links = list(html = 'https://zenodo.org/records/1'))))
  x <- search_records('cytometry', 'Zenodo', verbose = FALSE)
  expect_equal(x$Id, '1')
  expect_true(x$QueryMatch)
  expect_false('Files' %in% names(x))
})
