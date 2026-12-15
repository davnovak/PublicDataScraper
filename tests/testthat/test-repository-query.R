test_that('new repository compilers preserve Boolean meaning and report relaxation', {
  ast <- parse_query('title:cytometry AND NOT organism:mouse AND n_samples:[2 TO *]')
  for (db in repository_databases()) {
    q <- compile_query(ast, db)
    expect_setequal(attr(q, 'local_only'),
      c('organism', 'n_samples', if (db == 'Figshare') 'title'))
    expect_false(any(grepl('mouse', unlist(q))))
  }
  q <- compile_query(parse_query('title:flow OR description:CyTOF'), 'OSF')
  expect_match(q[[1]], '|', fixed = TRUE)
  expect_named(q, c('cardSearchText[title,description,subject,creator.name,identifier]',
    'cardSearchFilter[resourceType]', 'acceptMediatype'))
  expect_setequal(attr(q, 'local_only'), c('title', 'description'))
})

test_that('unsupported OR branches never become a narrowing server query', {
  for (db in repository_databases()) {
    expect_error(compile_query(parse_query('cytometry OR n_samples:[2 TO *]'), db),
      'nothing in the query')
    expect_error(compile_query(parse_query('NOT mouse'), db), 'positive text term')
    if (db %in% c('OSF', 'Figshare')) {
      expect_error(compile_query(parse_query('cytomet?'), db), 'nothing in the query')
    } else {
      expect_identical(as.character(compile_query(parse_query('cytomet?'), db)), 'cytomet?')
    }
    q <- compile_query(parse_query('cytometry AND file_type:fcs'), db)
    expect_contains(attr(q, 'local_only'), 'file_type')
  }
})

test_that('documented OSF prefix and BioStudies word wildcards are translated', {
  expect_equal(compile_query(parse_query('cytomet*'), 'OSF')[[1]], 'cytomet*')
  expect_equal(as.character(compile_query(parse_query('title:cyto*'), 'ArrayExpress')),
    'title:cyto*')
  expect_error(compile_query(parse_query('"flow cyto*"'), 'BioStudies'), 'nothing in the query')
})

test_that('dates are inclusive and Figshare whole-title matching is broadened', {
  q <- compile_query(parse_query('date:[2020-01-01 TO 2020-12-31]'), 'Figshare')
  expect_match(q, ':posted_before: 2021-01-01', fixed = TRUE)
  q <- compile_query(parse_query('title:"flow cytometry"'), 'Figshare')
  expect_match(q, ':title: flow AND :title: cytometry', fixed = TRUE)
  q <- compile_query(parse_query('title:"AND OR"'), 'Figshare')
  expect_match(q, ':title: and AND :title: or', fixed = TRUE)
  q <- compile_query(parse_query('cytometry AND date:[* TO *]'), 'Figshare')
  expect_identical(as.character(q), ':search_term: "cytometry"')
  q <- compile_query(parse_query('date:[2020 TO *]'), 'ArrayExpress')
  expect_match(q, 'release_date:[2020-01-01 TO *]', fixed = TRUE)
})

test_that('query limits and explanations are explicit', {
  ast <- parse_query(paste(rep('cytometry', 12), collapse = ' OR '))
  expect_error(compile_query(ast, 'Figshare'), '10 operators')
  x <- suppressMessages(explain_query('title:cytometry', databases = repository_databases()))
  expect_equal(nrow(x), 4L)
  expect_match(x$NativeQuery[x$Database == 'OSF'], 'cardSearchText[title]=', fixed = TRUE)
  expect_equal(field_map()$ArrayExpress, field_map()$BioStudies)
})

test_that('local matching uses full file extensions and preserves missing sample counts', {
  x <- standardize_summary(tibble(Id = '1', Title = 'flow cytometry',
    PubDate = '2020-06-01', FileTypes = file_types(c('RNA.mtx.gz', 'sample.fcs'))), 'Figshare')
  expect_true(evaluate_query(parse_query('file_type:mtx AND file_type:fcs'), x))
  expect_true(is.na(evaluate_query(parse_query('n_samples:[2 TO *]'), x)))
  expect_false(evaluate_query(parse_query('NOT assay:cytometry'), x))
  x$SearchText <- 'Deposited sample annotation: CD34-negative'
  expect_true(evaluate_query(parse_query('assay:"CD34 negative"'), x))
})
