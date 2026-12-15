test_that('BioStudies file indexes paginate and retain native annotations', {
  local_mocked_bindings(repository_request = function(url, params = list(), ...) {
    i <- params$offset + 1L
    list(items = list(list(path = paste0('folder/protein ', i, '.mtx.gz'),
      Size = 12L, Description = 'Antibody counts', Section = 'processed-data')),
      pagination = list(offset = params$offset, total = 2L))
  })
  m <- list(info = list(httpLink = 'https://example.org/study'))
  f <- repository_files(m, 'E-1', 'BioStudies', TRUE, 100)
  expect_equal(nrow(f), 2L)
  expect_equal(f$Size, c(12, 12))
  expect_match(f$DownloadUrl[1], '/Files/folder/protein%201.mtx.gz', fixed = TRUE)
  expect_equal(f$Metadata[[1]]$Description, 'Antibody counts')
})

test_that('Figshare restricted and link-only records are not direct downloads', {
  files <- list(list(id = 1, name = 'x.fcs', size = 10,
    download_url = 'https://example.org/1', computed_md5 = 'abc'))
  f <- repository_files(list(files = files, is_embargoed = TRUE), '1', 'Figshare', TRUE, 10)
  expect_equal(f$Access, 'restricted')
  expect_true(is.na(f$DownloadUrl))
  files[[1]]$is_link_only <- TRUE
  f <- repository_files(list(files = files), '1', 'Figshare', TRUE, 10)
  expect_equal(f$Access, 'external_reference')
})

test_that('BioStudies resolves files stored under another owning study', {
  local_mocked_bindings(repository_request = function(url, params = list(), ...) {
    if (endsWith(url, '/info')) return(list(httpLink = 'http://example.org/owner'))
    list(items = list(list(path = 'shared.fcs', file_owner = 'S-OWNER', Size = 10)),
      pagination = list(offset = 0L, total = 1L))
  })
  f <- repository_files(list(info = list(httpLink = 'https://example.org/parent')),
    'S-PARENT', 'BioStudies', TRUE, 100)
  expect_equal(f$DownloadUrl, 'https://example.org/owner/Files/shared.fcs')
  expect_equal(f$RecordId, 'S-PARENT')
})

test_that('OSF traversal includes children and folders without cycles', {
  rel <- function(url) list(links = list(related = list(href = url)))
  child <- list(id = 'child', relationships = list(files = rel('child/providers'),
    children = rel('children')))
  root <- list(id = 'root', relationships = list(files = rel('providers'), children = rel('children')))
  file <- list(id = 'f1', attributes = list(kind = 'file', name = 'data.fcs', size = 12),
    links = list(download = 'https://example.org/data.fcs'))
  local_mocked_bindings(osf_collection = function(url, ...) switch(url,
    providers = list(list(id = 'osfstorage', relationships = list(files = rel('folder')))),
    folder = list(list(attributes = list(kind = 'folder', name = 'nested'),
      relationships = list(files = rel('data')))),
    data = list(file), children = list(child), 'child/providers' = list()))
  f <- repository_files(list(node = root), 'root', 'OSF', TRUE, 100)
  expect_equal(f$Name, 'data.fcs')
  expect_equal(f$Path, 'root/osfstorage/nested/data.fcs')
  expect_error(repository_files(list(node = root), 'root', 'OSF', TRUE, 1), 'max_nodes')
  expect_equal(nrow(repository_files(list(node = root), 'root', 'OSF', FALSE, 100)), 0L)
})

test_that('download guards protect existing files, size budgets and path collisions', {
  dest <- tempfile()
  dir.create(dest)
  withr::defer(unlink(dest, recursive = TRUE))
  f <- manifest_row('Figshare', '1', '2', 'data.fcs', size = 3,
    url = 'https://example.org/file', checksum = '900150983cd24fb0d6963f7d28e17f72', checksum_type = 'md5')
  path <- file.path(dest, 'Figshare', '1', '2', 'data.fcs')
  dir.create(dirname(path), recursive = TRUE)
  writeBin(charToRaw('abc'), path)
  x <- download_files(f, dest)
  expect_equal(x$DownloadStatus, 'existing')
  expect_equal(readBin(path, 'raw', 3), charToRaw('abc'))
  expect_error(download_files(f, dest, max_bytes = 2), 'exceed max_bytes')
  expect_error(download_files(bind_rows(f, f), dest), 'colliding')
  f$Checksum <- 'incorrect'
  expect_error(download_files(f, dest), 'Checksum mismatch')
  f$Access <- 'restricted'
  expect_match(download_files(f, dest)$DownloadStatus, 'skipped')
  expect_equal(safe_file_component('../../escape'), '.._.._escape')
})

test_that('empty manifests and missing size limits behave predictably', {
  expect_equal(nrow(download_files(file_manifest(), tempdir())), 0L)
  f <- manifest_row('OSF', '1', '2', 'x', url = 'https://example.org/x')
  expect_error(download_files(f, tempdir(), max_bytes = 100), 'unknown sizes')
})

test_that('downloads validate bytes before replacing an existing file', {
  dest <- tempfile()
  dir.create(dest)
  withr::defer(unlink(dest, recursive = TRUE))
  f <- manifest_row('OSF', '1', '2', 'data.fcs', size = 3,
    url = 'https://example.org/data', checksum = '900150983cd24fb0d6963f7d28e17f72',
    checksum_type = 'md5')
  body <- 'abc'
  local_mocked_bindings(perform_file_download = function(url, path) {
    writeBin(charToRaw(body), path)
    httr2::response(headers = list('content-type' = 'application/octet-stream'))
  })
  x <- download_files(f, dest)
  expect_equal(x$DownloadStatus, 'downloaded')
  body <- 'bad'
  expect_error(download_files(f, dest, overwrite = TRUE), 'Checksum mismatch')
  expect_equal(readBin(x$LocalPath, 'raw', 3), charToRaw('abc'))
  expect_length(list.files(dirname(x$LocalPath), all.files = TRUE, pattern = '^\\.pds-'), 0L)
})

test_that('login HTML is rejected even when it arrives with HTTP 200', {
  local_mocked_bindings(perform_file_download = function(url, path) {
    writeLines('<html>Sign in</html>', path)
    httr2::response(headers = list('content-type' = 'text/html'))
  })
  f <- manifest_row('OSF', '1', '2', 'data.fcs', url = 'https://example.org/data')
  dest <- tempfile()
  withr::defer(unlink(dest, recursive = TRUE))
  expect_error(download_files(f, dest), 'received HTML')
})
