file_types <- function(names) {
  names <- names[!is.na(names)]
  extensions <- str_extract(tolower(names), '\\.[^. /]+(?:\\.(?:gz|bz2|xz|zip))?$')
  collapse_chr(unique(c(extensions, str_extract(extensions, '\\.[^.]+$'))))
}

file_manifest <- function() {
  tibble(Database = character(), RecordId = character(), FileId = character(),
    Name = character(), Path = character(), Size = double(),
    DownloadUrl = character(), Access = character(),
    Checksum = character(), ChecksumType = character(),
    Metadata = list())
}

manifest_row <- function(database, id, file_id, name, path = name,
  size = NA_real_, url = NA_character_, access = 'public',
  checksum = NA_character_, checksum_type = NA_character_, metadata = list()) {
  tibble(Database = database, RecordId = id, FileId = as.character(file_id),
    Name = chr1(name), Path = chr1(path), Size = as.numeric(size),
    DownloadUrl = chr1(url), Access = access, Checksum = chr1(checksum),
    ChecksumType = chr1(checksum_type), Metadata = list(metadata))
}

biostudies_files <- function(study) {
  out <- list()
  walk <- function(x, section = NULL) {
    if (!is.list(x)) return(invisible(NULL))
    if (!is.null(x$path)) {
      x$section <- section
      out[[length(out) + 1L]] <<- x
      return(invisible(NULL))
    }
    if (!is.null(x$type)) section <- x$accno %||% x$type
    if (is.null(names(x))) for (n in x) walk(n, section)
    for (key in intersect(c('section', 'subsections', 'files'), names(x))) {
      walk(x[[key]], section)
    }
  }
  walk(study)
  out
}

biostudies_file_index <- function(id) {
  url <- paste0('https://www.ebi.ac.uk/biostudies/api/v1/studies/', id, '/files')
  offset <- 0L
  files <- list()
  repeat {
    page <- repository_request(url, list(offset = offset, limit = 1000L))
    items <- page$items %||% list()
    files <- c(files, items)
    pagination <- page$pagination
    if (is.null(pagination$total)) stop('BioStudies omitted file pagination totals', call. = FALSE)
    if (offset + length(items) >= pagination$total) break
    if (!length(items) || pagination$offset != offset) {
      stop('BioStudies file pagination made no progress', call. = FALSE)
    }
    offset <- offset + length(items)
  }
  files
}

url_path <- function(path) {
  paste(vapply(strsplit(path, '/', fixed = TRUE)[[1]],
    URLencode, character(1), reserved = TRUE), collapse = '/')
}

repository_files <- function(metadata, id, database, recursive, max_nodes) {
  if (database == 'Figshare') {
    restricted <- isTRUE(metadata$is_embargoed) || isTRUE(metadata$download_disabled) ||
      isTRUE(metadata$is_confidential)
    rows <- map(metadata$files %||% list(), function(f) {
      access <- if (restricted) 'restricted' else if (isTRUE(f$is_link_only)) {
        'external_reference'
      } else 'public'
      manifest_row(database, id, f$id, f$name, size = f$size %||% NA_real_,
        url = if (restricted) NA_character_ else f$download_url,
        access = access, checksum = f$computed_md5 %||% f$supplied_md5,
        checksum_type = 'md5', metadata = f)
    })
    return(bind_rows(file_manifest(), list_rbind(rows)))
  }
  if (database %in% c('BioStudies', 'ArrayExpress')) {
    storage_base <- function(info) {
      base <- chr1(info$httpLink)
      if (is.na(base)) base <- chr1(info$ftpLink)
      sub('^(ftp|http)://', 'https://', base)
    }
    # The paginated index includes files held in external PageTab file lists.
    files <- biostudies_file_index(id)
    owners <- unique(map_chr(files, function(f) chr1(f$file_owner %||% id)))
    bases <- setNames(map_chr(owners, function(owner) {
      info <- if (owner == id) metadata$info else repository_request(paste0(
        'https://www.ebi.ac.uk/biostudies/api/v1/studies/',
        repository_id(owner, 'BioStudies'), '/info'))
      storage_base(info)
    }), owners)
    rows <- map(files, function(f) {
      path <- f$path
      base <- bases[[chr1(f$file_owner %||% id)]]
      external <- grepl('^[a-zA-Z]+://', path)
      directory <- isTRUE(f$isDirectory) || identical(f$isDirectory, 'true') ||
        identical(f$type, 'directory')
      url <- if (external) path else if (is.na(base)) NA_character_ else {
        paste0(sub('/+$', '', base), '/Files/', url_path(path))
      }
      manifest_row(database, id, path, basename(path), path,
        size = f$Size %||% f$size %||% NA_real_, url = url,
        access = if (external) 'external_reference' else if (directory) 'directory' else
          if (is.na(url)) 'unresolved' else 'public',
        checksum = f$md5 %||% NA_character_, checksum_type = 'md5', metadata = f)
    })
    return(bind_rows(file_manifest(), list_rbind(rows)))
  }
  rows <- list()
  visited <- character()
  visit <- function(url) {
    if (url %in% visited) return(FALSE)
    if (length(visited) >= max_nodes) {
      stop('OSF file traversal exceeds max_nodes; increase max_nodes', call. = FALSE)
    }
    visited <<- c(visited, url)
    TRUE
  }
  walk_files <- function(url, prefix) {
    if (!visit(url)) return(invisible(NULL))
    items <- osf_collection(url, max_records = max_nodes)
    for (f in items) {
      a <- f$attributes
      if (identical(a$kind, 'folder')) {
        if (recursive) walk_files(related_url(f, 'files'), paste0(prefix, a$name, '/'))
      } else {
        url <- f$links$download
        hashes <- a$extra$hashes %||% list()
        algorithm <- intersect(c('sha256', 'sha512', 'md5'), names(hashes))
        algorithm <- if (length(algorithm)) algorithm[1] else NA_character_
        rows[[length(rows) + 1L]] <<- manifest_row(database, id, f$id,
          a$name, paste0(prefix, a$name), size = a$size %||% NA_real_,
          url = url, access = if (is.null(url)) 'unresolved' else 'public',
          checksum = if (is.na(algorithm)) NA_character_ else hashes[[algorithm]],
          checksum_type = algorithm, metadata = f)
      }
    }
  }
  walk_node <- function(node) {
    if (!visit(paste0('node:', node$id))) return(invisible(NULL))
    providers <- osf_collection(related_url(node, 'files'), max_records = max_nodes)
    for (provider in providers) {
      walk_files(related_url(provider, 'files'), paste0(node$id, '/', provider$id, '/'))
    }
    if (recursive) {
      children_url <- related_url(node, 'children')
      if (!is.null(children_url)) {
        for (child in osf_collection(children_url, max_records = max_nodes)) walk_node(child)
      }
    }
  }
  walk_node(metadata$node)
  bind_rows(file_manifest(), list_rbind(rows)) %>% distinct(FileId, .keep_all = TRUE)
}

#' List downloadable files and their native annotations
#'
#' @inheritParams get_metadata
#' @param recursive For OSF, traverse child components and folders. FALSE
#'   lists only files at the root of each storage provider on the selected node.
#' @param max_nodes Maximum number of OSF traversal resources, to bound requests.
#' @return A tibble with Database, RecordId, FileId, Name, Path, Size (bytes),
#'   DownloadUrl, Access, Checksum, ChecksumType and a native Metadata list column.
#'   Access distinguishes public files, restricted files, unresolved files and
#'   external references. External study links (e.g. ENA accessions) remain in
#'   get_metadata(); they are not misrepresented as downloadable data files.
#' @export
list_files <- function(id, database = repository_databases(), recursive = TRUE,
  max_nodes = 10000L) {
  database <- match.arg(database)
  id <- repository_id(id, database)
  max_nodes <- repository_limit(max_nodes)
  repository_files(get_metadata(id, database), id, database, recursive, max_nodes)
}

safe_file_component <- function(x) {
  x <- gsub('[^[:alnum:]._-]', '_', x)
  if (is.na(x) || !nzchar(x) || x %in% c('.', '..')) 'file' else x
}

perform_file_download <- function(url, path) {
  request(url) %>% req_user_agent('PublicDataScraper') %>%
    req_timeout(3600) %>% req_retry(max_tries = 3) %>%
    req_options(maxredirs = 10L, redir_protocols = 2L) %>%
    req_perform(path = path)
}

#' Download selected files from a file manifest
#'
#' @param files A tibble returned by list_files(), optionally filtered to
#'   selected data or metadata files. External references are not downloaded.
#' @param destdir Destination directory. Files are grouped by database,
#'   record ID and file ID to prevent collisions and path traversal.
#' @param overwrite Replace existing files. By default existing files are
#'   checked, then reused; unverified existing files cause an error.
#' @param verify Verify supplied checksums and byte sizes when available.
#' @param max_bytes Maximum total declared download size. Unknown sizes are
#'   rejected when this limit is finite. This is a manifest-based guard, not
#'   a streaming transfer quota.
#' @return The manifest with LocalPath and DownloadStatus columns. Downloads
#'   use temporary files and are published only after validation succeeds.
#' @export
download_files <- function(files, destdir = '.', overwrite = FALSE,
  verify = TRUE, max_bytes = Inf) {
  required <- setdiff(names(file_manifest()), 'Metadata')
  if (!is.data.frame(files) || !all(required %in% names(files))) {
    stop('files must be a manifest returned by list_files()', call. = FALSE)
  }
  if (length(max_bytes) != 1L || is.na(max_bytes) || max_bytes < 0) {
    stop('max_bytes must be one non-negative number', call. = FALSE)
  }
  public <- files$Access == 'public' & !is.na(files$DownloadUrl)
  if (anyNA(public)) stop('File access status must not be missing', call. = FALSE)
  if (is.finite(max_bytes) &&
      (anyNA(files$Size[public]) || sum(files$Size[public]) > max_bytes)) {
    stop('Selected files exceed max_bytes or have unknown sizes', call. = FALSE)
  }
  dir.create(destdir, recursive = TRUE, showWarnings = FALSE)
  destdir <- normalizePath(destdir, mustWork = TRUE)
  result <- files
  result$LocalPath <- rep(NA_character_, nrow(files))
  result$DownloadStatus <- rep('skipped: not a public direct download', nrow(files))
  destinations <- vapply(seq_len(nrow(files)), function(i) {
    parts <- vapply(as.list(files[i, c('Database', 'RecordId', 'FileId', 'Name')]),
      safe_file_component, character(1))
    do.call(file.path, as.list(c(destdir, parts)))
  }, character(1))
  if (anyDuplicated(destinations[public])) {
    stop('Selected manifest contains duplicate or colliding destination paths', call. = FALSE)
  }
  validate <- function(path, f) {
    if (!verify) return(invisible(NULL))
    if (!is.na(f$Size) && file.info(path)$size != f$Size) {
      stop('Byte size mismatch for ', f$Name, call. = FALSE)
    }
    if (!is.na(f$Checksum) && nzchar(f$Checksum)) {
      if (is.na(f$ChecksumType) || !f$ChecksumType %in% c('md5', 'sha256', 'sha512')) {
        stop('Unsupported checksum algorithm for ', f$Name, call. = FALSE)
      }
      actual <- digest::digest(file = path, algo = f$ChecksumType, serialize = FALSE)
      if (!identical(tolower(actual), tolower(f$Checksum))) {
        stop('Checksum mismatch for ', f$Name, call. = FALSE)
      }
    }
    invisible(NULL)
  }
  for (i in which(public)) {
    f <- files[i, ]
    if (!grepl('^https://', f$DownloadUrl)) {
      stop('Public downloads require an HTTPS URL: ', f$Name, call. = FALSE)
    }
    target <- destinations[i]
    dir.create(dirname(target), recursive = TRUE, showWarnings = FALSE)
    if (file.exists(target) && !overwrite) {
      if (!verify || (is.na(f$Size) && is.na(f$Checksum))) {
        stop('Cannot verify existing file; use overwrite=TRUE: ', target, call. = FALSE)
      }
      validate(target, f)
      status <- 'existing'
    } else {
      temp <- tempfile('.pds-', tmpdir = dirname(target))
      tryCatch({
        response <- perform_file_download(f$DownloadUrl, temp)
        type <- resp_header(response, 'content-type') %||% ''
        if (grepl('text/html', type, ignore.case = TRUE) &&
            !grepl('\\.html?$', f$Name, ignore.case = TRUE)) {
          stop('Expected a file but received HTML for ', f$Name, call. = FALSE)
        }
        validate(temp, f)
        if (!file.rename(temp, target)) stop('Could not publish download: ', target)
      }, finally = unlink(temp))
      status <- 'downloaded'
    }
    result$LocalPath[i] <- target
    result$DownloadStatus[i] <- status
  }
  result
}
