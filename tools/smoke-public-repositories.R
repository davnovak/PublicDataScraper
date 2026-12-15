# Optional live verification. Install the current package first, then run:
# Rscript tools/smoke-public-repositories.R /tmp/pds-smoke
# Makes public API requests and downloads about 10 MB of selected files.
suppressPackageStartupMessages(library(PublicDataScraper))
args <- commandArgs(trailingOnly = TRUE)
dest <- if (length(args)) args[1] else tempfile('pds-smoke-')

for (db in c('OSF', 'Figshare', 'ArrayExpress')) {
  query <- if (db == 'ArrayExpress') 'accession:E-MTAB-11549' else 'title:cytometry'
  hits <- search_records(query, db, max_records = 2L)
  stopifnot(nrow(hits) > 0L, all(hits$QueryMatch %in% TRUE))
}

osf <- list_files('m3kqa', 'OSF')
osf <- osf[grepl('\\.fcs$', osf$Name, ignore.case = TRUE) & osf$Access == 'public', ]
stopifnot(nrow(osf) > 0L)
osf <- osf[which.min(osf$Size), ]

bio <- list_files('E-MTAB-11549', 'ArrayExpress')
selected_names <- c('YS_CITEseq_protein_matrix.mtx.gz',
  'YS_CITEseq_protein_features.tsv.gz', 'YS_CITEseq_protein_barcodes.tsv.gz',
  'E-MTAB-11549.sdrf.txt')
bio <- bio[bio$Name %in% selected_names, ]
stopifnot(nrow(bio) == length(selected_names))

fig <- list_files('35315458', 'Figshare')
stopifnot(nrow(fig) > 0L)
selected <- dplyr::bind_rows(osf, bio, fig)
downloaded <- download_files(selected, dest, max_bytes = 20000000)
stopifnot(all(downloaded$DownloadStatus %in% c('downloaded', 'existing')))
fcs <- downloaded$LocalPath[downloaded$Database == 'OSF'][1]
stopifnot(startsWith(readChar(fcs, nchars = 6L, useBytes = TRUE), 'FCS'))

metadata <- get_metadata('E-MTAB-11549', 'ArrayExpress')
stopifnot(metadata$study$accno == 'E-MTAB-11549')
print(downloaded[, c('Database', 'Name', 'Size', 'DownloadStatus')])
cat('Live verification passed. Files are in ', normalizePath(dest), '\n', sep = '')
