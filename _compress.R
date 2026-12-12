# After a render (`just render`): a Brotli (.br) and a gzip (.gz) copy beside every text file of the site, for a web server that serves
# precompressed files (Caddy: `file_server { precompressed br gzip }`). Copies whose original is gone are removed.
suppressPackageStartupMessages({
  library(tidyverse)
  library(brotli)
})
source("R/setup.R")

site <- Sys.getenv("QUARTO_PROJECT_OUTPUT_DIR", "_site")
text_files <- list.files(
  site,
  "\\.(html|css|js|json|svg|xml|txt)$",
  recursive = TRUE,
  full.names = TRUE
)

write_gzip <- function(bytes, path) {
  con <- gzfile(path, "wb", compression = 9)
  writeBin(bytes, con)
  close(con)
}

# Only files new or changed since their copies were written: a site of every school has about 125,000 text files, and Brotli's best
# setting is slow, so recompressing all of them after every render would take hours.
stale <- keep(text_files, \(path) {
  copy <- str_c(path, ".br")
  !file.exists(copy) ||
    file.mtime(copy) < file.mtime(path) ||
    !file.exists(str_c(path, ".gz"))
})
# each copy is written beside its final name and renamed, so a stopped run leaves no truncated copy that looks current
walk(stale, \(path) {
  bytes <- readBin(path, "raw", file.size(path))
  write_gzip(bytes, str_c(path, ".gz.tmp"))
  writeBin(brotli_compress(bytes, quality = 11), str_c(path, ".br.tmp"))
  file.rename(str_c(path, c(".gz.tmp", ".br.tmp")), str_c(path, c(".gz", ".br")))
})

orphans <- list.files(
  site,
  "\\.(br|gz)$",
  recursive = TRUE,
  full.names = TRUE
) |>
  keep(\(path) !file.exists(str_remove(path, "\\.(br|gz)$")))
unlink(orphans)
