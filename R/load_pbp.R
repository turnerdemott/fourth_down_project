# Loads regular-season play-by-play, keeping a copy of each season in data/raw/.
# Missing seasons download at the same time. Stops if any season is incomplete,
# because nflreadr only warns when a download fails. Delete data/raw/ to refresh.
# cols: columns to keep, which makes loading much faster.
load_pbp_cached <- function(seasons, cols = NULL) {
  dir.create("data/raw", recursive = TRUE, showWarnings = FALSE)
  file <- function(s) sprintf("data/raw/play_by_play_%d.rds", s)
  need <- seasons[!file.exists(file(seasons))]
  if (length(need) > 0) {
    old <- options(timeout = 600); on.exit(options(old))
    url <- sprintf(paste0("https://github.com/nflverse/nflverse-data/releases/download/",
                          "pbp/play_by_play_%d.rds"), need)
    part <- paste0(file(need), ".part")   # renamed only once the file reads properly
    try(download.file(url, part, method = "libcurl", mode = "wb", quiet = TRUE))
    for (i in seq_along(need)) {
      ok <- file.exists(part[i]) && !inherits(try(readRDS(part[i]), silent = TRUE), "try-error")
      if (ok) file.rename(part[i], file(need[i])) else unlink(part[i])
    }
  }
  missing <- seasons[!file.exists(file(seasons))]
  if (length(missing) > 0) stop("Could not download: ", paste(missing, collapse = ", "),
                                ". Run the script again to retry.")
  read_one <- function(s) {
    x <- readRDS(file(s))
    x <- x[x$season_type == "REG", ]
    if (is.null(cols)) x else x[, cols]
  }
  pbp <- parallel::mclapply(seasons, read_one, mc.cores = 4)
  stopifnot(!sapply(pbp, inherits, "try-error"))
  pbp <- dplyr::bind_rows(pbp)
  stopifnot(setequal(unique(pbp$season), seasons))
  pbp
}
