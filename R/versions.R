# Versions of the external classifiers (MalReBay, asterTES) and update check.

.classifier_repos <- c(MalReBay = "SwissTPH/MalReBay", asterTES = "EPPIcenter/asterTES", dcifer = "EPPIcenter/dcifer")

#' Installed versions of MalReBay, asterTES and dcifer
#'
#' Version number and, for packages installed from GitHub, the commit (SHA)
#' recorded by remotes/pak.
#' @export
classifier_versions <- function() {
  do.call(rbind, lapply(names(.classifier_repos), function(p) {
    if (!requireNamespace(p, quietly = TRUE)) {
      return(data.frame(package = p, installed = FALSE, version = NA_character_, commit = NA_character_,
                        installed_date = NA_character_, stringsAsFactors = FALSE))
    }
    d <- utils::packageDescription(p)
    data.frame(package = p, installed = TRUE, version = as.character(utils::packageVersion(p)),
               commit = if (!is.null(d$RemoteSha)) d$RemoteSha else NA_character_,
               installed_date = as.character(as.Date(file.info(system.file(package = p))$mtime)), stringsAsFactors = FALSE)
  }))
}

#' Check whether newer versions of MalReBay, asterTES and dcifer are on GitHub
#'
#' Compares the installed commit with the latest commit of the default
#' branch. Fails silently (NA) without internet access.
#' @return classifier_versions() plus latest_commit, latest_date, update_available
#' @export
check_classifier_updates <- function(timeout = 5) {
  v <- classifier_versions()
  old <- options(timeout = timeout); on.exit(options(old))
  latest <- lapply(v$package, function(p) {
    tryCatch({
      x <- jsonlite::fromJSON(paste0("https://api.github.com/repos/", .classifier_repos[[p]], "/commits/HEAD"))
      c(sha = x$sha, date = substr(x$commit$committer$date, 1, 10))
    }, error = function(e) c(sha = NA_character_, date = NA_character_), warning = function(w) c(sha = NA_character_, date = NA_character_))
  })
  v$latest_commit <- vapply(latest, `[[`, "", "sha")
  v$latest_date <- vapply(latest, `[[`, "", "date")
  # compare commits when known; otherwise (installed from source) compare dates
  v$update_available <- v$installed & !is.na(v$latest_commit) &
    ifelse(!is.na(v$commit), v$commit != v$latest_commit,
           !is.na(v$latest_date) & !is.na(v$installed_date) & as.Date(v$latest_date) > as.Date(v$installed_date))
  v
}
