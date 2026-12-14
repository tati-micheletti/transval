#' Settings stamp of a results folder.
#'
#' A pipeline that skips every model whose result file already exists does not know WHICH settings made that file. A stamp (settingsStamp.rds) in every folder that holds results
#' records the effective settings of the run; a later run with other settings stops instead of silently mixing old and new results. A stamp holds
#' any named settings (training parameters, data version, model formula, ...), so the check does not depend on the kind of model.
#' @param settings a named list of the settings that decide what a result means (numbers, strings, vectors, nested lists)
#' @return the settings sorted by name, with the attribute `hash` (md5 of the serialised settings)
#' @export
settingsStamp <- function(settings) {
  if (!is.list(settings) || is.null(names(settings)) || any(!nzchar(names(settings)))) stop("settingsStamp: `settings` must be a fully named list")
  s <- settings[order(names(settings))]
  attr(s, "hash") <- .settingsHash(s)
  s
}

# md5 of the serialised settings (base R only; the file route avoids a dependency on digest)
.settingsHash <- function(s) {
  attr(s, "hash") <- NULL
  f <- tempfile(); on.exit(unlink(f), add = TRUE)
  con <- file(f, "wb"); serialize(s, con, version = 2); close(con)
  unname(tools::md5sum(f))
}

#' Names of the settings that differ between two stamps (character(0) when they agree).
#'
#' Numbers are compared with a tolerance and attributes (the hash) are ignored, so integer and double storage of the same number agree.
#' @param a,b stamps from settingsStamp()
#' @export
stampDifferences <- function(a, b) {
  a$hash <- NULL; b$hash <- NULL
  k <- union(names(a), names(b))
  k[!vapply(k, function(n) isTRUE(all.equal(a[[n]], b[[n]], check.attributes = FALSE)), logical(1))]
}

#' Check (and, the first time, write) the settings stamp of a results folder.
#'
#' @param dir folder of the results; created if missing.
#' @param stamp settingsStamp() of the current run.
#' @param resultPattern regular expression of the result files that would be reused (to recognise results of an unstamped, older run).
#' @param adopt TRUE stamps existing unstamped results with the current settings (an explicit decision of the user); the default is TRUE only when the environment variable TRANSVAL_ADOPT_STAMP is "1".
#' @param writeIfMissing FALSE for read-only stages (analysis): then a missing stamp is reported and nothing is written.
#' @return "match", "written", "adopted" or "missing" (read-only stage, no stamp); stops when the stamp differs or when unstamped results exist and `adopt` is FALSE.
#' @export
checkSettingsStamp <- function(dir, stamp, resultPattern, adopt = identical(Sys.getenv("TRANSVAL_ADOPT_STAMP"), "1"), writeIfMissing = TRUE) {
  f <- file.path(dir, "settingsStamp.rds")
  if (file.exists(f)) {
    old <- readRDS(f); d <- stampDifferences(old, stamp)
    if (length(d)) stop("The results in ", dir, " were made with other settings than this run (differs in: ", paste(d, collapse = ", "), "; ",
                        paste(sprintf("%s: stamped %s, this run %s", d, vapply(d, function(n) .fmtSetting(old[[n]]), ""), vapply(d, function(n) .fmtSetting(stamp[[n]]), "")), collapse = "; "),
                        "). Move the old results aside (e.g. rename the folder with a suffix) or use the settings of the stamp; they must not be mixed.", call. = FALSE)
    return("match")
  }
  have <- dir.exists(dir) && length(list.files(dir, pattern = resultPattern)) > 0L
  if (have && !adopt) {
    if (!writeIfMissing) return("missing")
    stop("Results exist in ", dir, " but there is no settingsStamp.rds, so the settings that made them are unknown. Move them aside, or set TRANSVAL_ADOPT_STAMP=1 to declare that they were made with the settings of this run.", call. = FALSE)
  }
  if (!writeIfMissing) return("missing")
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  tmp <- tempfile(pattern = ".stamp_", tmpdir = dir); saveRDS(stamp, tmp)            # written under another name and renamed: array tasks start together and must never read a half-written stamp
  if (!isTRUE(file.rename(tmp, f))) { unlink(tmp); if (file.exists(f)) return(checkSettingsStamp(dir, stamp, resultPattern, adopt, writeIfMissing)); stop("could not write ", f) }
  if (have) "adopted" else "written"
}

.fmtSetting <- function(x) if (is.null(x)) "(absent)" else paste(utils::capture.output(cat(format(x), sep = " ")), collapse = " ")

#' Check that a stamp stored in ANOTHER folder agrees with the current one.
#'
#' A ranking (or any intermediate product) that later models depend on must come from a run with the same settings as
#' the models that use it.
#' @param dir folder of the intermediate product (it holds settingsStamp.rds)
#' @param stamp settingsStamp() of the current run
#' @param what description used in the messages (for example "covariate ranking")
#' @param adopt accept a folder without a stamp (default only when TRANSVAL_ADOPT_STAMP is "1")
#' @return "match" or "adopted-unchecked"; stops otherwise
#' @export
checkLinkedStamp <- function(dir, stamp, what = "intermediate result", adopt = identical(Sys.getenv("TRANSVAL_ADOPT_STAMP"), "1")) {
  f <- file.path(dir, "settingsStamp.rds")
  if (!file.exists(f)) {
    if (adopt) return("adopted-unchecked")
    stop("The ", what, " in ", dir, " has no settingsStamp.rds, so the settings that made it are unknown. Make it again, or set TRANSVAL_ADOPT_STAMP=1 to accept it.", call. = FALSE)
  }
  d <- stampDifferences(readRDS(f), stamp)
  if (length(d)) stop("The ", what, " in ", dir, " was made with other settings than this run (differs in: ", paste(d, collapse = ", "), "). Make it again with the current settings.", call. = FALSE)
  "match"
}
