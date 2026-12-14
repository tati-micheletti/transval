#' RNG helpers: a pinned RNG kind, seeded draws that restore the caller's RNG state, a stable string hash and a seed registry.

`%||%` <- function(a, b) if (is.null(a)) b else a

#' Pin R's RNG algorithms so that a seed means the same thing on every machine and worker.
#' @export
pinRNG <- function() {
  suppressWarnings(RNGkind("Mersenne-Twister", "Inversion", "Rejection"))
  invisible(NULL)
}

#' Evaluate `expr` with a pinned RNG kind and `seed`, then restore the caller's RNG state.
#' @export
withSeed <- function(seed, expr) {
  hadSeed <- exists(".Random.seed", envir = globalenv(), inherits = FALSE)
  oldSeed <- if (hadSeed) get(".Random.seed", envir = globalenv()) else NULL
  oldKind <- RNGkind()
  on.exit({
    suppressWarnings(RNGkind(oldKind[1], oldKind[2], oldKind[3]))
    if (hadSeed) assign(".Random.seed", oldSeed, envir = globalenv())
    else if (exists(".Random.seed", envir = globalenv(), inherits = FALSE))
      rm(".Random.seed", envir = globalenv())
  }, add = TRUE)
  pinRNG()
  set.seed(seed)
  force(expr)
}

#' Deterministic string -> integer seed in [1, 2147483646] (no dependency, same everywhere).
#' @export
stringSeed <- function(x) {
  codes <- utf8ToInt(enc2utf8(as.character(x)))
  h <- 5381
  for (cc in codes) h <- (h * 33 + cc) %% 2147483647
  # The builders add small integers to a split seed (largest offset .SEED_MAX_OFFSET = 50). A hash above 2147483647 - 50 would overflow to NA in `seed + 50L`.
  #   Hashes up to 2147483597 are returned UNCHANGED; the top 49 values of the range are folded onto 1..49 (probability about 2e-8 per string).
  if (h > .SEED_LIMIT) h <- h - .SEED_LIMIT
  as.integer(max(1, h))
}
.SEED_MAX_OFFSET <- 50L      # largest integer a split builder adds to a seed (seed + 50L in the grouped regimes)
.SEED_LIMIT <- 2147483647 - .SEED_MAX_OFFSET

#' Append rows to the seed registry (one line per seed used anywhere in the pipeline).
#' @export
registerSeeds <- function(registryPath, stage, name, seed, purpose) {
  if (is.null(registryPath)) return(invisible(NULL))
  rows <- data.table::data.table(stage = stage, name = name, seed = as.numeric(seed),
                                 purpose = purpose, time = format(Sys.time(), "%Y-%m-%d %H:%M:%S"))
  dir.create(dirname(registryPath), recursive = TRUE, showWarnings = FALSE)
  data.table::fwrite(rows, registryPath, append = file.exists(registryPath))
  invisible(rows)
}
