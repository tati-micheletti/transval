test_that("the shipped toy data set has the documented structure", {
  expect_equal(dim(transvalToy), c(720L, 8L))
  expect_named(transvalToy, c("unit", "year", "x", "y", "x1", "x2", "x3", "count"))
  expect_equal(length(unique(transvalToy$unit)), 60L); expect_equal(sort(unique(transvalToy$year)), 2001:2012)
  expect_false(anyNA(transvalToy)); expect_false(anyDuplicated(transvalToy[, c("unit", "year")]) > 0)
  expect_true(all(table(transvalToy$unit) == 12L))                       # complete panel
  expect_true(all(transvalToy$count >= 0 & transvalToy$count == round(transvalToy$count)))
  expect_lt(as.numeric(object.size(transvalToy)), 1e5)                        # small enough to ship
  # one unit has one position in every year
  expect_true(all(tapply(transvalToy$x, transvalToy$unit, function(v) length(unique(v))) == 1L))
})

test_that("withSeed is reproducible and leaves the caller's RNG state untouched", {
  set.seed(1); before <- .Random.seed; kind <- RNGkind()
  a <- withSeed(42L, sample(100, 5)); b <- withSeed(42L, sample(100, 5)); d <- withSeed(43L, sample(100, 5))
  expect_identical(a, b); expect_false(identical(a, d))
  expect_identical(.Random.seed, before); expect_identical(RNGkind(), kind)
  # same stream as a plain pinned set.seed
  pinRNG(); set.seed(42L); expect_identical(a, sample(100, 5))
  # works when the caller has no seed yet
  if (exists(".Random.seed", envir = globalenv())) rm(".Random.seed", envir = globalenv())
  expect_identical(withSeed(7L, runif(1)), withSeed(7L, runif(1)))
  expect_false(exists(".Random.seed", envir = globalenv(), inherits = FALSE))
})

test_that("stringSeed is deterministic, in range and discriminating", {
  expect_identical(stringSeed("spatialBlocks"), stringSeed("spatialBlocks"))
  expect_false(identical(stringSeed("s2005_e2010_T2011"), stringSeed("s2005_e2010_T2012")))
  s <- vapply(sprintf("split%03d", 1:500), stringSeed, integer(1))
  expect_true(all(s >= 1L & s <= 2147483646L)); expect_equal(anyDuplicated(s), 0L)
  expect_identical(stringSeed(""), 5381L)                                  # empty string: the hash start value (djb2)
})

test_that("registerSeeds appends lines and does nothing without a path", {
  expect_null(registerSeeds(NULL, "a", "b", 1, "c"))
  f <- file.path(tempfile("reg"), "seeds.csv")
  registerSeeds(f, "design", "blocks", 11, "fold assignment"); registerSeeds(f, "splits", "s1", 12, "split seed")
  r <- data.table::fread(f)
  expect_equal(nrow(r), 2L); expect_equal(r$seed, c(11, 12)); expect_equal(r$stage, c("design", "splits"))
})

test_that("buildCaseIndex builds one row per case and refuses malformed tables", {
  tab <- data.table::as.data.table(transvalToy); idx <- buildCaseIndex(tab)
  expect_equal(nrow(idx), 720L); expect_equal(idx$row, 1:720); expect_named(idx, c("row", "unit", "year", "x", "y"))
  expect_type(idx$unit, "character"); expect_type(idx$year, "integer")
  # other column names
  t2 <- data.table::copy(tab); data.table::setnames(t2, c("unit", "year"), c("unit", "yr"))
  expect_identical(buildCaseIndex(t2, unitCol = "unit", yearCol = "yr")$unit, idx$unit)
  expect_error(buildCaseIndex(t2), "missing columns")
  expect_error(buildCaseIndex(rbind(tab, tab[1])), "twice in the same year")
  t3 <- data.table::copy(tab); t3$x[5] <- NA
  expect_error(buildCaseIndex(t3), "NA in unit, year or coordinates")
})

test_that("assignBlocks and blockZone behave as spatial blocks with a buffer", {
  idx <- toyIdx(); sp <- toySpatial(idx)
  expect_equal(length(sp$key), nrow(idx)); expect_equal(length(unique(sp$key)), 16L)           # 200 km / 50 km = 4 x 4 blocks
  expect_true(all(sp$blockFold %in% 1:4))
  expect_identical(assignBlocks(idx, 50, 10, 4L, seed = 1L)$blockFold, sp$blockFold)           # deterministic
  expect_false(identical(assignBlocks(idx, 50, 10, 4L, seed = 2L)$blockFold, sp$blockFold))
  blk <- sp$key[1]
  sp0 <- sp; sp0$bufferKm <- 0
  inside <- blockZone(idx, blk, sp0)
  expect_true(all(sp$key[inside] == blk)); expect_true(all(inside[sp$key == blk]))             # buffer 0: exactly the block
  withBuffer <- blockZone(idx, blk, sp)
  expect_true(all(withBuffer[inside])); expect_gt(sum(withBuffer), sum(inside))               # the buffer only adds cases
  expect_false(any(blockZone(idx, character(0), sp)))                                         # no block, no zone
})

test_that("the toy data load with data() like in established packages, and via transval::transvalToy", {
  expect_true(is.data.frame(transval::transvalToy))
  skip_if_not("transval" %in% rownames(utils::installed.packages()), "package not installed (tests run with load_all)")
  e <- new.env()
  expect_identical(utils::data("transvalToy", package = "transval", envir = e), "transvalToy")
  expect_true(is.data.frame(e$transvalToy)); expect_identical(e$transvalToy, transval::transvalToy)
  expect_true("transvalToy" %in% utils::data(package = "transval")$results[, "Item"])
})

test_that("the package carries the citation request: citation() works and names the author", {
  skip_if_not("transval" %in% rownames(utils::installed.packages()), "package not installed (tests run with load_all)")
  ct <- utils::citation("transval")
  expect_s3_class(ct, "bibentry"); txt <- paste(format(ct), collapse = " "); expect_match(txt, "Micheletti"); expect_match(txt, "transval")
})
