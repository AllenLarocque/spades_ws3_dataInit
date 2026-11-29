# Regression: supplying `hdt` from outside (sim$hdt) must work for the landscape recompilation.
# Previously .inputObjects used `hdt.list`, which only exists when the module reads the HDT pickles itself.
moduleFile <- if (file.exists("spades_ws3_dataInit.R")) "spades_ws3_dataInit.R" else
  testthat::test_path("..", "..", "spades_ws3_dataInit.R")
for (e in parse(moduleFile))
  if (is.call(e) && identical(e[[1]], as.name("<-")) && as.character(e[[2]]) %in% c("recompileTsa", "combineTsaRasters", "labelsToNumeric"))
    eval(e)

# tiny inventory: layer 1 = development type keys, layer 2 = age; hdt as the pickles load: key -> (fmuid, thlb, au, blockid)
.inv <- function() {
  key <- terra::rast(nrows = 1, ncols = 3, xmin = 0, xmax = 3, ymin = 0, ymax = 1, vals = c(1, 2, 3))
  c(key, terra::rast(key, vals = c(10, 20, 30)))
}
.hdt <- list(tsa41 = list(list(41, 0, 4101002, 1), list(41, 1, 4101006, 2), list(41, 1, 4101002, 3)))

test_that("recompileTsa uses the hdt it is given (supplied from outside, no hdt.list needed)", {
  r <- recompileTsa("tsa41", list(tsa41 = .inv()), .hdt)
  expect_equal(names(r), c("fmuid", "thlb", "au", "blockid", "age"))
  expect_equal(terra::values(r[["fmuid"]])[, 1], c(41, 41, 41))
  expect_equal(terra::values(labelsToNumeric(r)[["thlb"]])[, 1], c(0, 1, 1))
  expect_equal(terra::values(labelsToNumeric(r)[["au"]])[, 1], c(4101002, 4101006, 4101002))
  expect_equal(terra::values(r[["age"]])[, 1], c(10, 20, 30))
})

test_that(".inputObjects recompiles from sim$hdt, not hdt.list", {
  # the call site in .inputObjects passes sim$hdt (set in both the supplied and the read-from-pickle case)
  io <- NULL
  for (e in parse(moduleFile))
    if (is.call(e) && identical(e[[1]], as.name("<-")) && identical(as.character(e[[2]]), ".inputObjects")) io <- paste(deparse(e), collapse = " ")
  io <- gsub("[[:space:]│]+", " ", io)
  expect_match(io, "recompileTsa(nm, rs.list, sim$hdt)", fixed = TRUE)
  expect_false(grepl("recompileTsa(nm, rs.list, hdt.list)", io, fixed = TRUE))
})
