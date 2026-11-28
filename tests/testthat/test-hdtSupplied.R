# Regression: supplying `hdt` from outside must not break the landscape recompilation.
# hdt.list only exists when the module reads the HDT pickles itself; the recompilation must use sim$hdt.
# Structural test (the recompilation is a closure inside .inputObjects, so it cannot be called alone):
# `hdt.list` may only be used inside the `if (!suppliedElsewhere("hdt", sim))` block that creates it.
moduleFile <- if (file.exists("spades_ws3_dataInit.R")) "spades_ws3_dataInit.R" else
  testthat::test_path("..", "..", "spades_ws3_dataInit.R")

test_that("hdt.list is not used outside the block that creates it", {
  exprs <- parse(moduleFile)
  io <- NULL
  for (e in exprs)
    if (is.call(e) && identical(e[[1]], as.name("<-")) && identical(as.character(e[[2]]), ".inputObjects")) io <- e[[3]]
  expect_false(is.null(io))
  usesHdtList <- function(x) {
    if (is.name(x)) return(identical(as.character(x), "hdt.list"))
    if (is.call(x)) return(any(vapply(as.list(x), usesHdtList, logical(1))))
    FALSE
  }
  isHdtGuard <- function(x) is.call(x) && identical(x[[1]], as.name("if")) &&
    grepl("suppliedElsewhere(\"hdt\"", paste(deparse(x[[2]]), collapse = ""), fixed = TRUE)
  outside <- 0L
  walk <- function(x) {
    if (isHdtGuard(x)) return(invisible())
    if (is.name(x)) { if (identical(as.character(x), "hdt.list")) outside <<- outside + 1L; return(invisible()) }
    if (is.call(x) || is.pairlist(x)) for (i in seq_along(x)) if (!identical(x[[i]], quote(expr = ))) walk(x[[i]])
  }
  walk(io)
  expect_equal(outside, 0L)
})
