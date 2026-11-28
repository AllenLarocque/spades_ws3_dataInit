# Tests for the Python environment parameters (pythonPackages, virtualenvName, reinstallPython)
# and the `reinstall` argument of install_python_env(). reticulate is mocked; nothing is installed.
#   testthat::test_file("tests/testthat/test-pythonParams.R")

moduleFile <- if (file.exists("spades_ws3_dataInit.R")) "spades_ws3_dataInit.R" else
  testthat::test_path("..", "..", "spades_ws3_dataInit.R")
exprs <- parse(moduleFile)

# install_python_env() from the module file
isFun <- vapply(exprs, function(e) is.call(e) && identical(e[[1]], as.name("<-")) &&
                  identical(e[[2]], as.name("install_python_env")), logical(1))
eval(exprs[[which(isFun)]])

# Defaults of all defineParameter() calls in the module metadata, by name
findParams <- function(e) {
  if (!is.call(e)) return(list())
  here <- if (identical(e[[1]], as.name("defineParameter"))) list(e) else list()
  c(here, unlist(lapply(as.list(e), findParams), recursive = FALSE))
}
paramCalls <- unlist(lapply(as.list(exprs), findParams), recursive = FALSE)
P <- lapply(paramCalls, function(cl) eval(cl, envir = list(defineParameter = function(name, class, default, ...) default)))
names(P) <- vapply(paramCalls, function(cl) as.character(cl[[2]]), "")

test_that("Python parameters default to the previously hard-coded values", {
  expect_identical(P$pythonPackages,
                   c("numba>=0.58", "ws3", "datalad[full]", "geopandas", "git-annex",
                     "seaborn", "folium", "debugpy", "pulp"))
  expect_identical(P$virtualenvName, "r-reticulate")
  expect_identical(P$reinstallPython, TRUE)
})

test_that("reinstall = FALSE skips py_install() for an existing virtualenv", {
  calls <- new.env()
  testthat::local_mocked_bindings(
    install_python = function(...) "/built/python",
    virtualenv_exists = function(...) TRUE,
    virtualenv_create = function(...) { calls$virtualenv_create <- list(...); invisible() },
    py_install = function(...) { calls$py_install <- list(...); invisible() },
    use_virtualenv = function(...) { calls$use_virtualenv <- list(...); invisible() },
    .package = "reticulate"
  )
  install_python_env("3.12", "ws3", "r-reticulate", reinstall = FALSE)
  expect_null(calls$py_install)
  expect_null(calls$virtualenv_create)
  expect_equal(calls$use_virtualenv, list("r-reticulate"))
  install_python_env("3.12", "ws3", "r-reticulate")  # default reinstall = TRUE
  expect_equal(calls$py_install, list("ws3", envname = "r-reticulate"))
})

test_that("py_install() targets the selected custom virtualenv", {
  calls <- new.env()
  testthat::local_mocked_bindings(
    install_python = function(...) "/built/python",
    virtualenv_exists = function(...) TRUE,
    py_install = function(...) { calls$py_install <- list(...); invisible() },
    use_virtualenv = function(...) invisible(),
    .package = "reticulate"
  )
  install_python_env("3.12", c("ws3", "pulp"), "r-cccandies", reinstall = TRUE)
  expect_equal(calls$py_install, list(c("ws3", "pulp"), envname = "r-cccandies"))
})
