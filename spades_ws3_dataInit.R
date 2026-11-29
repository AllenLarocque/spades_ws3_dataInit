## Description:
# This module prepares data for input to the spades_WS3 module family.
# Currently (2025-2026) this works with a datalad repository prepared by Dr. Greg Paradis and the UBC-FRESH lab

## What it does:
# 1. It prepares a python environment for WS3
# 2. Imports datalad repo. This includes:
#         - an 'hdt table' of WS3 hashes that connect analysis units (AUs) to the landscape tifs;
#         - landscape tifs output from WS3. They have four columns: "key", "fmuid", "thlb", "au", "blockid"
# 3. Combines these to make a 'landscape' object.
# 4. If not suppliedElsewhere, uses this landscape object to create the studyArea.



defineModule(sim, list(
  name = "spades_ws3_dataInit",
  description = "This module prepares data for input to spades_ws3 module family. Currently this works with datalad repository prepared by the UBC-FRESH lab",
  keywords = c("harvesting","dataInit","WS3"),
  authors = list(
    person(given = "Ian", family = "Eddy",
           email = "ian.eddy@nrcan-rncan.gc.ca",
           role = c("aut", "cre")),
    person(given = "Allen Thomas", family = "Larocque",
           email = "allen.larocque@gmail.com",
           role = c("aut", "ctb"))
  ),
  childModules = character(0),
  version = list(spades_ws3_dataInit = "0.0.1"),
  timeframe = as.POSIXlt(c(NA, NA)),
  timeunit = "year",
  citation = list("citation.bib"),
  documentation = list("README.txt", "spades_ws3_dataInit.Rmd"),
  reqdPkgs = list("reticulate", "raster", 'dplyr', 'magrittr', 'googledrive','SpaDES.core','terra','bcdata'),
  parameters = rbind(
    defineParameter("GithubURL", "character", NA, NA, NA,'URL of default data datalad repo'),
    defineParameter("basenames", "character", NA, NA, NA,'vector of MU baseneames to load, beginning with tsa, e.g. "tsa40"'),
    defineParameter("base.year", 'numeric', 2015, NA, NA, "base year of forest inventory data"),
    defineParameter("tif.path", "character", "tif", NA, NA, "Path to TIF raster inventory files"),
    defineParameter("merge.approach", "character", "mosaic", NA, NA, "Whether to use terra:merge (default) or terra:mosaic to combine multiple input rasters"),
    defineParameter("resolveTsaOverlaps", "logical", FALSE, NA, NA,
                    paste("With several basenames: keep each stand that is listed in more than one TSA's",
                          "inventory in one TSA only. The FRESH data selected each TSA's VRI polygons by",
                          "intersection with a simplified TSA boundary, so stands near shared borders are in",
                          "both. Each such cell goes to the TSA whose (BC FADM_TSA) boundary holds its centre,",
                          "or the first-listed TSA, and is removed from the other TSA's inventory rasters in",
                          "inputPath (links into the datalad data are replaced by edited copies).",
                          "FALSE (default): inventories are used as they are.")),
    defineParameter("hdtPath", "character", "hdt", NA, NA, "Path to pickled hdt files"),
    defineParameter("hdtPrefix", "character", "hdt_", NA, NA, "HDT filename prefix"),
    defineParameter("pythonPath", "character", NA, NA, NA,
                    paste("Path to an existing Python interpreter to create the virtualenv from.",
                          "NA (default) installs Python with reticulate::install_python().")),
    defineParameter("pythonPackages", "character",
                    c("numba>=0.58", "ws3", "datalad[full]", "geopandas", "git-annex",
                      "seaborn", "folium", "debugpy", "pulp"), NA, NA,
                    paste("Python packages (pip requirement strings) to install in the virtualenv.",
                          "Pin versions (e.g. \"ws3==1.2.3\") for a reproducible environment.")),
    defineParameter("virtualenvName", "character", "r-reticulate", NA, NA,
                    "Name of the virtualenv that is created or reused, and activated with reticulate."),
    defineParameter("reinstallPython", "logical", TRUE, NA, NA,
                    paste("TRUE (default): run py_install(pythonPackages) on every simInit, even when the",
                          "virtualenv exists. FALSE: leave an existing virtualenv as it is (it is still",
                          "created when missing).")),
    defineParameter(".plotInitialTime", "numeric", NA, NA, NA, "This describes the simulation time at which the first plot event should occur"),
    defineParameter(".plotInterval", "numeric", NA, NA, NA, "This describes the simulation time interval between plot events"),
    defineParameter(".saveInitialTime", "numeric", NA, NA, NA, "This describes the simulation time at which the first save event should occur"),
    defineParameter(".saveInterval", "numeric", NA, NA, NA, "This describes the simulation time interval between save events"),
    defineParameter(".useCache", "logical", FALSE, NA, NA, "Should this entire module be run with caching activated? This is generally intended for data-type modules, where stochasticity and time are not relevant")
  ),
  inputObjects = bind_rows(
    expectsInput(objectName = "studyArea", objectClass = "SpatVector", desc = "study area in BC - made of TSAs", sourceURL = NA)
  ),
  outputObjects = bind_rows(
    createsOutput(objectName = "landscape", objectClass = "SpatRaster", desc = "landscape layers"),
    createsOutput(objectName = "hdt", objectClass = "list", desc = "stand development type hashcode decoder")
  )
))

## event types

doEvent.spades_ws3_dataInit = function(sim, eventTime, eventType) {
  switch(
    eventType,
    init = {
      sim <- Init(sim)
      sim <- scheduleEvent(sim, P(sim)$.plotInitialTime, "spades_ws3_dataInit", "plot")
      sim <- scheduleEvent(sim, P(sim)$.saveInitialTime, "spades_ws3_dataInit", "save")
    },
    plot = {},
    save = {
      sim <- Save(sim)
      sim <- scheduleEvent(sim, time(sim) + P(sim)$.saveInterval, "spades_ws3_dataInit", "save")
    },
    warning(paste("Undefined event type: '", current(sim)[1, "eventType", with = FALSE],
                  "' in module '", current(sim)[1, "moduleName", with = FALSE], "'", sep = ""))
  )
  return(invisible(sim))
}

## event functions

Init <- function(sim) {

  return(invisible(sim))
}


Save <- function(sim) {

  return(invisible(sim))
}


plotFun <- function(sim) {
  return(invisible(sim))
}


.inputObjects <- function(sim) {

  # To import the FRESH lab datalad structure we need to:
  # 1. initialize a Python environment
  # 2. Add the datalad git submodule as a SpaDES module
  # 3. Since the datalad data is found in the datalad directory, we need to create softlinks between the inputPath and the datalad data directory
  #    (so that later SpaDES modules can find them in the inputPath)
  # 4.
  ## Prepare Python Environment
  install_python_env(py_version = '3.12',
                     py_packages = P(sim)$pythonPackages,
                     venv = P(sim)$virtualenvName,
                     python = P(sim)$pythonPath,
                     reinstall = P(sim)$reinstallPython)

  ## Prepare demo defaults:
  git_submodule_add_in_SpaDES_module(GithubURL=P(sim)$GithubURL,
                                     module.path=modulePath(sim)[1],
                                     current.module.name=currentModule(sim))

  # Load demo default data via datalad:
  #datalad<-import("datalad.api")           # load datalad module into reticulate
  #this.module.path<-modulePath(sim)[grep(currentModule(sim), lapply(modulePath(sim), list.files))] # This is just modulePath, but adapted to be safe for multiple modulePaths. It just picks the directory that the current module is in
  #browser()
  #datalad.dir<-file.path(this.module.path,currentModule(sim),"cccandies_demo_input")   # The directory to put the datalad files
  #datalad$get(path = datalad.dir, recursive = TRUE)   # use reticulate to get the datalad files

  # Load demo default data via datalad:
  datalad <- import("datalad.api")           # load datalad module into reticulate
  Dataset <- datalad$Dataset                 # Get Dataset class
  this.module.path <- modulePath(sim)[grep(currentModule(sim), lapply(modulePath(sim), list.files))]
  datalad.dir <- file.path(this.module.path, currentModule(sim), "cccandies_demo_input")

  # Check if dataset is already installed, if not install it
  if (!dir.exists(datalad.dir) || !file.exists(file.path(datalad.dir, ".datalad"))) {
    message("Installing datalad dataset from ", P(sim)$GithubURL)
    # Install the dataset from the GitHub URL
    invisible(datalad$install(path = datalad.dir, source = P(sim)$GithubURL))
  } else {
    message("Datalad dataset already exists at ", datalad.dir)
  }
  # Create Dataset instance from existing directory
  ds <- Dataset(datalad.dir)
  # Get the files (install() alone only fetches the git tree, not the annexed content)
  invisible(ds$get(recursive = TRUE))


  # Create softlinks between inputPath(sim) and the datalad directory:
  create_link_tree(
    source_dir=datalad.dir,
    target_dir=inputPath(sim)
  )


  ## Import the datalad input files prepared by the UBC-FRESH lab to work with SpaDES:
  ## This section imports ws3 landscape themes from the hdt tables and ages from inventory_init.tif and combines them into a single 'landscape' raster.

  # Import the hdt tables if they are not suppliedElsewhere
  # The hdt tables are pickled Header Dictionary Triples (HDT) tables from the FRESH lab datalad pipeline
  # This recombiles the HDT files into an R list
  # The HDT tables define the WS3 THEMES assigned to each development type
  # Each element is a Development Type reference number, and the subelements are: fmuid (TSA number), THLB (0 or 1), AU, blockid
  # See: https://github.com/UBC-FRESH/cccandies_demo_input and https://github.com/UBC-FRESH/wbi_ria_yield
  if (!SpaDES.core::suppliedElsewhere("hdt", sim)) {
    py <- import_builtins()
    pickle <- import("pickle")

    hdt.list <- lapply(P(sim)$basenames, function(bn) {
      path <- file.path(inputPath(sim), P(sim)$hdtPath, paste0(P(sim)$hdtPrefix, bn, ".pkl"))
      if (!file.exists(path)) stop("HDT file missing: ", path)
      pickle$load(py$open(path, "rb"))
    })
    names(hdt.list) <- P(sim)$basenames
    sim$hdt <- hdt.list
  }

  # Convert the datalad tifs and inventory to 'landscape' object:
  # There is one inventory raster per 'basename' (generally TSA). We combine these into a single raster.
  # These define our 'landscape' raster.
  if (!SpaDES.core::suppliedElsewhere("landscape", sim)) {

    # Stands listed in more than one TSA: keep each in one TSA only (see parameter resolveTsaOverlaps)
    if (isTRUE(P(sim)$resolveTsaOverlaps) && length(P(sim)$basenames) > 1) {
      bnd <- terra::vect(tsaBoundaryFile(asPath(getOption("reproducible.destinationPath", dataPath(sim)), 1)))
      bnd$charTSA <- paste0("tsa", bnd$TSA_NUMBER)
      nDropped <- resolveTsaOverlaps(file.path(inputPath(sim), P(sim)$tif.path), P(sim)$basenames, bnd)
      message(currentModule(sim), ": cells removed from a TSA because another TSA holds them: ",
              paste(names(nDropped), nDropped, sep = " ", collapse = ", "))
    }

    # Where are the inventory .tifs?
    # Build full paths to all inventory rasters
    tif_files <- file.path(inputPath(sim), P(sim)$tif.path, P(sim)$basenames, "inventory_init.tif")

    # Compile into a list:
    rs.list <- lapply(tif_files, function(f) {
      r <- terra::rast(f)
      r <- terra::deepcopy(r)  # ensures a memory copy, not linked to disk
      r
    })
    names(rs.list) <- P(sim)$basenames  # Rename the list members their respective TSA names

    # recompile rasters: match each inventory raster in rs.list by name with its hdt table (recompileTsa()),
    # then combine them into a single SpatRaster


    # Use function 'recompileTsa' to recompile each TSA raster set:
    rs.list <- lapply(names(rs.list), function(nm) recompileTsa(nm, rs.list, sim$hdt))

    # If more than one basename (or TSA), connect them together
    # if (length(rs.list) > 1) {
    #   #r_merged <- do.call(terra::mosaic, c(rs.list, fun = "mean"))  # Merge by using `mosaic`, which is slower but handles overlapping cells
    #   r_merged <- do.call(terra::merge, rs.list)                     # merge by using `merge`, which is faster but may break with overlapping cells
    #   sim$landscape <- r_merged
    # } else {
    #   # If only one TSA — just stack its layers
    #   sim$landscape <- rs.list[[1]]
    # }

    # One TSA: its stack as is. Several: category labels as numbers, then mosaic/merge
    # (combineTsaRasters(); combining the categorical layers directly mixed up the TSAs' categories)
    sim$landscape <- combineTsaRasters(rs.list, P(sim)$merge.approach)

    # Assign standard layer names
    names(sim$landscape) <- c("fmuid", "thlb", "au", "blockid", "age")

  }



  ## Get the studyArea if we don't already have it. Defaults to BC Timber Supply Areas from bcdata
  # Make a message if it is suppliedElsewhere:
  if (SpaDES.core::suppliedElsewhere("studyArea", sim)) {
    message("studyArea supplied elsewhere, skipping creation.")
  }
  # Set dPath directory
  dPath <- asPath(getOption("reproducible.destinationPath", dataPath(sim)), 1)
  message(currentModule(sim), ": using dataPath '", dPath, "'.")

  #Use bcdata package to get the TSA boundary map
  if (!SpaDES.core::suppliedElsewhere("studyArea", sim)) {
    message("studyArea not supplied elsewhere; creating")
    tsa_id <- "8daa29da-d7f4-401c-83ae-d962e3a28980"  # Timber Supply Areas map

    # Define where the local copy should be saved
    local_gpkg <- file.path(dPath, "tsa_bcdata.gpkg")

    # 1. Download from BC Data Catalogue using bcdata
    if (!file.exists(local_gpkg)) {
      message("Downloading TSA polygons from BC Data Catalogue ...")
      # The catalogue record (tsa_id) no longer lists a WFS resource that bcdata can download
      # ("There are no resources that bcdata can download from this record"); query the
      # layer it describes by name instead.
      tsa_sf <- bcdata::bcdc_query_geodata("WHSE_ADMIN_BOUNDARIES.FADM_TSA_SV") |> bcdata::collect()
      sf::st_write(tsa_sf, local_gpkg, delete_dsn = TRUE)
    }

    # 2. Use prepInputs for reprojection, masking, and caching
    tsas <- reproducible::prepInputs(
      targetFile = local_gpkg,
      destinationPath = dPath,
      fun = "terra::vect",
      projectTo = sim$landscape,   # ensure CRS match
      cachePath = dPath
    )

    # 3. Filter and aggregate to create studyArea
    tsas$charTSA <- paste0("tsa", tsas$TSA_NUMBER)                   # Extract vector of TSA number and append 'tsa' such that it matches the 'basenames'
    tsas <- tsas[tsas$charTSA %in% unlist(P(sim)$basenames), ]
    tsas$foo <- 1                                                    # Dummy variable
    tsas <- terra::aggregate(tsas, by = tsas$foo, fun = mean)        # Aggregate into a single polygon. Take the mean

    sim$studyArea <- tsas
  }

  if (!suppliedElsewhere("rasterToMatch", sim)) {
    sim$rasterToMatch <- terra::rast(sim$landscape[[1]])
    sim$rasterToMatch[] <- 1  # give it an attribute, otherwise mask won't work
    sim$rasterToMatch <- terra::mask(sim$rasterToMatch, sim$studyArea)
  }

  return(invisible(sim))
}

#####################
# Functions:

#' Recompile one TSA inventory raster into the landscape layers (fmuid, thlb, au, blockid, age).
#' Matches the raster named `name` in `rsList` with the HDT table `hdtList[[name]]`.
recompileTsa <- function(name, rsList, hdtList) {
  mu.id <- as.integer(sub("^[A-Za-z]+", "", name))
  rs <-rsList[[name]]

  df <- as.data.frame(lapply(data.frame(do.call(rbind, hdtList[[name]])), unlist))
  df$key <- as.numeric(rownames(df))
  df[, 1] <- mu.id
  df <- df[, c(5, 1, 2, 3, 4)]
  colnames(df) <- c("key", "fmuid", "thlb", "au", "blockid")

  # Make sure key and raster cell values are both integers
  df$key <- as.integer(round(df$key))
  rs[[1]] <- round(rs[[1]])

  # Apply terra::subst() one column at a time
  r.fmuid   <- terra::subst(rs[[1]], df$key, df$fmuid)
  r.thlb    <- terra::subst(rs[[1]], df$key, df$thlb)
  r.au      <- terra::subst(rs[[1]], df$key, df$au)
  r.blockid <- terra::subst(rs[[1]], df$key, df$blockid)

  # Fix 'age' (force in memory)
  r.age <- rs[[2]]
  terra::values(r.age) <- terra::values(rs[[2]])

  # Fill in muid
  r.muid <- r.fmuid
  r.muid[!is.na(r.thlb)] <- mu.id

  # Combine all layers into one SpatRaster
  rb <- c(r.fmuid, r.thlb, r.au, r.blockid, r.age)
  names(rb) <- c("fmuid", "thlb", "au", "blockid", "age")

  return(rb)
}

## Combining several TSA (basename) inventories into one landscape:
# recompileTsa() builds thlb and au with terra::subst() from the HDT's character values, which makes
# them categorical, each TSA with its own category table. terra::mosaic()/merge() combine the
# category *indices*: mosaic(fun = "mean") averaged them, and merge() keeps the first raster's table
# for all, so other TSAs' thlb and au were wrong. Convert the labels to numbers first.

#' Layers of a SpatRaster with categorical layers replaced by their (numeric) labels.
labelsToNumeric <- function(r) {
  out <- lapply(seq_len(terra::nlyr(r)), function(i) {
    x <- r[[i]]
    if (!terra::is.factor(x)) return(x)
    lv <- terra::cats(x)[[1]]
    lab <- suppressWarnings(as.numeric(as.character(lv[[terra::activeCat(x) + 1]])))
    y <- terra::rast(x)                                  # same grid, no values, not categorical
    terra::values(y) <- lab[match(terra::values(x)[, 1], lv[[1]])]   # index -> label
    y
  })
  out <- terra::rast(out)
  names(out) <- names(r)
  out
}

#' Number of cells that are forest (non-NA age, last layer) in more than one TSA's inventory.
tsaOverlapCount <- function(rsList) {
  if (length(rsList) < 2) return(0L)
  n <- 0L
  for (i in seq_len(length(rsList) - 1)) for (j in (i + 1):length(rsList)) {
    e <- terra::intersect(terra::ext(rsList[[i]]), terra::ext(rsList[[j]]))
    if (is.null(e)) next
    a <- terra::crop(rsList[[i]][[terra::nlyr(rsList[[i]])]], e)
    b <- terra::crop(rsList[[j]][[terra::nlyr(rsList[[j]])]], e)
    if (!terra::compareGeom(a, b, stopOnError = FALSE)) b <- terra::resample(b, a, method = "near")
    n <- n + as.integer(sum(!is.na(terra::values(a)[, 1]) & !is.na(terra::values(b)[, 1])))
  }
  n
}

#' One landscape from the TSAs' stacks (fmuid, thlb, au, blockid, age). A single TSA is returned as
#' is; several are combined with terra::mosaic(fun = "mean") or terra::merge() after their
#' categorical layers are converted to labels. Cells in more than one TSA's inventory are reported:
#' mosaic averages them, merge keeps the first TSA's values.
combineTsaRasters <- function(rsList, approach = "mosaic") {
  if (length(rsList) == 1) return(rsList[[1]])
  nOver <- tsaOverlapCount(rsList)
  if (nOver > 0)
    warning(nOver, " cell(s) are forest in more than one TSA inventory (stands listed in both TSAs); ",
            if (approach == "mosaic") "mosaic averages their values." else "merge keeps the first TSA's values.",
            call. = FALSE)
  rsList <- lapply(rsList, labelsToNumeric)
  out <- if (approach == "mosaic") do.call(terra::mosaic, c(unname(rsList), fun = "mean"))
         else do.call(terra::merge, unname(rsList))
  names(out) <- names(rsList[[1]])
  out
}

## "Install Python Environment" function:
# This installs pyton of a given version, installs packages, and creates a virtual environment.
# With reinstall = FALSE an existing virtualenv is left untouched (no py_install()).
install_python_env <- function(py_version, py_packages, venv, python = NA, reinstall = TRUE) {
  usePython <- !is.null(python) && !is.na(python)
  if (!usePython) reticulate::install_python(version = py_version)

  if (reticulate::virtualenv_exists(venv)) {
    if (isTRUE(reinstall)) {
      # Legacy default env: call exactly as before. Custom env: install into it explicitly.
      if (identical(venv, "r-reticulate")) reticulate::py_install(py_packages)
      else reticulate::py_install(py_packages, envname = venv)
    }
  } else if (usePython) {
    reticulate::virtualenv_create(venv, python = python, packages = py_packages)
  } else {
    reticulate::virtualenv_create(venv, packages = py_packages)
  }
  reticulate::use_virtualenv(venv)
}

## 'Add Git Submodule to a SpaDES Module' function:
# This pulls a github module and installs it as a github submodule of your SpaDES module
git_submodule_add_in_SpaDES_module <- function(module.path, current.module.name,GithubURL) {

  # Move into the module directory
  module.path.currentmodule<-module.path[grep(current.module.name, lapply(module.path, list.files))]
  install.path = file.path(module.path.currentmodule,current.module.name)

  origDir <- getwd()
  setwd(install.path)
  on.exit(setwd(origDir))

  # Normalize relative path
  submodule_path <- normalizePath(install.path, mustWork = FALSE)

  # Check if already in submodule list
  existing <- tryCatch(
    basename(gert::git_submodule_list()$path),
    error = function(err) character(0) # if no submodules exist yet
  )

  already_there <- dir.exists(submodule_path) ||
    basename(submodule_path) %in% existing

  if (already_there) {
    message("Submodule already exists at ", submodule_path, ". Skipping add.")
  } else {
    message("Adding submodule from ", GithubURL, " into ", submodule_path)
    gert::git_submodule_add(url = GithubURL, path = submodule_path)
  }
}


## 'Create Link Tree' function:
# This creates symlinks between source_dir and target_dir:
create_link_tree <- function(source_dir, target_dir) {
  # Normalize paths for consistency
  source_dir <- normalizePath(source_dir, mustWork = TRUE)
  target_dir <- normalizePath(target_dir, mustWork = TRUE)

  # List all files in source directory recursively (exclude directories)
  files <- list.files(source_dir, recursive = TRUE, full.names = TRUE, include.dirs = FALSE)

  # Compute relative paths (portable across OS)
  rel_paths <- substring(files, nchar(source_dir) + 2)

  # Ensure all needed directories exist in target
  rel_dirs <- unique(dirname(rel_paths))
  lapply(file.path(target_dir, rel_dirs), dir.create, recursive = TRUE, showWarnings = FALSE)

  # Create symlinks
  for (i in seq_along(files)) {
    target_path <- file.path(target_dir, rel_paths[i])
    if (!file.exists(target_path)) {
      ok <- file.symlink(from = files[i], to = target_path)
      if (!ok) warning("Failed to create symlink: ", target_path)
    } else {
      message("Symlink already exists: ", target_path)
    }
  }

  message("Symlink tree created from ", source_dir, " -> ", target_dir)
}



## Stands listed in more than one TSA (parameter resolveTsaOverlaps):

#' Local copy of the BC Timber Supply Area boundaries (FADM_TSA), downloaded with bcdata if missing.
#' The same file as the studyArea code uses (tsa_bcdata.gpkg in dPath).
tsaBoundaryFile <- function(dPath) {
  local_gpkg <- file.path(dPath, "tsa_bcdata.gpkg")
  if (!file.exists(local_gpkg)) {
    message("Downloading TSA polygons from BC Data Catalogue ...")
    tsa_sf <- bcdata::bcdc_query_geodata("WHSE_ADMIN_BOUNDARIES.FADM_TSA_SV") |> bcdata::collect()
    sf::st_write(tsa_sf, local_gpkg, delete_dsn = TRUE)
  }
  local_gpkg
}

#' For each TSA, the cells (of its own inventory raster) to remove because another TSA keeps them.
#'
#' A cell is shared when it has a value (band 1) in two TSAs' inventories. It stays with the TSA
#' whose boundary (`boundaries$charTSA`) contains the cell centre; if neither or both do, with the
#' TSA listed first.
#' @param rasters Named list (basenames, in order) of inventory SpatRasters.
#' @param boundaries SpatVector of TSA polygons with a charTSA column (e.g. "tsa41").
#' @return Named list of integer cell numbers per basename.
tsaOverlapDrops <- function(rasters, boundaries) {
  bn <- names(rasters)
  drops <- stats::setNames(rep(list(integer(0)), length(bn)), bn)
  if (length(bn) < 2) return(drops)
  boundaries <- terra::project(boundaries, terra::crs(rasters[[1]]))
  for (i in seq_len(length(bn) - 1)) for (j in (i + 1):length(bn)) {
    e <- terra::intersect(terra::ext(rasters[[i]]), terra::ext(rasters[[j]]))
    if (is.null(e)) next
    a <- terra::crop(rasters[[i]][[1]], e)
    b <- terra::crop(rasters[[j]][[1]], e)
    if (!terra::compareGeom(a, b, stopOnError = FALSE)) b <- terra::resample(b, a, method = "near")
    both <- which(!is.na(terra::values(a)[, 1]) & !is.na(terra::values(b)[, 1]))
    if (!length(both)) next
    xy <- terra::xyFromCell(a, both)
    pts <- terra::vect(xy, crs = terra::crs(a))
    inside <- function(name) {
      poly <- boundaries[boundaries$charTSA == name]
      if (!nrow(poly)) return(rep(FALSE, length(both)))
      rowSums(terra::relate(pts, poly, "intersects")) > 0
    }
    inI <- inside(bn[i]); inJ <- inside(bn[j])
    toJ <- inJ & !inI                                   # otherwise the first-listed TSA keeps it
    drops[[bn[i]]] <- c(drops[[bn[i]]], terra::cellFromXY(rasters[[i]], xy[toJ, , drop = FALSE]))
    drops[[bn[j]]] <- c(drops[[bn[j]]], terra::cellFromXY(rasters[[j]], xy[!toJ, , drop = FALSE]))
  }
  lapply(drops, function(d) sort(unique(as.integer(d))))
}

#' Set cells to NA in every band of an inventory raster, writing a real file in place of the path.
#' A path that is a link (e.g. into the datalad data) is replaced by an edited copy; its target is
#' never written.
dropInventoryCells <- function(file, cells) {
  r <- terra::rast(file)
  v <- terra::values(r)
  v[cells, ] <- NA
  out <- terra::rast(r)
  terra::values(out) <- v
  names(out) <- names(r)
  tmp <- tempfile(tmpdir = dirname(file), fileext = ".tif")
  terra::writeRaster(out, tmp, datatype = terra::datatype(r)[1])
  unlink(file)                                          # removes a link, not its target
  file.rename(tmp, file)
  invisible(file)
}

#' Remove shared cells from the TSAs that do not keep them, in every inventory_*.tif of the TSA.
#' @param tifDir Folder with one sub-folder per basename holding inventory_init.tif (and possibly
#'   inventory_<year>.tif from earlier runs, which get the same edit).
#' @return Named integer: cells removed per basename.
resolveTsaOverlaps <- function(tifDir, basenames, boundaries) {
  bn <- unlist(basenames)
  rasters <- stats::setNames(lapply(bn, function(b) terra::rast(file.path(tifDir, b, "inventory_init.tif"))), bn)
  drops <- tsaOverlapDrops(rasters, boundaries)
  for (b in bn) if (length(drops[[b]])) {
    for (f in list.files(file.path(tifDir, b), pattern = "^inventory_.*\\.tif$", full.names = TRUE))
      dropInventoryCells(f, drops[[b]])
  }
  vapply(drops, length, integer(1))
}
