##########################################################################
###                                                                    ###
### VibReport - R Dependency Installer                                 ###
###                                                                    ###
### HOW TO RUN: In RStudio, open this file and either:                 ###
###   (a) Click "Source" (top-right of the editor pane), or            ###
###   (b) Select all (Ctrl+A / Cmd+A) then click "Run"                 ###
###                                                                    ###
### This will install every R package needed across global.R, ui.R,    ###
### server.R, utils.R, and all four report templates, all in one go.   ###
###                                                                    ###
### PREREQUISITE: Run tools/install_system_dependencies.sh in your terminal  ###
### first to install the system-level C/C++ libraries that some R      ###
### packages need for compilation.                                     ###
###                                                                    ###
##########################################################################

local({
  cat("
============================================================
  VibReport Dependency Installer
  This will install all packages required to run VibReport.
  Sit back - this may take a while on a fresh system.
============================================================
\n")


  cat(">> Step 1: Making sure BiocManager is available...\n")
  if (!requireNamespace("BiocManager", quietly = TRUE)) {
    install.packages("BiocManager")
  }



  cat(">> Step 2: Installing CRAN packages...\n")
  cran_packages <- c(
    "shiny",
    "shinydashboard",
    "ape",
    "DT",
    "leaflet",
    "dplyr",
    "ggplot2",
    "rmarkdown",
    "shinyjs",
    "knitr",
    "here",
    "htmltools",
    "shinycssloaders",
    "shinyWidgets",
    "tinytex",
    "fresh",
    "tidyr",
    "glue",
    "purrr",
    "heatmaply",
    "lubridate",
    "readr",
    "tidyverse",
    "pheatmap",
    "plotly",
    "prettymapr",
    "janitor",
    "ggiraph",
    "geosphere",
    "RColorBrewer",
    "htmlwidgets",
    "tibble",
    "stringr",
    "ggforce",
    "maps",
    "sf",
    "rnaturalearth",
    "rnaturalearthdata",
    "cowplot",
    "ggrepel",
    "scatterpie",
    "ggspatial",
    "patchwork",
    "scales",
    "rosm",
    "raster",
    "terra",
    "ggnewscale"
  )

  # figure out which ones are already installed so we dont waste time reinstalling them.
  already_installed <- rownames(installed.packages())
  cran_to_install <- cran_packages[!cran_packages %in% already_installed]

  if (length(cran_to_install) > 0) {
    cat(paste0("   Installing ", length(cran_to_install), " CRAN packages: ",
               paste(cran_to_install, collapse = ", "), "\n"))
    install.packages(cran_to_install, dependencies = TRUE)
  } else {
    cat("   All CRAN packages are already installed. Nice.\n")
  }



  cat(">> Step 3: Installing Bioconductor packages...\n")
  bioc_packages <- c(
    "ggtree",
    "treeio",
    "ggtreeExtra"
  )

  already_installed <- rownames(installed.packages())
  bioc_to_install <- bioc_packages[!bioc_packages %in% already_installed]

  if (length(bioc_to_install) > 0) {
    cat(paste0("   Installing ", length(bioc_to_install), " Bioconductor packages: ",
               paste(bioc_to_install, collapse = ", "), "\n"))
    BiocManager::install(bioc_to_install, update = FALSE, ask = FALSE)
  } else {
    cat("   All Bioconductor packages are already installed.\n")
  }



  cat(">> Step 4: Setting up TinyTeX for PDF report generation...\n")

  if (!requireNamespace("tinytex", quietly = TRUE)) {
    install.packages("tinytex")
  }

  if (!tinytex::is_tinytex()) {
    cat("   Installing TinyTeX distribution (this is a one-time ~50MB download)...\n")
    tinytex::install_tinytex()
  } else {
    cat("   TinyTeX is already installed.\n")
  }

  cat("   Making sure the required LaTeX packages are present...\n")

  cat("   Setting CTAN mirror to automatic selection...\n")
  tryCatch({
    tlmgr_bin <- file.path(tinytex::tinytex_root(), "bin",
                           list.files(file.path(tinytex::tinytex_root(), "bin"))[1],
                           "tlmgr")
    system2(tlmgr_bin, c("option", "repository",
            "https://mirror.ctan.org/systems/texlive/tlnet"),
            stdout = FALSE, stderr = FALSE)
    tinytex::tlmgr_update()
  }, error = function(e) {
    cat("   Note: couldn't switch mirror automatically, continuing with default.\n")
  })

  latex_packages <- c(
    "textpos",
    "caption",       
    "adjustbox",
    "wrapfig",
    "tcolorbox",
    "emoji",
    "enumitem",
    "fancyhdr",
    "titlesec",
    "float",
    "luatex85",
    "ctablestack",
    "environ",
    "trimspaces",
    "collectbox"
  )
  tryCatch({
    tinytex::tlmgr_install(latex_packages)
  }, error = function(e) {
    cat("   WARNING: Could not install some LaTeX packages.\n")
    cat("   The PDF reports (level 3 & executive) may fail on first render.\n")
    cat("   You can try manually in R:  tinytex::tlmgr_install('textpos')\n")
    cat("   Or if mirrors are the issue:  tinytex::tlmgr_update()\n")
  })



  cat("\n>> Step 5: Verifying installations...\n")

  all_packages <- c(cran_packages, bioc_packages)
  failed <- c()

  for (pkg in all_packages) {
    if (!requireNamespace(pkg, quietly = TRUE)) {
      failed <- c(failed, pkg)
    }
  }

  if (length(failed) == 0) {
    cat("
============================================================
  SUCCESS! All packages installed and verified.
  You're ready to run VibReport.

  To launch: open ui.R or server.R in RStudio and click 'Run App',
  or run shiny::runApp() from the VibReport directory.
============================================================
\n")
  } else {
    cat(paste0("
============================================================
  ALMOST THERE - these packages failed to install:
  ", paste(failed, collapse = ", "), "

  This usually means a system library is missing.
  Check the error messages above and install the
  corresponding system dependency, then re-run this script.

  Common fixes (Ubuntu/Debian):
    - sf/leaflet issues:  sudo apt-get install libgdal-dev libgeos-dev libproj-dev libudunits2-dev cmake libabsl-dev
    - ggiraph issues:     sudo apt-get install libcairo2-dev libfontconfig1-dev libfreetype6-dev
    - ape issues:         sudo apt-get install liblapack-dev libblas-dev gfortran
    - xml2 issues:        sudo apt-get install libxml2-dev
    - curl issues:        sudo apt-get install libcurl4-openssl-dev
============================================================
\n"))
  }

})
