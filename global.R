#######################################################################
###                                                                 ###
### VibReport - Genomic Report Card Generator - R Shiny Application ###
###                                                                 ###
#######################################################################
#
# this is the standard 3-file Shiny layout: global.R (this file - shared setup, sourced first),
# ui.R (the interface) and server.R (the reactive logic). shiny::runApp() and RStudios
# "Run App" button both pick this up automatically, same as they would a single app.R.
#
# this application is hosted on Wellcome Sanger Institute servers and can be run by copying and pasting this link into your browser: LINK.
#
# the other way in which this application can be run is via Docker. Users can pull the Docker image and run VibReport on a local host. Instructions on how to do this are in the GitHub README.
# 
# Lastly, if you would prefer to run this app in the RStudio IDE, you will need to install all of the packages listed below and in each of the other files in the app directory. 
# you could do this manually, however this takes quite a lot of time and patience - system-level dependencies also need to be installed which can make this process taxing.
# the easiest way to do this is to run the two install scripts in the VibReport GitHub repository - tools/install_system_dependencies.sh and then tools/install_R_dependencies.R.
# HOWEVER, a caveat of this approach is the chances of dependencies clashing with current package versions already installed in your R environment.
# this method works best if you run the installation scripts in a vanilla (fresh) R environment. This minimises the chances of dependency clashes.
# one way in which you could create a vanilla R environment whilst maintaining your current R working environment is to spin up a VirtualBox Virtual Machine, install R and RStudio, clone the VibReport GitHub repository, and then run the installation scripts.
# this approach would ensure that all VibReport package dependencies do not clash with existing packages in your working R environment.
#
#
##############################
###         SETUP          ###
##############################
#
#
# load libraries:
library(shiny)
library(shinydashboard)
library(ape)
library(ggtree)
library(DT)
library(leaflet)
library(dplyr)
library(ggplot2)
library(rmarkdown)
library(shinyjs)
library(knitr)
library(here)
library(htmltools)
library(shinycssloaders)
library(shinyWidgets)
library(tinytex)
library(fresh)


# setting lualatex.
if (nchar(Sys.which("lualatex")) == 0) {
  warning("lualatex not found on PATH - PDF report generation will fail.")
} else {
  message("lualatex found at: ", Sys.which("lualatex"))
}


# source utility functions.
source("utils.R")


# the LaTeX preamble for the PDF reports. 
HEADER_TEX <- file.path("report_templates", "header.tex")


# stamped once per app start-up, for cookies banner.
APP_START_ID <- format(Sys.time(), "%Y%m%d%H%M%OS3")


# STARTUP CLEANUP OF ANY TEMP FOLDERS LEFT BY A CRASHED VIBREPORT:
VIBREPORT_TEMP_TAG <- "vibreport_app_pid"
remove_stale_vibreport_tempdirs <- function() {
  if (.Platform$OS.type == "windows") return(invisible())
  tryCatch({
    own_dir <- normalizePath(tempdir())
    candidates <- list.dirs(dirname(own_dir), recursive = FALSE)
    candidates <- candidates[grepl("^Rtmp", basename(candidates)) & normalizePath(candidates) != own_dir]
    for (dir in candidates) {
      tag <- file.path(dir, VIBREPORT_TEMP_TAG)
      if (!file.exists(tag)) next
      pid <- suppressWarnings(as.integer(readLines(tag, n = 1, warn = FALSE)))
      still_running <- !is.na(pid) && pid != Sys.getpid() && isTRUE(tools::pskill(pid, signal = 0))
      if (!still_running) {
        unlink(dir, recursive = TRUE)
        message("Removed temp folder left by a previous VibReport run: ", dir)
      }
    }
  }, error = function(e) message("Startup temp cleanup skipped: ", conditionMessage(e)))
  writeLines(as.character(Sys.getpid()), file.path(tempdir(), VIBREPORT_TEMP_TAG))
  invisible()
}
remove_stale_vibreport_tempdirs()


# a session left open with no user activity (e.g. forgotten browser tab) is closed after THIS many minutes, which deletes its temp folder... Users get a warning IDLE_WARNING_MINS beforehand.
IDLE_TIMEOUT_MINS <- 120
IDLE_WARNING_MINS <- 5


# link to the VibReport manuscript, shown in the Important Information box on start-up. Leaving as NA until the manuscript is published/preprinted.
MANUSCRIPT_URL <- NA_character_


# defining my theme for dashboard colour system.
my_theme <- create_theme(
  adminlte_color(
    light_blue = "#036A99"
  )
)


#########################
#### END OF GLOBAL.R ####
#########################