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


# the LaTeX preamble for the PDF reports. there used to be a second copy of this at the app root &
# the two had drifted apart; this is the one pandoc actually uses, because rmarkdown renders w/ the
# templates own directory as the working directory, so in_header: "header.tex" resolves there.
HEADER_TEX <- file.path("report_templates", "header.tex")


# defining my theme for dashboard colour system.
my_theme <- create_theme(
  adminlte_color(
    light_blue = "#036A99"
  )
)


#########################
#### END OF GLOBAL.R ####
#########################