#!/bin/bash

##########################################################################
###                                                                    ###
### VibReport - System Dependencies Installer (Ubuntu/Debian)          ###
###                                                                    ###
### Run this BEFORE running tools/install_R_dependencies.R           	       ###
###                                                                    ###
### Usage in terminal:                                                 ###
###   chmod +x tools/install_system_dependencies.sh                          ###
###   sudo ./tools/install_system_dependencies.sh                            ###
###                                                                    ###
### What this does:                                                    ###
### Several R packages used by VibReport (like sf, leaflet, ape,       ###
### ggiraph, heatmaply etc.) need to compile C/C++/Fortran code        ###
### during installation. That compilation will fail unless the         ###
### underlying system libraries are present on your machine.           ###
### This script installs all of those system libraries in one go,      ###
### and also makes sure you have a recent enough version of R.         ###
###                                                                    ###
### NOTE: This script is for Ubuntu/Debian-based Linux distributions.  ###
### If you're on macOS, use Homebrew instead (see comments at bottom). ###
### If you're on Windows, install Rtools from:                         ###
###   https://cran.r-project.org/bin/windows/Rtools/                   ###
###                                                                    ###
##########################################################################

# root.
if [ "$EUID" -ne 0 ]; then
  echo "Please run this script with sudo:"
  echo "  sudo ./tools/install_system_dependencies.sh"
  exit 1
fi

echo ""
echo "============================================================"
echo "  VibReport - Installing System Dependencies"
echo "  This requires an internet connection and sudo privileges."
echo "============================================================"
echo ""

# check R version.

echo ">> Step 1: Checking R version..."
apt-get install -y -qq software-properties-common dirmngr wget > /dev/null 2>&1


UBUNTU_CODENAME=$(lsb_release -cs 2>/dev/null || echo "noble")


if ! grep -q "cloud.r-project.org" /etc/apt/sources.list.d/*.list 2>/dev/null && \
   ! grep -q "cloud.r-project.org" /etc/apt/sources.list 2>/dev/null; then
  echo "   Adding the official CRAN repository for the latest R..."
  wget -qO- https://cloud.r-project.org/bin/linux/ubuntu/marutter_pubkey.asc | \
    gpg --dearmor -o /usr/share/keyrings/cran-archive-keyring.gpg
  echo "deb [signed-by=/usr/share/keyrings/cran-archive-keyring.gpg] https://cloud.r-project.org/bin/linux/ubuntu ${UBUNTU_CODENAME}-cran40/" \
    > /etc/apt/sources.list.d/cran.list
else
  echo "   CRAN repository already configured."
fi

# refresh package lists.
echo ">> Updating package lists..."
apt-get update -qq

# install / upgrade R.
echo "   Installing/upgrading R..."
apt-get install -y r-base r-base-dev

R_VERSION=$(R --version 2>/dev/null | head -1 | grep -oP '(\d+\.\d+\.\d+)')
echo "   R version: ${R_VERSION}"


# install system libraries.

echo ""
echo ">> Step 2: Installing system libraries..."
echo "   (these are needed for compiling R packages from source)"
echo ""

apt-get install -y \
  libcurl4-openssl-dev \
  libssl-dev \
  libuv1-dev \
  libxml2-dev \
  liblapack-dev \
  libblas-dev \
  gfortran \
  libfontconfig1-dev \
  libfreetype6-dev \
  libcairo2-dev \
  libharfbuzz-dev \
  libfribidi-dev \
  libgdal-dev \
  libgeos-dev \
  libproj-dev \
  libudunits2-dev \
  cmake \
  libabsl-dev \
  libpng-dev \
  pkg-config \
  librsvg2-dev \
  libmagick++-dev \
  cargo


# verify...

echo ""
echo ">> Step 3: Verifying installations..."

all_good=true

for lib in libcurl4-openssl-dev libssl-dev libxml2-dev gfortran libcairo2-dev \
           libgdal-dev libudunits2-dev librsvg2-dev libmagick++-dev cargo r-base-dev; do
  if dpkg -s "$lib" >/dev/null 2>&1; then
    echo "   [OK] $lib"
  else
    echo "   [MISSING] $lib - you may need to install this manually"
    all_good=false
  fi
done

echo ""
if [ "$all_good" = true ]; then
  echo "============================================================"
  echo "  All system dependencies installed successfully."
  echo "  R version: ${R_VERSION}"
  echo ""
  echo "  Next step: open R or RStudio and run"
  echo "    source(\"tools/install_R_dependencies.R\")"
  echo "  to install the R packages."
  echo "============================================================"
else
  echo "============================================================"
  echo "  Some dependencies may not have installed correctly."
  echo "  Check the output above for errors, fix them, and re-run."
  echo "============================================================"
fi

echo ""

# done...
##########################################################################
###                                                                    ###
### macOS users (Homebrew) - run these in your terminal instead:       ###
###                                                                    ###
###   brew install gdal geos proj udunits cairo harfbuzz fribidi       ###
###   brew install libpng freetype fontconfig openssl cmake abseil     ###
###   brew install pkg-config librsvg imagemagick rust                 ###
###                                                                    ###
##########################################################################
