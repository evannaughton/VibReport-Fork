<p align="center">
  <img src="docs/VibReport_logo.png" alt="VibReport Logo" width="600"/>
</p>

<p align="center">
  <a href="https://posit.co/"><img src="https://img.shields.io/badge/language-R-blue.svg" alt="R Badge"/></a>
  <a href="https://opensource.org/licenses/MIT"><img src="https://img.shields.io/badge/license-MIT-blue.svg" alt="License: MIT"/></a>
</p>

# VibReport

An R Shiny application for automated, audience-tiered genomic surveillance reporting for _Vibrio cholerae_.

## Contents

- [Introduction](#introduction)
- [Report Types](#report-types)
- [Quick Start](#quick-start)
- [Data Privacy](#data-privacy)
- [User Manual](#user-manual)
- [Pathogenwatch Output & VibReport Input Files](#pathogenwatch-output--vibreport-input-files)
- [Local Installation](#local-installation)
  - [Required Dependencies](#required-dependencies)
- [Citation](#citation)
- [License](#license)
- [Contact](#contact)

## Introduction

VibReport is a tool for generating genomic report cards for _Vibrio cholerae_ genomic analyses carried out on the [Pathogenwatch (last tested on v96)](https://pathogen.watch) bioinformatics platform, where isolates are analysed in the context of the curated [Vibriowatch](https://vibriowatch.readthedocs.io/en/latest/index.html) dataset of 6,014 _V. cholerae_ genomes and their associated metadata. It takes the genomic analysis outputs that Pathogenwatch produces for _V. cholerae_ isolates and turns them into a set of four audience-specific genomic surveillance report cards.

The app is built around the [GTFCC](https://www.gtfcc.org) (Global Task Force on Cholera Control) cholera definition framework (in the context of the Cholera-Free Status Framework), integrating several key Pathogenwatch analysis outputs such as 7PET lineage classification (via PopPUNK clustering), Geno7PET sublineage classification, cholera toxin gene detection (_ctxAB_), antimicrobial resistance profiling, pairwise SNP distance analysis, and geographic mapping. The intent is to close the gap between raw whole-genome sequencing data and actionable public health intelligence.

## Report Types

VibReport generates four report formats from a single set of input files, each one calibrated for a different audience:

| Report            | Format | Intended Audience                                           |
| ----------------- | ------ | ----------------------------------------------------------- |
| Level 1           | HTML   | Bioinformaticians, laboratory analysts, research scientists |
| Level 2           | HTML   | Laboratory directors, surveillance coordinators             |
| Level 3           | PDF    | Public health decision-makers, ministry officials           |
| Executive Summary | PDF    | Senior officials requiring a one-page briefing              |

All four reports are generated from the same uploaded dataset; the user selects the report type once the files are in place.

## Quick Start

There are three ways to run VibReport, listed from least to most involved. Pick whichever suits your situation.

### Option 1: Hosted version (no installation required)

Open the Wellcome Sanger Institute-hosted instance in your browser:

> **https://vibreport.vibriowatch.sanger.ac.uk**

This is the recommended route for most users - no setup required, and the latest stable build.

### Option 2: Docker (run locally)

If you would rather host VibReport yourself, the cleanest approach is via Docker. You will need [Docker installed](https://docs.docker.com/get-docker/) on your machine. There are two ways to obtain the image:

#### 2a. Pull the pre-built image from Docker Hub

This is the fastest route - no local build required. The image is published on Docker Hub at [evannaughton/vibreport](https://hub.docker.com/r/evannaughton/vibreport).

1. Pull the image:

   ```bash
   docker pull evannaughton/vibreport:latest
   ```

2. Run the container, mapping port 3838 inside the container to port 80 on your machine:

   ```bash
   docker run -d -p 80:3838 --name vibreport evannaughton/vibreport:latest
   ```

   > **Apple Silicon (M-series) Macs:** the image is built for Intel/AMD (`linux/amd64`) processors. Add `--platform linux/amd64` to the `docker pull` and `docker run` commands above; Docker will run it under emulation, which works but is slower.

3. Open a browser and navigate to:
   ```
   http://localhost:80
   ```

#### 2b. Build the image from source

If you would prefer to build the image yourself, follow these steps:

> **Note:** The building of the Docker image from scratch may take up to 40 minutes.

1. Clone this repository and move into it:

   ```bash
   git clone https://github.com/sanger-pathogens/VibReport.git
   cd VibReport
   ```

2. Build the Docker image:

   ```bash
   docker build -t vibreport .
   ```

3. Run the container, mapping port 3838 inside the container to port 80 on your machine:

   ```bash
   docker run -d -p 80:3838 --name vibreport vibreport
   ```

4. Open a browser and navigate to:

   ```
   http://localhost:80
   ```

   VibReport should now be live.

#### Managing the container

Check that the container is running at any point with:

```bash
docker ps
```

**Once you have finished your session and downloaded your reports, run the following two commands:**

```bash
docker stop vibreport
docker rm vibreport
```

> **These commands are required for data privacy.** Running them destroys the container's writable layer, permanently deleting all files uploaded during your session from the container's temporary storage. See [Data Privacy](#data-privacy) for a full explanation of what is stored and what is deleted.

The Docker image itself (`vibreport`) is unaffected by container removal. It remains on your system (visible with `docker images`) and can be used to launch a clean container at any time by repeating the relevant `docker run` command above.

## Data Privacy

VibReport is designed so that data you upload is never transmitted to external servers, never written to a persistent database, and never retained after your session ends. The behaviour differs slightly depending on how you run the app.

**Docker:** your data is processed entirely within your local Docker container. Uploaded files and all intermediate processing artefacts (parsed data, rendered reports, intermediate CSVs) are written to the container's temporary directory (`/tmp/Rtmp*/`) during your session. No data is written outside `/tmp`, and no host filesystem volumes are mounted by default, so data cannot persist to your machine through the container.

**RStudio (local installation):** your files never leave your machine at any point.

When you run:

```bash
docker stop vibreport
docker rm vibreport
```

the container's writable layer (including all uploaded files and temporary artefacts) is permanently destroyed. A new container started from the same image begins with a completely clean slate containing no data from any prior session.

**We verified this empirically** by inspecting the container filesystem before, during, and after a full report-generation session using `docker exec` and `find /tmp`, confirming that all user data is confined to `/tmp` during a session, and that no data from a prior session is accessible after container removal and restart. Volume mount status was confirmed using `docker inspect`. Full verification steps and results are documented in the supplementary materials accompanying the VibReport manuscript.

> **Note on map tile requests:** the only outbound network requests made by VibReport during normal use are OpenStreetMap tile fetches by the leaflet mapping library, used to render the geographic map panels in reports. These requests contain no user data. They are standard HTTP requests for pre-rendered map image tiles based on the geographic coordinates of your isolates.

> **Note on the hosted instance:** on the Wellcome Sanger Institute-hosted version of VibReport, uploaded data is held only while your session is open and is not stored. Each session's temporary files are deleted when the session ends, and sessions left inactive for 2 hours are closed automatically (with a warning 5 minutes beforehand). **Do not upload patient-identifiable information** (e.g. names, addresses or dates of birth); only upload de-identified isolate and epidemiological data. See _Important information_ in the app footer, along with the Wellcome Sanger Institute [Terms of use](https://www.sanger.ac.uk/terms-of-use/) and [Privacy notice](https://www.sanger.ac.uk/privacynotices/privacy/).

## User Manual

An up-to-date step-by-step walkthrough of how to generate the required input files from your Pathogenwatch analysis, upload them to VibReport, and produce each of the four report formats is available in `docs/Text_S2_VibReport_User_Handbook.pdf` and `docs/Text_S2_VibReport_User_Handbook.docx`.

## Pathogenwatch Output & VibReport Input Files

VibReport generally expects thirteen files from your Pathogenwatch analysis. Twelve of these are downloaded directly from Pathogenwatch and retain their default filenames; the thirteenth - the private isolate metadata - is your own user-provided CSV containing the geographic coordinates required for mapping (generally called private_metadata.csv). The User Manual outlines how to generate your private metadata file and what columns are necessary for VibReport to operate successfully.

In some Pathogenwatch collections, it may not be possible to download the AMR genes or AMR Variants file - a user should continue regardless with their file downloads and upload the twelve or eleven total files to VibReport and progress with report generation.

| #   | Input Slot                     | Expected Filename                        | Source                                                                                                                                                                 |
| --- | ------------------------------ | ---------------------------------------- | ---------------------------------------------------------------------------------------------------------------------------------------------------------------------- |
| 1   | Private Isolate Metadata       | _Please name it: `private_metadata.csv`_ | User-provided (must contain isolate names in `name` column, dates of collection/isolation in `date` or `year` columns, and finally `latitude` and `longitude` columns) |
| 2   | Assembly Stats                 | `Assembly stats.csv`                     | Pathogenwatch                                                                                                                                                          |
| 3   | Isolate Typing                 | `Typing.csv`                             | Pathogenwatch                                                                                                                                                          |
| 4   | MLST                           | `pathogenwatch-...-mlst.csv`             | Pathogenwatch                                                                                                                                                          |
| 5   | Virulence                      | `Virulence.csv`                          | Pathogenwatch                                                                                                                                                          |
| 6   | AMR Profile                    | `Antibiotics.csv`                        | Pathogenwatch                                                                                                                                                          |
| 7   | AMR Genes (flexible)           | `Genes.csv`                              | Pathogenwatch                                                                                                                                                          |
| 8   | AMR Variants (flexible)        | `AMR Variants.csv`                       | Pathogenwatch                                                                                                                                                          |
| 9   | PlasmidFinder                  | `pathogenwatch-...-plasmidfinder.csv`    | Pathogenwatch                                                                                                                                                          |
| 10  | Score Matrix                   | `score-matrix-....csv`                   | Pathogenwatch                                                                                                                                                          |
| 11  | Difference Matrix              | `difference-matrix-....csv`              | Pathogenwatch                                                                                                                                                          |
| 12  | Phylogenetic Tree              | `Tree.nwk`                               | Pathogenwatch                                                                                                                                                          |
| 13  | Contextual Collection Metadata | `Metadata.csv`                           | Pathogenwatch                                                                                                                                                          |

> **A note on metadata files.** Pathogenwatch exports its own collection metadata as `Metadata.csv` (item 13). Your _private_ isolate metadata (item 1) must be a separate CSV with any other filename ('private_metadata.csv' is RECOMMENDED), and must contain `latitude` and `longitude` columns to enable geographic mapping. The File Upload routine in the app uses filename pattern matching to assign files automatically, so the naming convention matters.

All files can be dropped into the app's File Upload dropzone in a single batch, or one at a time in any order - VibReport will sort them into the correct slots automatically either way.

## Local Installation

For users who wish to modify the application or customise the report templates, VibReport can be run locally in RStudio. This route is intended for developers; for general use, Options 1 or 2 in [Quick Start](#quick-start) are recommended.

> **Important:** the dependency tree is large and includes several packages that compile from source against system libraries. Installing into an R environment that already has many packages loaded is the most common cause of installation failure. We strongly recommend running the installation scripts in a clean (vanilla) R environment -> either a freshly installed R/RStudio setup or a virtual machine. If you have a non-trivial existing R library, a VirtualBox VM with R and RStudio installed is the safest way to avoid dependency clashes.

### Step-by-step

1. Clone the repository:

   ```bash
   git clone https://github.com/sanger-pathogens/VibReport.git
   cd VibReport
   ```

2. Install the system-level dependencies. This script installs the C/C++/Fortran libraries that several R packages require to compile.

   On Ubuntu/Debian:

   ```bash
   chmod +x tools/install_system_dependencies.sh
   sudo ./tools/install_system_dependencies.sh
   ```

   On macOS (Homebrew):

   ```bash
   brew install gdal geos proj udunits cairo harfbuzz fribidi \
                libpng freetype fontconfig openssl cmake abseil \
                pkg-config librsvg imagemagick rust
   ```

3. Install the R package dependencies. Open `tools/install_R_dependencies.R` in RStudio and either click **Source** or run:

   ```r
   source("tools/install_R_dependencies.R")
   ```

4. Launch the app. Open `ui.R` or `server.R` in RStudio (both live in the project root alongside `global.R`) and click **Run App**, or run:
   ```r
   shiny::runApp()
   ```

### Required Dependencies

A fully pinned dependency manifest is available in `renv.lock`.

## Citation

If you use VibReport in your work, please cite the accompanying manuscript:

> Evan P. Naughton, Mpanga Kasonde, Avril Coghlan, Jolynne Mokaya, Guus van de Steeg, Florent Lassalle, Kevin Pepper, Lia Bote, David Murphy, Harriet Ng’ombe, Charlie C. Luchen, Caroline Chisenga, Nicholas R. Thomson, Matthew J. Dorman (2026). Automated genomic surveillance report cards to enable pathogen control and elimination exemplified by cholera. _medRxiv_ (preprint). [https://doi.org/10.64898/2026.12.07.26369863](https://doi.org/10.64898/2026.12.07.26369863)

To cite the software itself, please refer to the tagged release you used: https://github.com/sanger-pathogens/VibReport

Citation metadata is also provided in [`CITATION.cff`](CITATION.cff).

## License

VibReport is released under the [MIT License](LICENSE).

**A note for redistributors.** The MIT licence covers VibReport's own source code. VibReport runs on R and depends on a number of third-party R packages, some of which are licensed under the GNU General Public Licence, as is R itself. Those packages keep their own licenses. If you redistribute VibReport as a combined work that bundles them — most obviously the Docker image, which packages the full dependency set — the GPL terms apply to those components, and you should treat the combined distribution accordingly. Every dependency is open source and available from CRAN or Bioconductor; `renv.lock` records the exact versions.

If you use VibReport in published work, please also see [Citation](#citation) above — the license does not require citation, but we would appreciate it.

## Contact

Questions, bug reports, and feature requests are welcome via the [GitHub Issues page](https://github.com/sanger-pathogens/VibReport/issues).

For correspondence, please contact:

**Evan P. Naughton**
Department of Microbiology, Trinity College Dublin
[evnaught@tcd.ie](mailto:evnaught@tcd.ie)
ORCID: [0009-0009-2052-6855](https://orcid.org/0009-0009-2052-6855)
GitHub: [@evannaughton](https://github.com/evannaughton) (maintains a personal fork at [evannaughton/VibReport](https://github.com/evannaughton/VibReport))

**Matthew J. Dorman**
Department of Microbiology, Trinity College Dublin
[dormanmj@tcd.ie](mailto:dormanmj@tcd.ie)
ORCID: [0000-0001-7064-6163](https://orcid.org/0000-0001-7064-6163)
