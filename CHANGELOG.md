# Changelog

All notable changes to VibReport are documented here. This project follows [Semantic Versioning](https://semver.org/spec/v2.0.0.html) and the format is based on [Keep a Changelog](https://keepachangelog.com/en/1.0.0/).

---

## [Unreleased]

---

## [1.0.0] - 2026-06-22

Initial public release accompanying manuscript pre-print submission.

### Added

**Core application**
- R Shiny web application for automated, audience-tiered genomic surveillance reporting for *Vibrio cholerae*, designed to sit as a reporting layer on top of Pathogenwatch (v.82) / Vibriowatch outputs.
- Four report formats generated from a single upload: Technical HTML (bioinformaticians), Mid-Level HTML (laboratory directors/surveillance coordinators), High-Level PDF (public health decision-makers), and Executive Summary PDF (senior officials).
- Smart File Upload dropzone with automatic filename-based classification of all thirteen expected Pathogenwatch/Vibriowatch export files. Private isolate metadata inferred by elimination when exactly one unmatched file remains.
- Individual fallback file inputs for any files not auto-assigned by the dropzone.

**Classification and surveillance logic**
- GTFCC cholera case definition framework integrated as the backbone of public health assessment across all four report tiers.
- 7PET lineage classification via PopPUNK cluster analysis (carried out in Vibriowatch): definitive (clean VC1), probable (merged clusters containing "1" with supporting evidence), possible (novel clusters / merged clusters with limited support), and non-7PET categories.
- Multi-factor confidence scoring system for borderline lineage assignments, incorporating PopPUNK cluster type, ctxAB presence/absence, ST69/ST515 MLST, and O1/O139 serogroup as supporting evidence. Novel clusters receive boosted evidence weighting and a higher quality penalty.
- Automated quality concern flagging for isolates with merged or novel PopPUNK cluster assignments, with colour-coded likelihood assessment rendered in HTML.

**AMR profiling**
- AMR status stratification (CRITICAL, HIGH, LOW) based on the three GTFCC frontline antibiotics: doxycycline (DOX), azithromycin (AZM), and ciprofloxacin (CIP).
- Optional phenotype/genotype concordance feature: accepts user-supplied `AMR PHENOTYPE` and `AMR PHENOTYPE TESTED` columns in private metadata, parses free-text resistance calls against a controlled vocabulary (`AMR_VOCAB`), and produces a per-isolate concordance table (Concordant R/S, Phenotype-only R, Genotype-only R, Concordant R/I, Possible discordance S/I, Untested).
- Hard-coded silent-gene annotation for catB9 + chloramphenicol discordance cases.
- `resolve_amr_status()` as the single point of AMR status resolution across all report templates, handling three cases: phenotype column present, AMR_STATUS already set by app.R from Antibiotics.csv, or neither available.

**Data ingestion and normalisation**
- `normalise_metadata()`, `normalise_typing()`, `normalise_antibiotics()`, `normalise_assembly_stats()`, `normalise_virulence()`, `normalise_amr_genes()`, and `normalise_amr_variants()` normalisation functions to handle the Pathogenwatch column header format change introduced on 06/05/2026, where namespaced prefixes (`typing/`, `antibiotics/`, `virulence/`, `genes/`, `variants/`, `assemblyStats/`) replaced flat column names. All known column name aliases across old & new Pathogenwatch versions are captured in each functions `col_map`.
- `filter_metadata_to_analysed_isolates()` to silently drop metadata rows for isolates excluded by Pathogenwatchs internal QC thresholds (e.g. >1000 contigs), preventing NA inflation in isolate counts and report tables.
- `prepare_metadata_for_report()` to add lowercase column aliases alongside the uppercase canonical columns, resolving the mismatch between `normalise_metadata()` output and report template code that accessed columns directly by lowercase name.
- Flexible date parsing (`parse_date_for_display()`, `add_parsed_dates()`) supporting over fifteen date formats, ordinal suffixes, partial dates (month/year-only), and DAY/MONTH/YEAR three-column input formats. Date precision tracking drives appropriate temporal aggregation in timeline plots.

**Visualisation**
- Phylogenetic tree rendering via `ggtree` with `gheatmap()` annotation layers for AMR profile, virulence genes, and lineage classification.
- Interactive SNP distance heatmap (heatmaply) and pairwise difference matrix display.
- Geographic mapping of isolate collection sites via Leaflet (interactive HTML reports) and `ggspatial`/`ggplot2` with OpenStreetMap tiles (static PDF reports).
- AMR risk stratification summary and virulence gene presence/absence summary rendered across report tiers at appropriate levels of detail.

**Deployment**
- Docker image based on `rocker/geospatial:4.5.2` with system TeX Live (`texlive-luatex`, `texlive-fonts-extra`, etc.) for PDF generation, removing dependency on TinyTeX in the container environment.
- `renv.lock` for fully pinned R package dependencies.
- `install_system_dependencies.sh` for Ubuntu/Debian local installation, covering all C/C++/Fortran libraries required by geospatial and phylogenetic R packages.
- `install_R_dependencies.R` for local RStudio installation.

### Fixed

- **Classification bug (novel clusters):** The `enhanced_gtfcc_lineage_assessment()` novel-cluster Probable branch incorrectly used `confidence$category %in% c("High", "Moderate")`, omitting `"Very High"`. Isolates with Very High confidence scores were being demoted to Possible rather than Probable. Fixed by adding `"Very High"` to the condition.
- **Classification bug (merged clusters):** The same omission existed in the merged-cluster Probable branch. Fixed identically.
- **Dead code removal:** A rescue branch in `high_level_report.Rmd` that previously patched the above classification bug at the report-rendering stage was removed after the root cause was fixed in `utils.R`.
- **AMR column detection:** `generate_amr_summary()` previously assumed exactly four non-antibiotic columns and used positional indexing (`amr_data[, 5:ncol(amr_data)]`). This broke after the Pathogenwatch format update added additional columns. Fixed by excluding columns whose names match known identifier patterns and keeping everything else as antibiotic data.
- **File classification case-sensitivity:** `classify_uploaded_files()` pattern matching is now case-sensitive (`ignore.case = FALSE`) to prevent Pathogenwatch's capital-M `Metadata.csv` export from being misidentified as the user's private metadata file.

### Changed

- Pathogenwatch export format compatibility extended to cover the 06/05/2026 namespaced column header update, with backwards compatibility retained for all pre-update export formats.
- `normalise_metadata()` is now the single ingestion point for column renaming, including AMR phenotype and coordinate columns. Downstream detection uses canonical names set at ingestion rather than scattered alias lookups.

---

*VibReport is developed at Trinity College Dublin and the University of Galway as part of a collaboration with the Wellcome Sanger Institute. For queries, contact [naughtev@tcd.ie](mailto:naughtev@tcd.ie) or [dormanmj@tcd.ie](mailto:dormanmj@tcd.ie). Bug reports and feature requests are welcome via the [GitHub Issues page](https://github.com/evannaughton/VibReport/issues).*
