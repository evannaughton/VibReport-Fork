###############################################################################################
###                                                                                         ###
### utils.R - Utility functions for generating cholera genomic report cards using VibReport ###
###                                                                                         ###
###############################################################################################
#
# load libraries.
library(dplyr)
library(tidyr)
library(glue)
library(purrr)
library(ggplot2)
library(heatmaply)
library(here)
library(lubridate)


# PATHOGENWATCH FORMAT NORMALISATION FUNCTIONS
#
# Pathogenwatch updated its export format (06/05/2026) and now uses namespaced column headers. These functions below
# translate the new column names back to the internal names that the rest of the app expects.
#
# Each mapping entry lists ALL known aliases for that column across Pathogenwatch versions until present. 
# To handle a future rename, just add the new name to the relevant alias list.
#
# Helper function that does the actual renaming work: takes a dataframe, a target internal column name, and a vector of known aliases to search for.
# Renames the first alias it finds, skips if the target name already exists.


rename_first_match <- function(df, target_name, aliases) {
  if (target_name %in% names(df)) return(df)  
  for (alias in aliases) {
    if (alias %in% names(df)) {
      names(df)[names(df) == alias] <- target_name
      return(df)
    }
  }
  return(df)  
}


# normalise the isolate metadata file:
# handles both the private metadata CSV (flat column names, has lat/long) and the Pathogenwatch Metadata.csv download (namespaced columns, no lat/long).
# the private metadata file is preferred as it contains coordinates for mapping.
normalise_metadata <- function(df) {
  if (is.null(df)) return(NULL)
  # before col_map runs, check if we have the three-column DAY/MONTH/YEAR format.
  # We do this FIRST so that the assembled DATE column goes into col_map as-is,
  # and YEAR never gets a chance to be renamed to DATE before we've used it.
  has_day   <- "DAY"   %in% names(df)
  has_month <- "MONTH" %in% names(df)
  has_year  <- "YEAR"  %in% names(df)
  if (has_day && has_month && has_year) {
    # All three columns present - assemble a full DD/MM/YYYY date string.
    # Pad day and month with leading zeros for consistent parsing.
    df$DATE <- paste0(
      formatC(as.integer(df$DAY),   width = 2, flag = "0"), "/",
      formatC(as.integer(df$MONTH), width = 2, flag = "0"), "/",
      df$YEAR
    )
    # Drop the three individual columns - DATE is now the single source of truth.
    df <- df[, !names(df) %in% c("DAY", "MONTH", "YEAR"), drop = FALSE]
    message("normalise_metadata: assembled DATE from DAY/MONTH/YEAR columns (e.g. ", df$DATE[1], ")")
  } else if (has_day && has_month) {
    # Have DAY and MONTH but no standalone YEAR column - YEAR may already exist
    # as DATE if col_map hasn't run yet, or may be absent. Skip for now; the
    # second branch below handles this after col_map runs.
    message("normalise_metadata: found DAY and MONTH but no YEAR column - will try to assemble after col_map")
  }
  col_map <- list(
    "NAME"      = c("name", "NAME", "Genome Name", "genome_name"),
    "DATE"      = c("year", "Year", "YEAR", "metadata/Time & Location/Year",
                    "DATE", "collection_year"),
    "ISOLATION" = c("isolation_source", "metadata/User defined metadata/ISOLATION",
                    "ISOLATION", "isolation", "Isolation Source"),
    "SOURCE" = c("Sample source", "Sample Source", "sample_source",
                 "SOURCE", "Source", "source", "SOURCE (DETAILED)",
                 "Source (Detailed)", "source_detailed", "SOURCE_DETAILED",
                 "SOURCE.(DETAILED)"),
    "COUNTRY"   = c("country", "metadata/User defined metadata/country",
                    "COUNTRY", "Country"),
    "CITY"      = c("city", "metadata/User defined metadata/city",
                    "CITY", "City", "location"),
    "CONTINENT" = c("continent", "metadata/User defined metadata/continent",
                    "CONTINENT", "Continent"),
    "LATITUDE"  = c("latitude", "LAT", "Latitude",
                    "metadata/User defined metadata/LAT",
                    "metadata/User defined metadata/latitude"),
    "LONGITUDE" = c("longitude", "LONG", "Longitude",
                    "metadata/User defined metadata/LONG",
                    "metadata/User defined metadata/longitude"),
    "amr_phenotype" = c("AMR_PHENOTYPE", "AMR PHENOTYPE", "AMR.PHENOTYPE",
                        "amr.phenotype", "AMR Phenotype", "amr phenotype",
                        "Amr Phenotype", "PHENOTYPE", "phenotype", "Phenotype",
                        "AMR_PROFILE", "amr_profile",
                        "resistance_profile", "RESISTANCE_PROFILE",
                        "antimicrobial_phenotype", "ANTIMICROBIAL_PHENOTYPE"),
    "amr_phenotype_tested" = c("AMR_PHENOTYPE_TESTED", "AMR PHENOTYPE TESTED",
                               "AMR.PHENOTYPE.TESTED", "amr.phenotype.tested",
                               "AMR Phenotype Tested",
                               "tested_panel", "TESTED_PANEL",
                               "phenotype_tested", "PHENOTYPE_TESTED")
  )
  for (target_name in names(col_map)) {
    df <- rename_first_match(df, target_name, col_map[[target_name]])
  }
  # Second-pass: if DAY and MONTH exist but DATE was just created by col_map
  # from a bare YEAR value, rebuild DATE properly as DD/MM/YYYY.
  if ("DAY" %in% names(df) && "MONTH" %in% names(df) && "DATE" %in% names(df)) {
    df$DATE <- paste0(
      formatC(as.integer(df$DAY),   width = 2, flag = "0"), "/",
      formatC(as.integer(df$MONTH), width = 2, flag = "0"), "/",
      df$DATE
    )
    df <- df[, !names(df) %in% c("DAY", "MONTH"), drop = FALSE]
    message("normalise_metadata: assembled DATE from DAY/MONTH + existing DATE (year) (e.g. ", df$DATE[1], ")")
  }
  # Lat/long aliases for backwards compatibility.
  if ("LATITUDE"  %in% names(df) && !"LAT"  %in% names(df)) df$LAT  <- df$LATITUDE
  if ("LONGITUDE" %in% names(df) && !"LONG" %in% names(df)) df$LONG <- df$LONGITUDE
  return(df)
}


# normalise the typing file (Typing.csv):
# the new format uses "typing/..." prefixes. The lineage column is most critical here as it drives the GTFCC classification logic downstream.
normalise_typing <- function(df) {
  if (is.null(df)) return(NULL)
  col_map <- list(
    "NAME"                              = c("name", "NAME", "Genome Name"),
    "VC"                                = c("typing/PopPUNK/Lineage", "VC",
                                            "Lineage", "poppunk_lineage"),
    "V. CHOLERAE SEROGROUP"             = c("typing/Vista/Serogroup",
                                            "V. CHOLERAE SEROGROUP",
                                            "Serogroup", "serogroup"),
    "Inc Types"                         = c("typing/PlasmidFinder/Inc Types",
                                            "Inc Types", "inc_types",
                                            "IncTypes"),
    "MLST PROFILE (O1/O139 (PubMLST))" = c("typing/MLST/Profile",
                                           "MLST PROFILE (O1/O139 (PubMLST))",
                                           "MLST Profile", "mlst_profile"),
    "MLST ST (O1/O139 (PubMLST))"      = c("typing/MLST/ST",
                                           "MLST ST (O1/O139 (PubMLST))",
                                           "MLST ST", "ST", "mlst_st"),
    "GENO7PET SUBLINEAGE"              = c("typing/Geno7PET/Sublineage",
                                           "GENO7PET SUBLINEAGE",
                                           "Geno7PET Sublineage",
                                           "geno7pet_sublineage",
                                           "typing_geno7pet_sublineage",
                                           "Sublineage", "sublineage")
  )
  for (target_name in names(col_map)) {
    df <- rename_first_match(df, target_name, col_map[[target_name]])
  }
  return(df)
}


# normalise the AMR antibiotics file (Antibiotics.csv):
# the new format prefixes every antibiotic column with "antibiotics/" and uses "name" instead of "Genome Name" as the isolate identifier.
normalise_antibiotics <- function(df) {
  if (is.null(df)) return(NULL)
  # rename ID column using the alias approach for consistency.
  col_map <- list(
    "Genome Name" = c("name", "Genome Name", "NAME", "genome_name")
  )
  for (target_name in names(col_map)) {
    df <- rename_first_match(df, target_name, col_map[[target_name]])
  }
  # strip the "antibiotics/" prefix from every antibiotic column so names like "antibiotics/Azithromycin" become "Azithromycin" as expected downstream.
  names(df) <- sub("^antibiotics/", "", names(df))
  return(df)
}


# normalise the assembly stats file (Assembly stats.csv):
# the new format uses "assemblyStats/..." prefixes and adds several new columns. Only the columns the app actually uses are mapped here.
normalise_assembly_stats <- function(df) {
  if (is.null(df)) return(NULL)
  col_map <- list(
    "NAME"            = c("name", "NAME", "Genome Name"),
    "CORE MATCHES"    = c("assemblyStats/Core matches", "CORE MATCHES",
                          "Core matches", "core_matches"),
    "% CORE FAMILIES" = c("assemblyStats/Core families", "% CORE FAMILIES",
                          "Core families", "core_families"),
    "% NON-CORE"      = c("assemblyStats/Non-core", "% NON-CORE",
                          "Non-core", "non_core"),
    "GENOME LENGTH"   = c("assemblyStats/Genome length", "GENOME LENGTH",
                          "Genome length", "genome_length"),
    "NO. CONTIGS"     = c("assemblyStats/No. contigs", "NO. CONTIGS",
                          "No. contigs", "no_contigs", "num_contigs"),
    "N50"             = c("assemblyStats/N50", "N50", "n50"),
    "% GC CONTENT"    = c("assemblyStats/GC content", "% GC CONTENT",
                          "GC content", "gc_content")
  )
  for (target_name in names(col_map)) {
    df <- rename_first_match(df, target_name, col_map[[target_name]])
  }
  return(df)
}


# normalise the virulence file (Virulence.csv):
# the new format prefixes every gene with "virulence/" - strip that prefix so columns like "virulence/ctxA" become "ctxA" as expected throughout the app.
normalise_virulence <- function(df) {
  if (is.null(df)) return(NULL)
  col_map <- list(
    "NAME" = c("name", "NAME", "Genome Name")
  )
  for (target_name in names(col_map)) {
    df <- rename_first_match(df, target_name, col_map[[target_name]])
  }
  # strip "virulence/" prefix from all gene columns.
  names(df) <- sub("^virulence/", "", names(df))
  return(df)
}


# normalise the AMR genes file (Genes.csv):
# the new format uses "genes/Antibiotic/geneName" namespacing. Strip down to just the gene name so the level 1 report table still renders correctly.
normalise_amr_genes <- function(df) {
  if (is.null(df)) return(NULL)
  col_map <- list(
    "NAME" = c("name", "NAME", "Genome Name")
  )
  for (target_name in names(col_map)) {
    df <- rename_first_match(df, target_name, col_map[[target_name]])
  }
  # strip only the "genes/" top-level prefix, retaining "Antibiotic/geneName".
  names(df) <- sub("^genes/", "", names(df))
  return(df)
}


# normalise the AMR variants file (AMR Variants.csv):
# the new format uses "variants/Antibiotic/(gene)mutation" namespacing. Strip down to "(gene)mutation" so the level 1 report table still renders correctly.
normalise_amr_variants <- function(df) {
  if (is.null(df)) return(NULL)
  col_map <- list(
    "NAME" = c("name", "NAME", "Genome Name")
  )
  for (target_name in names(col_map)) {
    df <- rename_first_match(df, target_name, col_map[[target_name]])
  }
  # strip only the "variants/" top-level prefix, retaining "Antibiotic/(gene)mutation".
  names(df) <- sub("^variants/", "", names(df))
  return(df)
}

####################################################################################


# Filter private metadata down to only isolates that Pathogenwatch actually analysed.
#
# Pathogenwatch silently excludes assemblies that exceed its internal QC thresholds (e.g. >1500 contigs) from its analysis outputs (as of 06/05/2026). Those isolates still appear in
# the users private metadata file, but are absent from every analysis export (Typing, Assembly stats, Antibiotics, Virulence, etc.). If we leave them in
# df_metadata they produce NA rows throughout the report and inflate the isolate count in the executive summary.
#
# To fix, well collect isolate names from whichever analysis files have been uploaded, take the union (since Pathogenwatch is consistent - an isolate either
# passes and appears in all files, or fails and appears in none), then drop any metadata rows whose name is not in that set.
#
# returns a list with:
# $metadata - the filtered dataframe
# $n_removed - how many rows were dropped
# $removed - character vector of the dropped isolate names
filter_metadata_to_analysed_isolates <- function(df_metadata, analysis_files) {
  if (is.null(df_metadata) || nrow(df_metadata) == 0) return(
    list(metadata = df_metadata, n_removed = 0, removed = character(0))
  )
  name_col <- NULL
  for (candidate in c("NAME", "name", "Genome.Name", "Genome Name")) {
    if (candidate %in% names(df_metadata)) { name_col <- candidate; break }
  }
  if (is.null(name_col)) {
    message("filter_metadata_to_analysed_isolates: could not find name column, skipping filter")
    return(list(metadata = df_metadata, n_removed = 0, removed = character(0)))
  }
  analysed_names <- collect_analysed_isolate_names(analysis_files)
  if (length(analysed_names) == 0) {
    # no analysis files uploaded yet - cant filter, so leave metadata as-is.
    message("filter_metadata_to_analysed_isolates: no analysis files available yet, skipping filter")
    return(list(metadata = df_metadata, n_removed = 0, removed = character(0)))
  }
  # identify metadata rows whose isolate name does not appear in any analysis file.
  meta_names  <- as.character(df_metadata[[name_col]])
  keep        <- meta_names %in% analysed_names
  removed     <- meta_names[!keep]
  n_removed   <- sum(!keep)
  if (n_removed > 0) {
    message(
      "filter_metadata_to_analysed_isolates: removed ", n_removed,
      " isolate(s) from metadata that were absent from all Pathogenwatch analysis files ",
      "(likely excluded by Pathogenwatch QC): ",
      paste(removed, collapse = ", ")
    )
  } else {
    message("filter_metadata_to_analysed_isolates: all metadata isolates accounted for in analysis files")
  }
  list(
    metadata  = df_metadata[keep, , drop = FALSE],
    n_removed = n_removed,
    removed   = removed
  )
}


# collect isolate names from every analysis file that was actually uploaded. (accept either 'name' or 'NAME' to be safe...)
collect_analysed_isolate_names <- function(analysis_files) {
  analysed_names <- character(0)
  for (df in analysis_files) {
    if (is.null(df) || nrow(df) == 0) next
    col <- NULL
    for (candidate in c("NAME", "name")) {
      if (candidate %in% names(df)) { col <- candidate; break }
    }
    if (!is.null(col)) {
      analysed_names <- union(analysed_names, as.character(df[[col]]))
    }
  }
  analysed_names[!is.na(analysed_names) & nzchar(trimws(analysed_names))]
}


# Add a metadata row for every analysed isolate that is missing from the private metadata file.
#
# The reverse of filter_metadata_to_analysed_isolates(). Pathogenwatch analysed the isolate (it is in Typing, Antibiotics etc.) but the user's private
# metadata file has no row for it - e.g. the Ethiopia example dataset, where 8 of the 32 analysed isolates have no metadata at all. Left alone, every part
# of a report built from df_metadata (isolate count, timeline, Genomic Summary Table, metadata table) silently reports fewer isolates than every part built
# from the analysis files. Instead the isolate gets a row with its name and NA everywhere else, so it is counted and listed, and simply reads as
# missing a date/location wherever those are needed.
#
# returns a list with:
# $metadata - the dataframe with the missing isolates appended
# $n_added - how many rows were added
# $added - character vector of the added isolate names
add_missing_analysed_isolates <- function(df_metadata, analysis_files) {
  no_change <- list(metadata = df_metadata, n_added = 0, added = character(0))
  if (is.null(df_metadata)) return(no_change)
  name_col <- NULL
  for (candidate in c("NAME", "name", "Genome.Name", "Genome Name")) {
    if (candidate %in% names(df_metadata)) { name_col <- candidate; break }
  }
  if (is.null(name_col)) {
    message("add_missing_analysed_isolates: could not find name column, skipping")
    return(no_change)
  }
  analysed_names <- collect_analysed_isolate_names(analysis_files)
  added <- setdiff(analysed_names, as.character(df_metadata[[name_col]]))
  if (length(added) == 0) return(no_change)
  message(
    "add_missing_analysed_isolates: added ", length(added),
    " isolate(s) present in the Pathogenwatch analysis files but absent from the metadata: ",
    paste(added, collapse = ", ")
  )
  df_metadata[[name_col]] <- as.character(df_metadata[[name_col]])
  stubs <- setNames(data.frame(added, stringsAsFactors = FALSE), name_col)
  df_out <- dplyr::bind_rows(df_metadata, stubs)
  # fill date_precision etc. for the new rows the same way as every other row.
  df_out <- standardise_date_column(df_out)
  list(metadata = df_out, n_added = length(added), added = added)
}


####################################################################################


# Prepare metadata for use inside report templates.
#
# The Rmd chunks used to call clean_names() on already-normalised data, which caused a mismatch between the uppercase column
# names set by normalise_metadata() and the lowercase names the report code expected. Instead of lowercasing everything (which messes up column names that
# downstream utils functions rely on), we just add lowercase aliases for the handful of columns the report accesses directly by name. The uppercase
# originals stay intact so utils functions keep working.
prepare_metadata_for_report <- function(df) {
  if (is.null(df)) return(df)
  # normalise the AMR phenotype column name to its canonical form upfront.
  df <- normalise_amr_phenotype_column(df)
  alias_map <- list(
    "name"      = "NAME",
    "isolation" = "ISOLATION",
    "source" = "SOURCE",
    "country"   = "COUNTRY",
    "continent" = "CONTINENT",
    "city"      = "CITY",
    "latitude"  = "LATITUDE",
    "longitude" = "LONGITUDE",
    "date"      = "DATE"
  )
  for (lower_name in names(alias_map)) {
    upper_name <- alias_map[[lower_name]]
    if (upper_name %in% names(df) && !lower_name %in% names(df)) {
      df[[lower_name]] <- df[[upper_name]]
    }
  }
  return(df)
}


# the sample source column of the private isolate metadata, as normalise_metadata() leaves it. exact alias names only:
# the report templates' own find_column() falls back to a substring match, which on an SRA-style metadata file resolved
# "source" to LibrarySource & reported the tree panel's Source as "GENOMIC".
#
# isolation_source is renamed to ISOLATION by normalise_metadata(), so ISOLATION is accepted as a last resort - but only
# where a separate location column survived alongside it w/ different values, which is what distinguishes an ISOLATION
# holding a sample source from one holding a place (a file w/ no isolation_source has its location renamed to ISOLATION
# instead, & prepare_metadata_for_report() then aliases it straight back to isolation, so the 2 read identical).
find_sample_source_column <- function(df) {
  if (is.null(df) || length(names(df)) == 0) return(NULL)
  explicit <- c("SOURCE", "SOURCE (DETAILED)", "SOURCE_DETAILED", "Sample source", "sample_source",
                "ISOLATION_SOURCE", "Isolation Source")
  col_keys <- .normalise_colname(names(df))
  for (alias in .normalise_colname(explicit)) {
    hit <- which(col_keys == alias)
    if (length(hit) > 0) return(names(df)[hit[1]])
  }
  if ("ISOLATION" %in% names(df)) {
    location_cols <- intersect(c("isolation", "COUNTRY", "country", "CITY", "city"), names(df))
    for (loc in location_cols) {
      if (!identical(as.character(df[["ISOLATION"]]), as.character(df[[loc]]))) return("ISOLATION")
    }
  }
  NULL
}


# a value for one of the tree hover panel's fields, or Unknown where the metadata holds nothing for it - so a panel never
# shows a bare NA to a reader.
.or_unknown <- function(x) {
  x <- as.character(x)
  ifelse(is.na(x) | trimws(x) == "", "Unknown", x)
}


# Canonical AMR phenotype column detection helpers
.AMR_PHENO_ALIASES <- c(
  "AMR_PHENOTYPE",
  "amr_phenotype",
  "amr.phenotype",
  "AMR PHENOTYPE",
  "AMR.PHENOTYPE",
  "PHENOTYPE",
  "AMR_PROFILE",
  "RESISTANCE_PROFILE",
  "ANTIMICROBIAL_PHENOTYPE"
)


.AMR_PHENO_TESTED_ALIASES <- c(
  "AMR_PHENOTYPE_TESTED",
  "amr_phenotype_tested",
  "amr.phenotype.tested",
  "AMR PHENOTYPE TESTED",
  "AMR.PHENOTYPE.TESTED",
  "TESTED_PANEL",
  "PHENOTYPE_TESTED"
)


.normalise_colname <- function(x) {
  x <- toupper(trimws(x))
  gsub("[[:space:][:punct:]]+", "_", x)
}


# find AMR phenotype column in a dataframe. Returns the actual column name as it appears in the dataframe, or NULL if not found.
find_amr_phenotype_column <- function(df) {
  if (is.null(df) || length(names(df)) == 0) return(NULL)
  alias_keys <- .normalise_colname(.AMR_PHENO_ALIASES)
  col_keys   <- .normalise_colname(names(df))
  for (alias in alias_keys) {
    hit <- which(col_keys == alias)
    if (length(hit) > 0) return(names(df)[hit[1]])
  }
  NULL
}


# same logic, but for the optional AMR_PHENOTYPE_TESTED column.
find_amr_phenotype_tested_column <- function(df) {
  if (is.null(df) || length(names(df)) == 0) return(NULL)
  alias_keys <- .normalise_colname(.AMR_PHENO_TESTED_ALIASES)
  col_keys   <- .normalise_colname(names(df))
  for (alias in alias_keys) {
    hit <- which(col_keys == alias)
    if (length(hit) > 0) return(names(df)[hit[1]])
  }
  NULL
}


# convenience predicate - is there any AMR phenotype data here?
has_amr_phenotype_data <- function(df) {
  col <- find_amr_phenotype_column(df)
  if (is.null(col)) return(FALSE)
  vals <- df[[col]]
  any(!is.na(vals) & nchar(trimws(as.character(vals))) > 0)
}


# Rename the AMR phenotype column to its canonical form "amr_phenotype" so downstream code (which uses the bare symbol amr_phenotype in dplyr verbs) works without modification.
normalise_amr_phenotype_column <- function(df) {
  if (is.null(df)) return(df)
  col <- find_amr_phenotype_column(df)
  if (is.null(col) || col == "amr_phenotype") return(df)
  names(df)[names(df) == col] <- "amr_phenotype"
  df
}


# classify predicted (genotype) resistance from the 3 frontline antibiotic columns in Antibiotics.csv. each drug is RESISTANT/INTERMEDIATE/NOT_FOUND. vectorised over isolates, returns a tibble w/ full_resistant_count (how many of the 3 are full RESISTANT, 0-3) and partial_resistant_count (how many are INTERMEDIATE, 0-3).
classify_amr_resistance_genotype <- function(doxy, azi, cipro) {
  is_resistant <- function(x) toupper(x) == "RESISTANT"
  is_intermediate <- function(x) toupper(x) == "INTERMEDIATE"
  tibble::tibble(
    full_resistant_count = rowSums(cbind(is_resistant(doxy), is_resistant(azi), is_resistant(cipro)), na.rm = TRUE),
    partial_resistant_count = rowSums(cbind(is_intermediate(doxy), is_intermediate(azi), is_intermediate(cipro)), na.rm = TRUE)
  )
}


# classify observed (phenotype) resistance from the free-text AMR_PHENOTYPE field - just presence/absence
# of the DOX/AZM/CIP abbreviations. No "partial" concept on this side - a phenotype call is either
# reported resistant or it isnt, theres no lab-testing convention here for intermediate.
classify_amr_resistance_phenotype <- function(phenotype_text) {
  has_dox <- grepl("DOX", phenotype_text, ignore.case = TRUE)
  has_azm <- grepl("AZM", phenotype_text, ignore.case = TRUE)
  has_cip <- grepl("CIP", phenotype_text, ignore.case = TRUE)
  tibble::tibble(
    full_resistant_count = rowSums(cbind(has_dox, has_azm, has_cip), na.rm = TRUE),
    partial_resistant_count = 0
  )
}


# single source of truth for the AMR resistance display text. takes each of the 3 frontline antibiotics individual genotype calls rather than the collapsed counts, so the label can name which antibiotic drove the score.
describe_amr_resistance <- function(doxy_status, azi_status, cipro_status, source) {
  # recycle source to match the status vectors length - callers usually pass a scalar source w/ per-isolate status vectors, and without this the length-1 source collapses every ifelse() below down to length 1.
  n <- max(length(doxy_status), length(azi_status), length(cipro_status), length(source))
  doxy_status <- rep_len(doxy_status, n)
  azi_status <- rep_len(azi_status, n)
  cipro_status <- rep_len(cipro_status, n)
  source <- rep_len(source, n)
  source_word <- case_when(
    source == "PREDICTED" ~ "predicted",
    source == "OBSERVED" ~ "observed",
    TRUE ~ NA_character_
  )
  # each full resistance call is worth 1 point & each partial/intermediate call 0.5, summed across the 3 frontline antibiotics.
  counts <- classify_amr_resistance_genotype(doxy_status, azi_status, cipro_status)
  score <- amr_resistance_score(counts$full_resistant_count, counts$partial_resistant_count)
  # per-antibiotic status word - full/partial/none, never a count, so nothing gets mistaken for a second score-like fraction.
  status_word <- function(x) {
    case_when(
      is.na(x) ~ "no data",
      toupper(x) == "RESISTANT" ~ "full",
      toupper(x) == "INTERMEDIATE" ~ "partial",
      toupper(x) == "NOT_FOUND" ~ "none",
      TRUE ~ "no data"
    )
  }
  breakdown <- paste0(
    "Doxycycline: ", status_word(doxy_status), ", ",
    "Azithromycin: ", status_word(azi_status), ", ",
    "Ciprofloxacin: ", status_word(cipro_status)
  )
  ifelse(
    is.na(source_word) | source == "NOT_AVAILABLE",
    "No Frontline AMR Score available (no AMR genotype data)",
    paste0("Frontline AMR Score: ", score, "/3 (", source_word, " resistance per antibiotic - ", breakdown, ")")
  )
}


# the Frontline AMR Score - use this exact name everywhere its shown to a reader, never a bare AMR score. objective 0-3 value from genotypic calls only, across just the 3 GTFCC frontline antibiotics (doxycycline, azithromycin, ciprofloxacin). each adds 1 point for full RESISTANT, 0.5 for INTERMEDIATE, 0 for NOT_FOUND. deliberately not a discrete status.
amr_resistance_score <- function(full_count, partial_count) {
  full_count + 0.5 * partial_count
}


# bands the continuous 0-3 score into the 4 legend groups for colouring & counting. the exact full/partial breakdown stays in AMR_RESISTANCE_LABEL - this is just for keeping the legend to a sensible no. of swatches.
amr_resistance_band <- function(score) {
  case_when(
    is.na(score) ~ NA_character_,
    score >= 3 ~ "3",
    score >= 2 ~ "2",
    score >= 1 ~ "1",
    TRUE ~ "0"
  )
}


# what each exact Frontline AMR Score means in terms of the (full, partial) antibiotic combos that could produce it. only 7 possible values & several are genuinely ambiguous - 1.0 could be full to 1 or partial to 2, 1.5 could be full+partial to 2 or partial to all 3, 2.0 could be full to 2 or full to 1 plus partial to 2. only 0, 0.5, 2.5 & 3 are unambiguous, so this hedges w/ or rather than picking one. source-neutral, since every caller adds its own verb.
AMR_SCORE_DESCRIPTIONS <- c(
  "3"   = "resistance to all 3 frontline antibiotics",
  "2.5" = "resistance to 2 of the 3 frontline antibiotics, plus partial resistance to the 3rd",
  "2"   = "resistance equivalent to full resistance to 2 of the 3 frontline antibiotics (either full resistance to 2, or full resistance to 1 plus partial resistance to the other 2)",
  "1.5" = "resistance equivalent to full resistance to 1 of the 3 frontline antibiotics plus partial resistance to a 2nd (either that, or partial resistance to all 3)",
  "1"   = "resistance equivalent to full resistance to 1 of the 3 frontline antibiotics (either full resistance to 1, or partial resistance to 2)",
  "0.5" = "partial resistance to exactly 1 of the 3 frontline antibiotics",
  "0"   = "no frontline resistance, full or partial"
)


# single source of truth for how many isolates scored what - anywhere that narrates score counts should come through here rather than re-deriving band counts locally. one row per distinct score present, descending, w/ its count & description text. NA (no genotype data) isolates are dropped.
describe_amr_score_breakdown <- function(scores) {
  present <- scores[!is.na(scores)]
  if (length(present) == 0) {
    return(tibble::tibble(score = numeric(0), count = integer(0), description = character(0)))
  }
  tab <- table(present)
  tibble::tibble(
    score = as.numeric(names(tab)),
    count = as.integer(tab)
  ) %>%
    dplyr::arrange(dplyr::desc(score)) %>%
    dplyr::mutate(description = AMR_SCORE_DESCRIPTIONS[as.character(score)])
}


# true continuous gradient over the 0-3 score, same colorNumeric() mechanism as the SNP-distance lines on the map. viridis is deliberately a different palette member so the 2 gradients never look confusable on one map. works for per-point colouring & as the pal= arg to addLegend(). neutral grey is kept for no data so it never reads as confirmed zero resistance.
amr_resistance_colour <- leaflet::colorNumeric("viridis", domain = c(0, 3), na.color = "#9E9E9E")


# 4 discrete swatches sampled from the gradient above at each whole number, for the few places that need a fixed small colour set rather than the true gradient.
AMR_RESISTANCE_COLOURS <- c(
  "0" = amr_resistance_colour(0),
  "1" = amr_resistance_colour(1),
  "2" = amr_resistance_colour(2),
  "3" = amr_resistance_colour(3),
  "NOT_AVAILABLE" = "#9E9E9E"
)


# resolve AMR resistance for a metadata dataframe inside the report templates. server.R works out AMR_RESISTANCE_SCORE/LABEL/SOURCE from genotype data before the report gets it, so normally they already exist. this is the one place every Rmd reads from, so theres a single source of truth rather than duplicated logic per template.
#
# the main AMR display is genotype (PREDICTED) only. phenotype data is never used here & never overrides a genotype call - its kept for the separate concordance check. an isolate w/ phenotype but no genotype data gets NOT_AVAILABLE, same as one w/ neither.
resolve_amr_resistance <- function(df) {
  if (is.null(df)) return(df)
  # look for an existing AMR_RESISTANCE_SCORE column, case-insensitively (set upstream by server.R from genotype data only).
  score_col <- names(df)[toupper(names(df)) == "AMR_RESISTANCE_SCORE"]
  if (length(score_col) > 0) {
    score_col <- score_col[1]
    message("resolve_amr_resistance: using existing genotype-derived column '", score_col, "'")
    if (score_col != "AMR_RESISTANCE_SCORE") {
      df <- df %>% rename(AMR_RESISTANCE_SCORE = !!sym(score_col))
    }
    df$AMR_RESISTANCE_SCORE <- as.numeric(df$AMR_RESISTANCE_SCORE)
    if (!"AMR_RESISTANCE_LABEL" %in% names(df)) {
      df$AMR_RESISTANCE_LABEL <- NA_character_
    }
    if (!"AMR_RESISTANCE_SOURCE" %in% names(df)) {
      df$AMR_RESISTANCE_SOURCE <- ifelse(is.na(df$AMR_RESISTANCE_SCORE), NA_character_, "PREDICTED")
    }
  } else {
    df$AMR_RESISTANCE_SCORE <- NA_real_
    df$AMR_RESISTANCE_LABEL <- NA_character_
    df$AMR_RESISTANCE_SOURCE <- NA_character_
  }
  # anything without a genotype-derived source at this point has no AMR data to show here.
  still_missing <- is.na(df$AMR_RESISTANCE_SOURCE)
  if (any(still_missing)) {
    df$AMR_RESISTANCE_SCORE[still_missing] <- NA_real_
    df$AMR_RESISTANCE_LABEL[still_missing] <- "No Frontline AMR Score available (no AMR genotype data)"
    df$AMR_RESISTANCE_SOURCE[still_missing] <- "NOT_AVAILABLE"
  }
  if (all(df$AMR_RESISTANCE_SOURCE == "NOT_AVAILABLE")) {
    message("resolve_amr_resistance: no AMR data found for any isolate, marking AMR_RESISTANCE_SOURCE as NOT_AVAILABLE")
  }
  df
}


# build the per-isolate Frontline AMR Score table straight from the antibiotics export.
#
# server.R computes these exact numbers in calculate_amr_risk_from_profile() (which now calls this
# function, so there is only one implementation), but it then left_joins them onto the private
# metadata - so a score only survives for isolates the metadata happens to cover. The private
# metadata is the users own file rather than a Pathogenwatch export, and can legitimately describe
# fewer isolates than were actually sequenced; Antibiotics.csv covers every analysed isolate. Any
# report sentence counting isolates by score should therefore resolve against this table, not
# against whatever the metadata join left behind. Uses the shared primitives
# (classify_amr_resistance_genotype / amr_resistance_score / describe_amr_resistance) rather than
# re-deriving anything, so a score built here is identical to the metadata-attached one.
build_frontline_score_table <- function(amr_data, name_col = NULL) {
  if (is.null(amr_data) || nrow(amr_data) == 0) return(NULL)
  pick <- function(aliases) {
    hit <- which(tolower(names(amr_data)) %in% aliases)
    if (length(hit) == 0) NULL else names(amr_data)[hit[1]]
  }
  # callers that have already resolved the isolate-name column pass it in, so this cannot pick a
  # different column from the one they are about to join on.
  if (is.null(name_col) || !name_col %in% names(amr_data)) name_col <- find_name_column(amr_data)
  if (is.null(name_col)) name_col <- pick(c("genome name", "genome.name", "genome_name", "name", "isolate", "id"))
  doxy_col  <- pick(c("doxycycline", "dox", "doxy"))
  azi_col   <- pick(c("azithromycin", "azm", "azi"))
  cipro_col <- pick(c("ciprofloxacin", "cip", "cipro"))
  if (is.null(name_col) || is.null(doxy_col) || is.null(azi_col) || is.null(cipro_col)) return(NULL)
  counts <- classify_amr_resistance_genotype(amr_data[[doxy_col]], amr_data[[azi_col]], amr_data[[cipro_col]])
  data.frame(
    NAME = as.character(amr_data[[name_col]]),
    AMR_RESISTANCE_SCORE = amr_resistance_score(counts$full_resistant_count, counts$partial_resistant_count),
    AMR_RESISTANCE_LABEL = describe_amr_resistance(amr_data[[doxy_col]], amr_data[[azi_col]], amr_data[[cipro_col]], "PREDICTED"),
    stringsAsFactors = FALSE
  )
}


# resolve Frontline AMR Scores for a named set of isolates, and report plainly how many of them
# could not be scored at all.
#
# The reports narrate these scores over a set chosen elsewhere - usually the isolates meeting the
# GTFCC definition, which is derived from the 32-row typing/virulence exports. Filtering the
# metadata to that set silently drops any isolate the metadata does not cover, so the sentence ends
# up reporting on a smaller set than its own lead-in claims ("Of the 23 isolates meeting the GTFCC
# definition ... a Frontline AMR Score of 1.5/3 for 20 isolates"). Resolving against the antibiotics
# export instead scores every analysed isolate, and n_unscored is returned so a caller can state a
# genuine gap rather than quietly shrinking its own denominator.
resolve_frontline_scores <- function(isolate_names, amr_data = NULL, metadata = NULL) {
  isolate_names <- unique(as.character(isolate_names[!is.na(isolate_names)]))
  if (length(isolate_names) == 0) {
    return(list(scores = numeric(0), n_requested = 0L, n_scored = 0L,
                n_unscored = 0L, unscored = character(0)))
  }
  scores <- stats::setNames(rep(NA_real_, length(isolate_names)), isolate_names)
  # preferred source: the antibiotics export, which covers every analysed isolate.
  tbl <- build_frontline_score_table(amr_data)
  if (!is.null(tbl)) {
    idx <- match(isolate_names, tbl$NAME)
    scores[!is.na(idx)] <- tbl$AMR_RESISTANCE_SCORE[idx[!is.na(idx)]]
  }
  # fallback for anything still unresolved: the score server.R attached to the metadata.
  if (anyNA(scores) && !is.null(metadata)) {
    meta_name_col <- find_name_column(metadata)
    score_col <- names(metadata)[toupper(names(metadata)) == "AMR_RESISTANCE_SCORE"]
    if (!is.null(meta_name_col) && length(score_col) > 0) {
      missing_mask <- is.na(scores)
      idx <- match(names(scores)[missing_mask], as.character(metadata[[meta_name_col]]))
      scores[missing_mask] <- suppressWarnings(as.numeric(metadata[[score_col[1]]][idx]))
    }
  }
  list(
    scores      = scores,
    n_requested = length(isolate_names),
    n_scored    = sum(!is.na(scores)),
    n_unscored  = sum(is.na(scores)),
    unscored    = names(scores)[is.na(scores)]
  )
}


# get template path.
get_template_path <- function(template_name) {
  # try these locations in order:
  possible_paths <- c(
    file.path(getwd(), "report_templates", template_name),  
    file.path(getwd(), template_name),                    
    template_name                                         
  )
  message("Checking template paths:")
  for (p in possible_paths) {
    message(paste(" -", p, "exists:", file.exists(p)))
  }
  # return 1st path that exists.
  for (path in possible_paths) {
    if (file.exists(path)) {
      message(paste("Using template:", path))
      return(path)
    }
  }
  message("WARNING: No template found!")
  return(NULL)  # return a NULL instead of a path that doesnt exist.
}


# function to handle file classification (UPDATED FOLLOWING PATHOGENWATCH UPDATE 06/05/2026).
classify_uploaded_files <- function(file_list) {
  # this function takes the uploaded files and matches them to expected file types based on
  # filename patterns from your Pathogenwatch analysis. Private isolate metadata
  # is not pattern-matched directly - instead it is inferred at the end from whatever file
  # remains unmatched once all other known file types have been accounted for.
  classifications <- list()
  unmatched_files <- list()
  # patterns are matched case-sensitively so Pathogenwatchs capital-M Metadata.csv export cant match a users private metadata file.
  file_patterns <- list(
    # contextual tree metadata comes from Pathogenwatch with a 'pathogenwatch-' prefix and ends in '-metadata.csv'. must be checked first so it doesn't get swept up by anything else.
    "tree_metadata" = list(
      patterns = c("^Metadata(\\(\\d+\\))?\\.csv$"),
      description = "Tree Metadata (Contextual)"
    ),
    # AMR antibiotic resistance calls per isolate - exported as 'Antibiotics.csv'.
    "amr" = list(
      patterns = c("^Antibiotics(\\(\\d+\\))?\\.csv$"),
      description = "AMR Profile (Antibiotics)"
    ),
    # PlasmidFinder replaces Inctyper - comes from Pathogenwatch with a 'pathogenwatch-' prefix.
    "df_inctyper" = list(
      patterns = c("^pathogenwatch-.*-plasmidfinder\\.csv$"),
      description = "PlasmidFinder"
    ),
    # MLST results - exported by Pathogenwatch with a 'pathogenwatch-' prefix and '-mlst.csv' suffix.
    "df_mlst" = list(
      patterns = c("^pathogenwatch-.*-mlst\\.csv$"),
      description = "MLST"
    ),
    # AMR resistance genes detected per isolate - exported as 'Genes.csv'.
    "amr_genes" = list(
      patterns = c("^Genes(\\(\\d+\\))?\\.csv$"),
      description = "AMR Genes"
    ),
    # AMR-associated SNP variants - exported as 'AMR Variants.csv'.
    "snp_data" = list(
      patterns = c("^AMR Variants(\\(\\d+\\))?\\.csv$"),
      description = "AMR Variants"
    ),
    # pairwise SNP difference matrix - filename includes 'difference-matrix-' with a hash suffix.
    "snp_matrix" = list(
      patterns = c("^difference-matrix-.*\\.csv$"),
      description = "Difference Matrix"
    ),
    # pairwise score matrix - filename includes 'score-matrix-' with a hash suffix.
    "score_matrix" = list(
      patterns = c("^score-matrix-.*\\.csv$"),
      description = "Score Matrix"
    ),
    # assembly quality statistics - exported as 'Assembly stats.csv'.
    "df_stats" = list(
      patterns = c("^Assembly stats(\\(\\d+\\))?\\.csv$"),
      description = "Assembly Stats"
    ),
    # isolate typing (lineage, serogroup, MLST profile etc.) - exported as 'Typing.csv'.
    "df_typing" = list(
      patterns = c("^Typing(\\(\\d+\\))?\\.csv$"),
      description = "Isolate Typing"
    ),
    # virulence gene presence/absence - exported as 'Virulence.csv'.
    "vir" = list(
      patterns = c("^Virulence(\\(\\d+\\))?\\.csv$"),
      description = "Virulence"
    ),
    # phylogenetic tree - still a .nwk file from Pathogenwatch.
    "tree" = list(
      patterns = c(".*\\.nwk$"),
      description = "Phylogenetic Tree"
    )
  )
  # go through each uploaded file and try to match it.
  for (i in seq_along(file_list$name)) {
    filename <- file_list$name[i]  # preserve original case - matching is now case-sensitive
    matched <- FALSE
    # try to match against each pattern in priority order.
    for (file_type in names(file_patterns)) {
      # skip if this file type already has a match.
      if (file_type %in% names(classifications)) {
        next
      }
      patterns <- file_patterns[[file_type]]$patterns
      for (pattern in patterns) {
        # case-sensitive matching is intentional - its what separates Pathogenwatchs capital-M Metadata.csv from a private metadata file.
        if (grepl(pattern, filename, ignore.case = FALSE)) {
          classifications[[file_type]] <- list(
            file_index = i,
            filename = file_list$name[i],
            datapath = file_list$datapath[i],
            size = file_list$size[i],
            description = file_patterns[[file_type]]$description
          )
          matched <- TRUE
          message(paste("Matched", file_list$name[i], "to", file_type, "using pattern:", pattern))
          break
        }
      }
      if (matched) break
    }
    # if we couldn't match this file, hold it as a candidate for the private metadata inference step below.
    if (!matched) {
      message(paste("No match found for:", file_list$name[i], "- holding as unmatched"))
      unmatched_files[[length(unmatched_files) + 1]] <- list(
        filename = file_list$name[i],
        datapath = file_list$datapath[i],
        size = file_list$size[i]
      )
    }
  }
  # private metadata inference step.
  # if exactly one unmatched file is left & it isnt Pathogenwatchs capital-M Metadata.csv, treat it as the users private metadata whatever its called. if 2 or more are unmatched we cant safely guess, so leave them - dropping them in one at a time usually sorts it.
  is_pathogenwatch_metadata <- function(fname) {
    grepl("^Metadata(\\(\\d+\\))?\\.csv$", fname, ignore.case = FALSE)
  }
  if (length(unmatched_files) == 1 &&
      !is_pathogenwatch_metadata(unmatched_files[[1]]$filename) &&
      !"df_metadata" %in% names(classifications)) {
    inferred <- unmatched_files[[1]]
    classifications[["df_metadata"]] <- list(
      file_index = NA,
      filename = inferred$filename,
      datapath = inferred$datapath,
      size = inferred$size,
      description = "Private Isolate Metadata (inferred)"
    )
    message(paste(
      "Inferred", inferred$filename,
      "as private isolate metadata (only unmatched file after all other types accounted for)"
    ))
    unmatched_files <- list()  # clear - it has been claimed
  } else if (length(unmatched_files) > 1) {
    message(paste(
      length(unmatched_files),
      "unmatched files remain - cannot safely infer private metadata.",
      "Try dropping them into the Smart Upload box one at a time instead."
    ))
  }
  return(list(
    matched = classifications,
    unmatched = unmatched_files
  ))
}


# function to check if all required files for a report are present - really all files are required to generate reports. This is a function we kept in just so users make sure to upload all files.
check_required_files <- function(values, report_type) {
  # Base required files for all report types.
  required <- c("tree", "tree_metadata", "df_metadata")
  # Additional requirements for level 2 and level 1 reports.
  if (report_type == "level2" || report_type == "level1") {
    required <- c(required, "amr", "vir", "snp_matrix", "df_typing")
  }
  if (report_type == "level1") {
    required <- c(required, "df_stats", "df_mlst", "score_matrix")
  }
  # Walk the list and collect anything missing.
  missing <- character(0)
  for (file in required) {
    if (is.null(values[[file]])) {
      missing <- c(missing, file)
    }
  }
  return(list(
    complete = length(missing) == 0,
    missing  = missing
  ))
}


# --------------------------------------------------------------------
#
# AMR controlled vocabulary - phenotype/genotype concordance feature
#
# phenotype data arrives as a free-text comma-separated list of antibiotic abbreviations (e.g. "DOX, CIP, AZM"), one entry per resistant antibiotic.
# Genotype data arrives as one column per antibiotic in the Pathogenwatch Antibiotics.csv, using the full antibiotic name as the column header.
# This table bridges the two so the concordance check can compare like with like.
#
# Columns:
# abbr - short code used in AMR_PHENOTYPE / AMR_PHENOTYPE_TESTED
# full_name - matches the column header in Pathogenwatch Antibiotics.csv
# class - antibiotic class for grouping in the concordance report
AMR_VOCAB <- tibble::tribble(
  ~abbr, ~full_name,                       ~class,
  "AMP", "Ampicillin",                     "Beta-Lactams",
  "ANT", "Antiseptic",                     "Disinfectants/Antiseptics",
  "AZM", "Azithromycin",                   "Macrolides",
  "CAZ", "Ceftazidime",                    "Extended Spectrum Beta-Lactams",
  "CBP", "Carbapenems",                    "Carbapenems",
  "CEP", "Broad-Spectrum Cephalosporins",  "Broad-Spectrum Cephalosporins",
  "CHL", "Chloramphenicol",                "Phenicols",
  "CIP", "Ciprofloxacin",                  "Fluoroquinolones",
  "CRO", "Ceftriaxone",                    "Extended-Spectrum Beta-Lactams",
  "CTX", "Cefotaxime",                     "Extended-Spectrum Beta-Lactams",
  "DOX", "Doxycycline",                    "Tetracyclines",
  "ERY", "Erythromycin",                   "Macrolides",
  "FEP", "Cefepime",                       "Extended Spectrum Beta-Lactams",
  "FZL", "Furazolidone",                   "Nitrofurans",
  "MEM", "Meropenem",                      "Carbapenems",
  "NAL", "Nalidixic acid",                 "Fluoroquinolones",
  "NFT", "Nitrofurantoin",                 "Nitrofurans",
  "RIF", "Rifampicin",                     "Rifamycin",
  "SSS", "Sulfamethoxazole",               "Sulfonamides",
  "SSX", "Sulfisoxazole",                  "Sulfonamides",
  "STM", "Streptomycin",                   "Aminoglycosides",
  "SXT", "Co-trimoxazole",                 "Folate Pathway Inhibitors",
  "TCY", "Tetracycline",                   "Tetracyclines",
  "TMP", "Trimethoprim",                   "Diaminopyrimidine"
) %>%
  dplyr::distinct(abbr, .keep_all = TRUE)


# common clinical abbreviations that real metadata uses but which differ from the canonical AMR_VOCAB codes above. we translate these to the canonical abbr before matching, so a phenotype field of "TET" is recognised as tetracycline (TCY)
# instead of being silently binned. left side is what people write, right side is the AMR_VOCAB abbr - add new synonyms here as they turn up.
AMR_ALIASES <- c(
  "TET" = "TCY",   
  "TE"  = "TCY",
  "COT" = "SXT",   
  "TS"  = "SXT",
  "E"   = "ERY"   
)


# The standard frontline panel - what we assume was tested if the user has provided an AMR_PHENOTYPE column but no AMR_PHENOTYPE_TESTED column.
# Aligned with the GTFCC-recommended frontline drugs that drive the AMR_RESISTANCE_SCORE classification.
AMR_FRONTLINE_PANEL <- c("DOX", "AZM", "CIP")


# Parse a free-text phenotype field into a vector of valid antibiotic abbreviations. Real-world data is messy: users write "DOX,CIP", "DOX/CIP",
# "DOX|CIP", "Dox, Cip", "DOX CIP AZM", "R-DOX, R-CIP", etc... We split on any common separator, normalise to uppercase, strip prefixes like "R-" or "R/",
# and match against AMR_VOCAB. Tokens that dont match the controlled vocabulary are returned separately so the report can flag them rather than
# silently dropping them.
#
# Returns a list with two slots:
# matched - character vector of valid abbreviations found
# unmatched - character vector of tokens we couldnt recognise (warnings)
parse_phenotype_field <- function(field_value) {
  # Empty / NA input - no resistance information, no warnings.
  if (is.null(field_value) || is.na(field_value) || nchar(trimws(field_value)) == 0) {
    return(list(matched = character(0), unmatched = character(0)))
  }
  # Split on any of: comma, semicolon, pipe, forward-slash, whitespace.
  # Multiple consecutive separators collapse to one split.
  tokens <- strsplit(as.character(field_value), "[,;/|\\s]+", perl = TRUE)[[1]]
  # Strip any leading "R-", "R/", "R:" that users sometimes prepend, then uppercase. Empty tokens (from trailing separators) get dropped.
  tokens <- toupper(trimws(tokens))
  tokens <- sub("^R[-/:]?", "", tokens)
  tokens <- tokens[nchar(tokens) > 0]
  if (length(tokens) == 0) {
    return(list(matched = character(0), unmatched = character(0)))
  }
  # map any known synonyms onto their canonical code (e.g. TET -> TCY) before we decide whats valid, so differently-abbreviated agents are not thrown away as unrecognised.
  aliased <- AMR_ALIASES[tokens]
  tokens  <- unname(ifelse(is.na(aliased), tokens, aliased))
  # Bucket tokens into known vs unknown.
  is_valid <- tokens %in% AMR_VOCAB$abbr
  list(
    matched   = unique(tokens[is_valid]),
    unmatched = unique(tokens[!is_valid])
  )
}


# Build the per-isolate, per-antibiotic concordance table.
#
# Inputs:
# amr_data - Pathogenwatch Antibiotics.csv contents (one column per antibiotic, values RESISTANT/INTERMEDIATE/NOT_FOUND).
# metadata - private metadata containing AMR_PHENOTYPE and optionally AMR_PHENOTYPE_TESTED.
# pheno_col - name of the phenotype column in metadata.
# tested_col - name of the tested-panel column in metadata, or NULL if not provided (in which case AMR_FRONTLINE_PANEL is the
# assumed test panel for every isolate).
#
# Returns a long-form tibble: one row per isolate per antibiotic that was either phenotyped or genotyped, with columns:
# isolate, abbr, full_name, class, phenotype_call (R/S/NT), genotype_call (Resistant/Intermediate/Not found/Absent from panel), category, notes
#
# 'category' is the seven-state concordance label discussed in the design:
# Concordant R, Concordant S, Phenotype-only R, Genotype-only R,
# Concordant (R/I), Possible discordance (S/I), Untested.
#
# 'notes' flags known silent-gene scenarios (currently just catB9 + CHL).
build_concordance_table <- function(amr_data, metadata,
                                    pheno_col, tested_col = NULL) {
  if (is.null(amr_data) || is.null(metadata) || is.null(pheno_col)) {
    return(NULL)
  }
  # 1) Identify the isolate-name columns to join on The AMR file and metadata may use different names for the same column
  # (genome name / name / NAME / etc.), so do a permissive lookup on both.
  pick_name_col <- function(df) {
    candidates <- c("name", "NAME", "Name",
                    "genome_name", "Genome Name", "Genome.Name", "genome.name",
                    "isolate", "Isolate", "ID", "id")
    for (cand in candidates) {
      if (cand %in% names(df)) return(cand)
    }
    NULL
  }
  amr_name_col  <- pick_name_col(amr_data)
  meta_name_col <- pick_name_col(metadata)
  if (is.null(amr_name_col) || is.null(meta_name_col)) {
    message("build_concordance_table: cannot find isolate-name column in one of the inputs")
    return(NULL)
  }
  # 2) build the genotype side as a long-form table
  # strip Pathogenwatchs "antibiotics/" prefix from column headers, match remaining headers against AMR_VOCAB$full_name, and pivot to long form.
  amr_long <- amr_data
  names(amr_long) <- sub("^antibiotics/", "", names(amr_long), ignore.case = TRUE)
  # match headers to AMR_VOCAB ignoring case, as Pathogenwatch's capitalisation can differ from ours (e.g. "Co-Trimoxazole" vs "Co-trimoxazole").
  vocab_idx <- match(tolower(names(amr_long)), tolower(AMR_VOCAB$full_name))
  names(amr_long)[!is.na(vocab_idx)] <- AMR_VOCAB$full_name[vocab_idx[!is.na(vocab_idx)]]
  geno_cols <- intersect(names(amr_long), AMR_VOCAB$full_name)
  if (length(geno_cols) == 0) {
    message("build_concordance_table: no recognised antibiotic columns in AMR data")
    return(NULL)
  }
  geno_long <- amr_long %>%
    dplyr::select(dplyr::all_of(c(amr_name_col, geno_cols))) %>%
    tidyr::pivot_longer(cols = -dplyr::all_of(amr_name_col),
                        names_to  = "full_name",
                        values_to = "genotype_call_raw") %>%
    dplyr::rename(isolate = !!amr_name_col) %>%
    dplyr::left_join(AMR_VOCAB, by = "full_name") %>%
    # tidy up the values into a stable vocabulary.
    dplyr::mutate(
      genotype_call = dplyr::case_when(
        toupper(as.character(genotype_call_raw)) == "RESISTANT"    ~ "Resistant",
        toupper(as.character(genotype_call_raw)) == "INTERMEDIATE" ~ "Intermediate",
        toupper(as.character(genotype_call_raw)) == "NOT_FOUND"    ~ "Not found",
        TRUE                                                       ~ NA_character_
      )
    ) %>%
    dplyr::select(isolate, abbr, full_name, class, genotype_call)
  # 2b) make a Co-trimoxazole (SXT) genotype call from its 2 constituent components, for older files that dont report Co-trimoxazole directly.
  sxt_from_components <- FALSE
  if (!("Co-trimoxazole" %in% geno_cols) &&
      all(c("Sulfamethoxazole", "Trimethoprim") %in% geno_cols)) {
    component_call <- function(x) {
      dplyr::case_when(
        toupper(as.character(x)) == "RESISTANT"    ~ "Resistant",
        toupper(as.character(x)) == "INTERMEDIATE" ~ "Intermediate",
        toupper(as.character(x)) == "NOT_FOUND"    ~ "Not found",
        TRUE                                       ~ NA_character_
      )
    }
    sxt_combined <- amr_long %>%
      dplyr::select(dplyr::all_of(c(amr_name_col, "Sulfamethoxazole", "Trimethoprim"))) %>%
      dplyr::rename(isolate = !!amr_name_col) %>%
      dplyr::mutate(
        sss_call = component_call(Sulfamethoxazole),
        tmp_call = component_call(Trimethoprim),
        genotype_call = dplyr::case_when(
          is.na(sss_call) | is.na(tmp_call) ~ NA_character_,
          sss_call == "Not found" | tmp_call == "Not found" ~ "Not found",
          sss_call == "Resistant" & tmp_call == "Resistant" ~ "Resistant",
          TRUE ~ "Intermediate"
        ),
        abbr = "SXT",
        full_name = "Co-trimoxazole",
        class = "Folate Pathway Inhibitors"
      ) %>%
      dplyr::select(isolate, abbr, full_name, class, genotype_call)
    geno_long <- dplyr::bind_rows(geno_long, sxt_combined)
    sxt_from_components <- TRUE
  }
  # 3) build the phenotype side as a long-form table
  # For each isolate, parse AMR_PHENOTYPE into a list of resistant abbrs and (optionally) AMR_PHENOTYPE_TESTED into a list of tested abbrs. Then expand
  # to one row per (isolate, antibiotic) over the union of tested + genotyped antibiotics, with phenotype_call set to R/S/NT.
  meta_min <- metadata %>%
    dplyr::select(dplyr::all_of(c(meta_name_col, pheno_col,
                                  if (!is.null(tested_col)) tested_col else NULL))) %>%
    dplyr::rename(isolate = !!meta_name_col,
                  pheno_field = !!pheno_col)
  if (!is.null(tested_col)) {
    meta_min <- meta_min %>% dplyr::rename(tested_field = !!tested_col)
  } else {
    meta_min$tested_field <- NA_character_
  }
  parsed <- meta_min %>%
    dplyr::rowwise() %>%
    dplyr::mutate(
      pheno_parsed  = list(parse_phenotype_field(pheno_field)),
      tested_parsed = list(parse_phenotype_field(tested_field))
    ) %>%
    dplyr::ungroup()
  # tested set per isolate, in three cases:
  # explicit - the tested column exists and this isolate names at least one recognised antibiotic. Use it.
  # none_tested - the tested column exists but this isolate's cell is empty. The lab tested nothing for this isolate, so
  # assert nothing: an empty tested set makes every genotyped agent fall through to phenotype_call "NT" / category
  # "Untested", which summarise_concordance() then excludes from the scored stats.
  # assumed_frontline - no tested column at all, so fall back to the frontline panel for every isolate (documented behaviour).
  #
  # the none_tested case must be kept distinct from assumed_frontline. Collapsing the two (as this did before) fabricates "tested and susceptible" calls for isolates that were never tested, which then score as Concordant S or Genotype-only off the back of data that does not exist.
  tested_col_supplied <- !is.null(tested_col)
  resolve_tested_set <- function(pheno_parsed, tested_parsed) {
    resistant_abbrs <- pheno_parsed$matched
    if (length(tested_parsed$matched) > 0) {
      # sanity check: every resistant abbr should be in the tested set. If not, add it and let the caller surface it.
      list(abbrs = union(tested_parsed$matched, resistant_abbrs), source = "explicit")
    } else if (tested_col_supplied) {
      list(abbrs  = resistant_abbrs,
           source = if (length(resistant_abbrs) > 0) "inferred_from_phenotype" else "none_tested")
    } else {
      list(abbrs = union(AMR_FRONTLINE_PANEL, resistant_abbrs), source = "assumed_frontline")
    }
  }
  parsed <- parsed %>%
    dplyr::rowwise() %>%
    dplyr::mutate(tested_resolved = list(resolve_tested_set(pheno_parsed, tested_parsed))) %>%
    dplyr::ungroup()
  tested_source_by_isolate <- tibble::tibble(
    isolate       = parsed$isolate,
    tested_source = purrr::map_chr(parsed$tested_resolved, "source")
  )
  build_pheno_rows <- function(isolate, pheno_parsed, tested_resolved) {
    resistant_abbrs <- pheno_parsed$matched
    tested_abbrs    <- tested_resolved$abbrs
    # Build the row set: one row per tested antibiotic, plus any abbr thats in the genotype data but not in the tested set (those become NT).
    tibble::tibble(
      isolate        = isolate,
      abbr           = tested_abbrs,
      phenotype_call = dplyr::if_else(tested_abbrs %in% resistant_abbrs, "R", "S")
    )
  }
  pheno_long <- purrr::pmap_dfr(
    list(parsed$isolate, parsed$pheno_parsed, parsed$tested_resolved),
    build_pheno_rows
  )
  # 4) outer-join phenotype + genotype on (isolate, abbr).
  # outer join so we capture rows where only one side has data. Antibiotics that are genotyped but not phenotyped get phenotype_call = NT.
  joined <- dplyr::full_join(pheno_long, geno_long, by = c("isolate", "abbr")) %>%
    dplyr::mutate(
      phenotype_call = dplyr::coalesce(phenotype_call, "NT"),
      # Fill full_name / class from vocab when missing (rows that only have a phenotype call but no genotype column).
      full_name = dplyr::coalesce(full_name,
                                  AMR_VOCAB$full_name[match(abbr, AMR_VOCAB$abbr)]),
      class     = dplyr::coalesce(class,
                                  AMR_VOCAB$class[match(abbr, AMR_VOCAB$abbr)]),
      genotype_call = dplyr::coalesce(genotype_call, "Absent from panel")
    )
  # 5) derive the concordance category for each row...
  joined <- joined %>%
    dplyr::mutate(
      category = dplyr::case_when(
        phenotype_call == "NT"                                              ~ "Untested",
        phenotype_call == "R" & genotype_call == "Resistant"                ~ "Concordant R",
        phenotype_call == "S" & genotype_call == "Not found"                ~ "Concordant S",
        phenotype_call == "R" & genotype_call == "Not found"                ~ "Phenotype-only R",
        phenotype_call == "S" & genotype_call == "Resistant"                ~ "Genotype-only R",
        phenotype_call == "R" & genotype_call == "Intermediate"             ~ "Concordant (R/I)",
        phenotype_call == "S" & genotype_call == "Intermediate"             ~ "Possible discordance (S/I)",
        genotype_call == "Absent from panel"                                ~ "Not in genotype panel",
        TRUE                                                                ~ "Other"
      ),
      # hard-coded silent-gene notes. Extend this case_when as more known silent-gene scenarios are documented.
      notes = dplyr::case_when(
        abbr == "CHL" & category == "Genotype-only R" ~
          "Possible silent gene - see catB9 note in AMR Genes section",
        abbr == "SXT" & sxt_from_components & genotype_call != "Absent from panel" ~
          "Genotype call combines Pathogenwatch's separate Sulfamethoxazole + Trimethoprim predictions",
        TRUE ~ ""
      )
    ) %>%
    # attach each isolates tested-panel provenance. Carried through to the report so a reader can tell a real susceptibility result from an assumed one.
    dplyr::left_join(tested_source_by_isolate, by = "isolate") %>%
    dplyr::mutate(tested_source = dplyr::coalesce(tested_source, "unknown")) %>%
    dplyr::select(isolate, abbr, full_name, class,
                  phenotype_call, genotype_call, category, notes, tested_source)
  # hold onto any phenotype tokens that never matched the vocabulary so the report can warn about them rather than dropping them in silence ... a typo, or an agent we havent added to AMR_VOCAB yet.
  attr(joined, "unmatched_tokens") <- sort(unique(unlist(
    lapply(parsed$pheno_parsed, function(x) x$unmatched)
  )))
  joined
}


# compute summary counts from a concordance table for the report header box: returns a list of integers suitable for glue interpolation.
summarise_concordance <- function(concordance_df) {
  if (is.null(concordance_df) || nrow(concordance_df) == 0) {
    return(NULL)
  }
  # pairs we couldnt assess because the phenotype named an agent Pathogenwatch doesnt predict a genotype for.
  # kept out of the scored stats, but we report the count and which agents so theyre never invisible.
  no_geno <- concordance_df %>%
    dplyr::filter(category == "Not in genotype panel")
  not_assessable_agents <- paste(sort(unique(no_geno$full_name)), collapse = ", ")
  # pairs counted for concordance stats exclude Untested and Not in panel rows... (we dont have enough information to call those concordant or otherwise).
  scored <- concordance_df %>%
    dplyr::filter(!category %in% c("Untested", "Not in genotype panel"))
  total <- nrow(scored)
  # provenance of each isolates tested panel, so a report can disclose which calls rest on an assumption rather than a lab result. 
  src_col  <- if ("tested_source" %in% names(concordance_df)) concordance_df$tested_source else rep("unknown", nrow(concordance_df))
  n_iso_by <- function(df, srcs, s) dplyr::n_distinct(df$isolate[srcs == s])
  scored_src <- if ("tested_source" %in% names(scored)) scored$tested_source else rep("unknown", nrow(scored))
  provenance <- list(
    assumed_pairs        = sum(scored_src == "assumed_frontline"),
    assumed_isolates     = n_iso_by(scored, scored_src, "assumed_frontline"),
    inferred_isolates    = n_iso_by(scored, scored_src, "inferred_from_phenotype"),
    none_tested_isolates = n_iso_by(concordance_df, src_col, "none_tested")
  )
  if (total == 0) {
    return(c(list(total = 0, concordant = 0, pct = 0,
                  pheno_only = 0, geno_only = 0, partial = 0,
                  not_assessable = nrow(no_geno),
                  not_assessable_agents = not_assessable_agents,
                  # same basis as the main return below: isolates contributing a scored pair
                  n_isolates = dplyr::n_distinct(scored$isolate)),
             provenance))
  }
  concordant_n <- sum(scored$category %in% c("Concordant R", "Concordant S", "Concordant (R/I)"))
  list(
    total                 = total,
    concordant            = concordant_n,
    pheno_only            = sum(scored$category == "Phenotype-only R"),
    geno_only             = sum(scored$category == "Genotype-only R"),
    partial               = sum(scored$category == "Possible discordance (S/I)"),
    not_assessable        = nrow(no_geno),
    not_assessable_agents = not_assessable_agents,
    # isolates that actually contributed a scored pair, not every isolate in the table. An isolate whose AMR PHENOTYPE TESTED cell was empty appears here as all-Untested rows and contributes nothing, so
    # counting it would have the report claim "N pairs evaluated across 20 isolate(s)" when only 15 were.
    n_isolates            = dplyr::n_distinct(scored$isolate),
    pct                   = round(100 * concordant_n / total, 1)
  ) %>%
    c(provenance)
}


# display labels for the tested_source codes carried on the concordance table. Keyed by the internal code so a template never hardcodes the user-facing wording.
TESTED_SOURCE_LABELS <- c(
  explicit                = "Lab-specified",
  assumed_frontline       = "Assumed frontline",
  inferred_from_phenotype = "Inferred from phenotype",
  none_tested             = "None tested",
  unknown                 = "Unknown"
)


# one sentence disclosing how each isolates tested panel was arrived at, for the concordance summary boxes. Returns "" when every panel came from the users own AMR PHENOTYPE TESTED column and there is nothing to disclose.
describe_tested_provenance <- function(smry) {
  if (is.null(smry)) return("")
  n <- function(k) if (is.null(smry[[k]])) 0L else smry[[k]]
  parts <- character(0)
  if (n("assumed_pairs") > 0) {
    parts <- c(parts, glue::glue(
      "{n('assumed_pairs')} of the {n('total')} evaluated pair(s), across {n('assumed_isolates')} isolate(s), ",
      "assume the frontline panel ({paste(AMR_FRONTLINE_PANEL, collapse = ', ')}) was tested, because no ",
      "'AMR PHENOTYPE TESTED' column was supplied - susceptible calls for those agents are inferred, not lab-confirmed"
    ))
  }
  if (n("inferred_isolates") > 0) {
    parts <- c(parts, glue::glue(
      "{n('inferred_isolates')} isolate(s) had an empty 'AMR PHENOTYPE TESTED' cell but named resistant agents, ",
      "so their panel was taken to be just those agents"
    ))
  }
  if (n("none_tested_isolates") > 0) {
    parts <- c(parts, glue::glue(
      "{n('none_tested_isolates')} isolate(s) had no antimicrobials recorded as tested and are reported as ",
      "Untested throughout rather than assumed susceptible"
    ))
  }
  if (length(parts) == 0) return("")
  paste0("Test-panel provenance: ", paste(parts, collapse = "; "), ".")
}


# generate dynamic AMR summary.
generate_amr_summary <- function(amr_data) {
  if (is.null(amr_data) || nrow(amr_data) == 0) {
    return("No AMR data available.")
  }
  # Drop the isolate identifier column by name rather than by position. Here we just exclude any column whose name matches a known identifier pattern and keep everything else as antibiotic data.
  id_col_patterns <- c("genome name", "genome.name", "genome_name",
                       "genome id", "genome.id", "genome_id",
                       "library version", "library.version", "library_version",
                       "version", "name", "id")
  cols_to_keep <- !tolower(names(amr_data)) %in% id_col_patterns
  amr_cols <- amr_data[, cols_to_keep, drop = FALSE]
  # count RESISTANT, INTERMEDIATE, NOT_FOUND for each antimicrobial.
  amr_summary <- sapply(amr_cols, function(x) {
    table(factor(x, levels = c("RESISTANT", "INTERMEDIATE", "NOT_FOUND")))
  })
  # convert to a dataframe.
  amr_summary_df <- as.data.frame(t(amr_summary))
  amr_summary_df$antibiotic <- rownames(amr_summary_df)
  rownames(amr_summary_df) <- NULL
  # frontline antibiotics.
  first_line <- c("Doxycycline", "Azithromycin", "Ciprofloxacin")
  # function to highlight frontline drugs.
  highlight_abx <- function(names) {
    ifelse(names %in% first_line,
           glue("**{names}** *(frontline treatment)*"),
           names)
  }
  # build resistant sentence fragments - isolate/isolates & was/were are both dynamic on the count, not a static isolate(s) were.
  resist_rows <- amr_summary_df %>% filter(RESISTANT > 0)
  resist_text <- if (nrow(resist_rows) > 0) {
    resist_rows$antibiotic_fmt <- highlight_abx(resist_rows$antibiotic)
    resist_rows$isolate_word <- ifelse(resist_rows$RESISTANT == 1, "isolate", "isolates")
    resist_rows$verb_word <- ifelse(resist_rows$RESISTANT == 1, "was", "were")
    glue_data(resist_rows,
              "{RESISTANT} {isolate_word} {verb_word} resistant to {antibiotic_fmt}")
  } else {
    character(0)
  }
  # build intermediate sentence fragments (same pattern) - had doesnt change w/ count, so only the isolate/isolates word does.
  inter_rows <- amr_summary_df %>% filter(INTERMEDIATE > 0)
  inter_text <- if (nrow(inter_rows) > 0) {
    inter_rows$antibiotic_fmt <- highlight_abx(inter_rows$antibiotic)
    inter_rows$isolate_word <- ifelse(inter_rows$INTERMEDIATE == 1, "isolate", "isolates")
    glue_data(inter_rows,
              "{INTERMEDIATE} {isolate_word} had intermediate resistance to {antibiotic_fmt}")
  } else {
    character(0)
  }
  all_fragments <- c(resist_text, inter_text)
  if (length(all_fragments) == 0) {
    return("No resistance was detected in any of the isolates.")
  }
  sentence <- paste(all_fragments, collapse = ", ")
  return(glue("**AMR Summary:** {sentence}."))
}


# generate virulence summary.
generate_virulence_summary <- function(vir_data) {
  if (is.null(vir_data) || nrow(vir_data) == 0) {
    return("No virulence data available.")
  }
  vir_cols <- vir_data[, -1]
  summary_sentences <- list()
  for (gene in names(vir_cols)) {
    counts <- table(factor(vir_cols[[gene]], levels = c("Present", "Incomplete", "Not found")))
    parts <- c()
    if (!is.na(counts["Present"]) && counts["Present"] > 0) {
      parts <- c(parts, glue("{counts['Present']} present"))
    }
    if (!is.na(counts["Incomplete"]) && counts["Incomplete"] > 0) {
      parts <- c(parts, glue("{counts['Incomplete']} incomplete"))
    }
    if (!is.na(counts["Not found"]) && counts["Not found"] > 0) {
      parts <- c(parts, glue("{counts['Not found']} not found"))
    }
    summary_sentences[[gene]] <- glue("***{gene}***: {paste(parts, collapse = ', ')}")
  }
  return(paste(unlist(summary_sentences), collapse = "\n"))
}


# generate SNP clustering summary.
generate_snp_summary <- function(snp_matrix, threshold = 20) {
  if (is.null(snp_matrix) || nrow(snp_matrix) == 0) {
    return("No SNP data available.")
  }
  # convert it to long format.
  snp_long <- snp_matrix %>%
    rownames_to_column("Isolate1") %>%
    pivot_longer(-Isolate1, names_to = "Isolate2", values_to = "SNP_Distance") %>%
    filter(Isolate1 != Isolate2 & SNP_Distance < threshold)
  # deduplicate pairs (since A-B and B-A are the same pair).
  snp_long <- snp_long %>%
    rowwise() %>%
    mutate(pair_id = paste(sort(c(Isolate1, Isolate2)), collapse = "_")) %>%
    ungroup() %>%
    distinct(pair_id, .keep_all = TRUE) %>%
    select(-pair_id)
  # count the close pairs.
  n_close_pairs <- nrow(snp_long)
  # analyse the SNP distances.
  if (n_close_pairs > 0) {
    min_snp <- min(snp_long$SNP_Distance, na.rm = TRUE)
    max_snp <- max(snp_long$SNP_Distance, na.rm = TRUE)
    mean_snp <- mean(snp_long$SNP_Distance, na.rm = TRUE)
    snp_diversity <- case_when(
      max_snp - min_snp < 5 ~ "very low",
      max_snp - min_snp < 10 ~ "low",
      max_snp - min_snp < 15 ~ "moderate",
      max_snp - min_snp < 20 ~ "high",
      TRUE ~ "very high"
    )
    summary <- glue(
      "**SNP Summary:** A total of {n_close_pairs} unique closely related isolate pairs (SNP < {threshold}) were detected.\n\n",
      "**SNP Range:** Pairwise SNP distances range from {min_snp} to {max_snp} (mean: {round(mean_snp, 1)}), ",
      "reflecting {snp_diversity} genetic diversity among isolates."
    )
  } else {
    summary <- glue("**SNP Summary:** No closely related isolate pairs (SNP < {threshold}) were detected.")
  }
  return(summary)
}


# generate AMR resistance stratification summary.
generate_amr_risk_summary <- function(metadata) {
  if (is.null(metadata) || nrow(metadata) == 0) {
    return("No Frontline AMR Score available.")
  }
  # resolve resistance score/label/source if not already present, using the shared helper.
  if (!"AMR_RESISTANCE_SCORE" %in% names(metadata)) {
    metadata <- resolve_amr_resistance(metadata)
  }
  if (all(is.na(metadata$AMR_RESISTANCE_SCORE))) {
    return("No Frontline AMR Score available (no AMR genotype data found).")
  }
  metadata$AMR_RESISTANCE_BAND <- amr_resistance_band(metadata$AMR_RESISTANCE_SCORE)
  # source verb for prose - use whichever source is present. datasets shouldnt mix, but fall back to
  # a generic phrasing if they somehow do.
  sources_present <- unique(na.omit(metadata$AMR_RESISTANCE_SOURCE))
  source_verb <- if (length(sources_present) == 1 && sources_present == "OBSERVED") {
    "observed"
  } else if (length(sources_present) == 1 && sources_present == "PREDICTED") {
    "predicted"
  } else {
    "observed or predicted"
  }
  # count isolates by resistance band.
  risk_counts <- metadata %>%
    count(AMR_RESISTANCE_BAND) %>%
    filter(!is.na(AMR_RESISTANCE_BAND))
  risk_sentences <- c()
  # resistant to all 3 frontline antibiotics.
  band_3 <- risk_counts %>% filter(AMR_RESISTANCE_BAND == "3") %>% pull(n)
  if (length(band_3) > 0 && band_3 > 0) {
    risk_sentences <- c(risk_sentences,
                        glue("**{band_3}** isolate(s) were {source_verb} to have resistance to all 3 frontline antibiotics (doxycycline, azithromycin, ciprofloxacin)"))
  }
  # resistant to 2 of 3, or partial resistance across all 3.
  band_2 <- risk_counts %>% filter(AMR_RESISTANCE_BAND == "2") %>% pull(n)
  if (length(band_2) > 0 && band_2 > 0) {
    risk_sentences <- c(risk_sentences,
                        glue("**{band_2}** isolate(s) were {source_verb} to have resistance to 2 of the 3 frontline antibiotics (including any partial resistance)"))
  }
  # resistant to 1 of 3, or partial resistance.
  band_1 <- risk_counts %>% filter(AMR_RESISTANCE_BAND == "1") %>% pull(n)
  if (length(band_1) > 0 && band_1 > 0) {
    risk_sentences <- c(risk_sentences,
                        glue("**{band_1}** isolate(s) were {source_verb} to have resistance to 1 of the 3 frontline antibiotics (including any partial resistance)"))
  }
  # band 0 (score < 1) is NOT the same as no resistance at all - a single partial call scores 0.5 & still falls under the <1 threshold. split genuinely-zero isolates from partial-only ones so this never claims no frontline resistance for an isolate that has a partial call.
  partial_only <- metadata %>% filter(AMR_RESISTANCE_BAND == "0" & AMR_RESISTANCE_SCORE > 0) %>% nrow()
  if (partial_only > 0) {
    risk_sentences <- c(risk_sentences,
                        glue("**{partial_only}** isolate(s) were {source_verb} to have partial resistance to 1 of the 3 frontline antibiotics (Frontline AMR Score 0.5/3)"))
  }
  zero_resistance <- metadata %>% filter(AMR_RESISTANCE_SCORE == 0) %>% nrow()
  if (zero_resistance > 0) {
    risk_sentences <- c(risk_sentences,
                        glue("**{zero_resistance}** isolate(s) were {source_verb} to have no frontline resistance, full or partial"))
  }
  # if theres specific locations, analyse by location.
  if ("isolation" %in% names(metadata) && any(!is.na(metadata$isolation))) {
    top_band_locations <- metadata %>%
      filter(AMR_RESISTANCE_BAND == "3" & !is.na(isolation)) %>%
      distinct(isolation) %>%
      pull(isolation)
    if (length(top_band_locations) > 0) {
      location_summary <- glue("Resistance to all 3 frontline antibiotics was detected in: **{paste(top_band_locations, collapse = ', ')}**")
      risk_sentences <- c(risk_sentences, location_summary)
    }
  }
  if (length(risk_sentences) == 0) {
    return("No AMR resistance classification was possible.")
  }
  return(paste(risk_sentences, collapse = ". "))
}


# function to find name columns.
find_name_column <- function(df) {
  possible_names <- c("NAME", "name", "Genome.Name", "Genome Name", "genome.name", "isolate", "id")
  for (name in possible_names) {
    if (name %in% names(df)) {
      return(name)
    }
  }
  return(NULL)
}


#  PopPUNK cluster analysis.
parse_poppunk_cluster <- function(cluster_value) {
  cluster_str <- as.character(cluster_value)
  if (is.na(cluster_str) || cluster_str == "" || cluster_str == "NA") {
    return(list(
      primary_cluster = NA,
      is_concatenated = FALSE,
      is_novel = FALSE,
      all_clusters = NA,
      confidence_level = "unknown",
      interpretation = "No cluster assignment"
    ))
  }
  # check if its a simple cluster (just "1" or "VC1").
  if (cluster_str %in% c("1", "VC1")) {
    return(list(
      primary_cluster = "1",
      is_concatenated = FALSE,
      is_novel = FALSE,
      all_clusters = c("1"),
      confidence_level = "high",
      interpretation = "Definitive 7PET"
    ))
  }
  # check for novel clusters (typically 1870, 1871, etc.).
  if (grepl("^[0-9]+$", cluster_str)) {
    cluster_num <- as.numeric(cluster_str)
    if (cluster_num >= 1870) {  # Pathogenwatch threshold for novel PopPUNK clusters.
      return(list(
        primary_cluster = cluster_str,
        is_concatenated = FALSE,
        is_novel = TRUE,
        all_clusters = c(cluster_str),
        confidence_level = "unknown",  # will be determined by supporting evidence.
        interpretation = "Novel PopPUNK cluster - requires supporting evidence assessment"
      ))
    }
  }
  # check for concatenated/merged clusters (contains underscores with multiple numbers).
  if (grepl("_", cluster_str)) {
    clusters <- strsplit(cluster_str, "_")[[1]]
    if ("1" %in% clusters) {
      other_clusters <- clusters[clusters != "1"]
      return(list(
        primary_cluster = "1",
        is_concatenated = TRUE,
        is_novel = FALSE,
        all_clusters = clusters,
        secondary_clusters = other_clusters,
        confidence_level = "moderate",
        interpretation = "Probable 7PET with quality concerns"
      ))
    } else {
      return(list(
        primary_cluster = clusters[1],
        is_concatenated = TRUE,
        is_novel = FALSE,
        all_clusters = clusters,
        confidence_level = "low",
        interpretation = "Non-7PET with multiple assignments"
      ))
    }
  }
  # non-7PET cluster.
  return(list(
    primary_cluster = cluster_str,
    is_concatenated = FALSE,
    is_novel = FALSE,
    all_clusters = c(cluster_str),
    confidence_level = ifelse(cluster_str == "1", "high", "low"),
    interpretation = ifelse(cluster_str == "1", "Definitive 7PET", "Non-7PET")
  ))
}


# GENO7PET SUBLINEAGE SUPPORT
#
# Geno7PET places an isolate WITHIN the 7PET lineage, whereas PopPUNK decides whether it belongs to 7PET at all. the 2 are computed independently, so the display helpers below dont re-derive a 7PET/non-7PET verdict of their own - enhanced_gtfcc_lineage_assessment() stays the single place that makes that call. these just format what the typing file already says.


# described lineages for each PopPUNK cluster Pathogenwatch can assign. single source of truth for the reference table printed in the Level 1 & 2 reports, & for the lineage name poppunk_lineage_label() appends in tooltips & map popups.
POPPUNK_LINEAGE_REFERENCE <- data.frame(
  cluster = c("1", "2", "7", "9", "13",
              "18", "21", "25", "39", "48",
              "49", "61", "75", "76", "106",
              "128", "166", "263", "276", "351",
              "352", "363", "364", "381", "382",
              "589", "604", "776", "786", "871",
              "883", "900", "1053", "1173", "1348",
              "1510", "1511", "1515", "1534", "1645",
              "1757"),
  lineage = c("7PET", "part of L3b", "part of L3b", "MX-2 / part of L3b", "Gulf Coast",
              "Classical", "part of L3b", "ELA-3 / part of L9", "part of L3b", "part of L3b",
              "MX-1", "part of L9", "part of ELA-1", "part of ELA-1", "part of L3b",
              "part of L9", "A1", "Sudan", "A3", "A2",
              "A4", "part of ELA-2", "ELA-4", "part of L9", "MX-3",
              "part of ELA-5", "part of L9", "part of L3b", "part of ELA-2", "part of ELA-2",
              "part of L3b", "part of ELA-5", "part of L9", "part of L3b", "part of L3b",
              "part of L3b", "part of L3b", "part of L3b", "part of ELA-2", "part of ELA-2",
              "part of ELA-2"),
  stringsAsFactors = FALSE
)


# reference set counts & literature correspondences for each Geno7PET class, from the Vibriowatch 6,014-genome reference set. drives both the reference table in the Level 1 report & the annotation appended to each isolates class in the tooltips.
GENO7PET_SUBLINEAGE_REFERENCE <- data.frame(
  class = c("1.0", "2.0", "3.1.0", "3.1.1.0", "3.1.1.1", "3.1.1.2.0", "3.1.1.2.1",
            "3.1.1.3", "3.1.1.4", "3.1.1.5", "3.1.2.0", "3.1.2.1.0", "3.1.2.1.1.0",
            "3.1.2.1.1.1", "3.1.2.2", "3.1.3", "3.1.4", "3.1.5"),
  n_genomes = c(547, 712, 38, 425, 315, 8, 98,
                156, 122, 8, 16, 391, 246,
                312, 110, 188, 313, 49),
  correspondence = c("wave 1",
                     "wave 2",
                     "basal and unplaced wave 3",
                     "basal and unplaced BD-1, including LAT3, BD-1.1",
                     "AFR13/T13 and close Asian relatives",
                     "basal and unplaced 3.1.1.2",
                     "AFR11/T11 and close Asian relatives",
                     "AFR14/T14 and BD1.2",
                     "AFR12/T12 and close Asian relatives",
                     "AFR15/T15 and close Asian relatives",
                     "basal and unplaced BD-2",
                     "basal and unplaced 3.1.2.1",
                     "basal and unplaced 3.1.2.1.1",
                     "BD-2a and BD-2b",
                     "BD-3",
                     "AFR9/T9 and close Asian relatives",
                     "AFR10/T10 and close Asian relatives",
                     "unnamed Asian sublineage"),
  stringsAsFactors = FALSE
)


# generic column finder that matches on .normalise_colname() keys rather than literal names, so a column survives clean_names(), the raw namespaced name & the canonical uppercase name alike.
.find_col_by_key <- function(df, keys) {
  if (is.null(df) || length(names(df)) == 0) return(NULL)
  col_keys <- .normalise_colname(names(df))
  for (key in keys) {
    hit <- which(col_keys == key)
    if (length(hit) > 0) return(names(df)[hit[1]])
  }
  NULL
}


# find the isolate identifier column in a typing-like dataframe, across the naming variants the app sees (raw Pathogenwatch, clean_names(), canonical uppercase).
.find_isolate_name_column <- function(df) {
  .find_col_by_key(df, c("NAME", "GENOME_NAME", "SAMPLE_NAME",
                         "ISOLATE", "ISOLATE_ID", "SAMPLE_ID", "ID"))
}


# find the PopPUNK lineage (VC) column in a typing-like dataframe.
find_poppunk_lineage_column <- function(df) {
  .find_col_by_key(df, c("VC", "TYPING_POPPUNK_LINEAGE", "POPPUNK_LINEAGE",
                         "POPPUNK_CLUSTER", "POPPUNK", "LINEAGE"))
}


# find the predicted serogroup column in a typing-like dataframe.
find_serogroup_column <- function(df) {
  .find_col_by_key(df, c("V_CHOLERAE_SEROGROUP", "TYPING_VISTA_SEROGROUP", "SEROGROUP"))
}


# which epidemic serogroup has this isolate been predicted as? returns O1, O139 or NA. has_epidemic_serogroup collapses the 2 into one flag, which is fine for the 7PET evidence score but not for reporting, where they need naming apart. the word-boundary match matters - a naive starts with O1 test reads O139 as O1.
.epidemic_serogroup_of <- function(values) {
  raw <- toupper(trimws(as.character(values)))
  ifelse(is.na(raw) | raw == "", NA_character_,
    ifelse(grepl("^O139\\b", raw), "O139",
      ifelse(grepl("^O1\\b", raw), "O1", NA_character_)))
}


# find the Geno7PET sublineage column in a typing-like dataframe. exact keys first, then a grepl() fallback for any unknown spelling ending in sublineage.
find_geno7pet_sublineage_column <- function(df) {
  exact <- .find_col_by_key(df, c("GENO7PET_SUBLINEAGE", "TYPING_GENO7PET_SUBLINEAGE",
                                  "GENO7PET", "SUBLINEAGE"))
  if (!is.null(exact)) return(exact)
  if (is.null(df) || length(names(df)) == 0) return(NULL)
  col_keys <- .normalise_colname(names(df))
  hit <- which(grepl("SUBLINEAGE", col_keys))
  if (length(hit) > 0) return(names(df)[hit[1]])
  NULL
}


# is this value effectively empty? Pathogenwatch writes several different placeholders.
.is_blank_value <- function(x) {
  is.na(x) | trimws(as.character(x)) %in% c("", "-", "NA", "N/A", "None", "null")
}


# what the Geno7PET result means depends entirely on the isolates PopPUNK cluster, & there are 3 genuinely different situations - conflating any 2 of them misreports the isolate:
#
#   SEVEN_PET  clean cluster 1. the genome is 7PET & the class is a real result.
#   NON_7PET   a clean non-1 cluster, or a merged cluster of non-1 clusters. not 7PET, so no 7PET sublineage - a positive finding. where the CSV carries a class code anyway its a by-product of the method & gets disregarded.
#   UNCERTAIN  a merged cluster containing 1 (e.g. 1_823_923), or a novel cluster. PopPUNK hasnt placed the genome in VC1, but hasnt placed it outside 7PET either - the classic older-ONT case. Pathogenwatch writes Not 7PET for these too, but passing that through would assert a non-pandemic finding the data doesnt support. reported as unclassifiable instead.
#
# separately, newer Pathogenwatch exports write "unclassifiable" for a clean cluster 1 genome that Geno7PET couldnt place in any sublineage. thats not a class, so its reported as Unclassifiable & counted apart from the assigned classes.
#
# NA comes back when theres no cluster assignment at all, in which case callers leave the raw value alone.
geno7pet_gate_status <- function(poppunk_values) {
  raw <- as.character(poppunk_values)
  if (length(raw) == 0) return(character(0))
  vapply(raw, function(value) {
    if (.is_blank_value(value)) return(NA_character_)
    cluster_info <- parse_poppunk_cluster(trimws(value))
    is_cluster_1 <- isTRUE(cluster_info$primary_cluster == "1")
    if (isTRUE(cluster_info$is_novel)) return("UNCERTAIN")
    # a merged cluster is only uncertain if cluster 1 is one of the possibilities - merged non-1 clusters (e.g. 9_12) are vague about which lineage, but not about being outside 7PET.
    if (isTRUE(cluster_info$is_concatenated)) return(if (is_cluster_1) "UNCERTAIN" else "NON_7PET")
    if (is_cluster_1) return("SEVEN_PET")
    "NON_7PET"
  }, character(1), USE.NAMES = FALSE)
}


# the 3 texts that stand in for a Geno7PET class when one cant be reported. named constants because the label function & the summary table both emit them & have to stay identical.
GENO7PET_NON_7PET_TEXT        <- "Not 7PET"
GENO7PET_UNCERTAIN_TEXT       <- "Unclassifiable (PopPUNK cluster is not VC1)"
GENO7PET_UNCLASSIFIABLE_TEXT  <- "Unclassifiable"


# does the Geno7PET column read "unclassifiable" (Pathogenwatch's value for a VC1 genome Geno7PET couldnt place)?
.is_geno7pet_unclassifiable <- function(x) {
  !is.na(x) & grepl("^unclassifiable$", trimws(as.character(x)), ignore.case = TRUE)
}


# display label for a Geno7PET class - the class code w/ its literature correspondence where known. Not 7PET passes through unchanged & an unrecognised class shows verbatim rather than being dropped. pass poppunk_values to resolve the class against the isolates cluster, per the 3 situations at geno7pet_gate_status().
geno7pet_sublineage_label <- function(values, poppunk_values = NULL) {
  raw <- as.character(values)
  labels <- rep(NA_character_, length(raw))
  if (length(raw) == 0) return(character(0))
  blank <- .is_blank_value(raw)
  labels[blank] <- "Not available"
  trimmed <- trimws(raw)
  not_7pet <- !blank & grepl("^not[[:space:][:punct:]]*7pet$", trimmed, ignore.case = TRUE)
  labels[not_7pet] <- GENO7PET_NON_7PET_TEXT
  unclassifiable <- !blank & .is_geno7pet_unclassifiable(trimmed)
  labels[unclassifiable] <- GENO7PET_UNCLASSIFIABLE_TEXT
  known <- !blank & !not_7pet & !unclassifiable
  if (any(known)) {
    correspondence <- GENO7PET_SUBLINEAGE_REFERENCE$correspondence[
      match(trimmed[known], GENO7PET_SUBLINEAGE_REFERENCE$class)
    ]
    labels[known] <- ifelse(
      is.na(correspondence),
      trimmed[known],
      paste0(trimmed[known], " (", correspondence, ")")
    )
  }
  if (!is.null(poppunk_values) && length(poppunk_values) == length(raw)) {
    status <- geno7pet_gate_status(poppunk_values)
    labels[!is.na(status) & status == "NON_7PET"]  <- GENO7PET_NON_7PET_TEXT
    labels[!is.na(status) & status == "UNCERTAIN"] <- GENO7PET_UNCERTAIN_TEXT
  }
  labels
}


# display label for a PopPUNK cluster - the cluster w/ the usual VC prefix, its described lineage where POPPUNK_LINEAGE_REFERENCE has one, plus a flag for the 2 assignment shapes a reader should treat w/ caution. no 7PET verdict is derived here, thats the GTFCC assessments job.
poppunk_lineage_label <- function(values) {
  raw <- as.character(values)
  if (length(raw) == 0) return(character(0))
  vapply(raw, function(value) {
    if (.is_blank_value(value)) return("Not available")
    cluster <- trimws(value)
    cluster_info <- parse_poppunk_cluster(cluster)
    display <- if (grepl("^[0-9]", cluster)) paste0("VC", cluster) else cluster
    if (isTRUE(cluster_info$is_novel)) {
      paste0(display, " (novel cluster)")
    } else if (isTRUE(cluster_info$is_concatenated)) {
      paste0(display, " (merged cluster)")
    } else {
      # the reference table is keyed on the bare cluster number, so strip any "VC" the file wrote.
      described <- POPPUNK_LINEAGE_REFERENCE$lineage[
        match(sub("^VC", "", cluster, ignore.case = TRUE), POPPUNK_LINEAGE_REFERENCE$cluster)
      ]
      if (is.na(described)) display else paste0(display, " (", described, ")")
    }
  }, character(1), USE.NAMES = FALSE)
}


# resolve the PopPUNK lineage & Geno7PET sublineage display labels for a vector of isolate names against a typing-like dataframe. one row per requested name, in order, w/ Not available wherever the isolate or column is missing, so callers can paste straight into a tooltip.
lineage_calls_for_isolates <- function(isolate_names, df_typing) {
  n <- length(isolate_names)
  calls <- data.frame(
    poppunk_lineage     = rep("Not available", n),
    geno7pet_sublineage = rep("Not available", n),
    stringsAsFactors    = FALSE
  )
  if (n == 0 || is.null(df_typing) || nrow(df_typing) == 0) return(calls)
  name_col <- .find_isolate_name_column(df_typing)
  if (is.null(name_col)) return(calls)
  idx <- match(toupper(trimws(as.character(isolate_names))),
               toupper(trimws(as.character(df_typing[[name_col]]))))
  vc_col  <- find_poppunk_lineage_column(df_typing)
  sub_col <- find_geno7pet_sublineage_column(df_typing)
  vc_values <- if (!is.null(vc_col)) df_typing[[vc_col]][idx] else NULL
  if (!is.null(vc_col))  calls$poppunk_lineage     <- poppunk_lineage_label(vc_values)
  # the sublineage is gated on the PopPUNK cluster whenever the typing file gives us one, so a non-7PET isolate never has a meaningless class code read off a popup.
  if (!is.null(sub_col)) calls$geno7pet_sublineage <- geno7pet_sublineage_label(df_typing[[sub_col]][idx],
                                                                               vc_values)
  calls
}


# tally the Geno7PET sublineages across a set of isolates, using the same 3-way resolution the tooltips & popups use. optionally restrict to isolate_names, e.g. only the quality-passing ones or only those meeting the GTFCC definition. returns structured counts rather than a finished sentence so each report can word it for its own audience.
summarise_geno7pet_sublineages <- function(df_typing, isolate_names = NULL) {
  empty_counts <- data.frame(class = character(0), correspondence = character(0),
                             n = integer(0), stringsAsFactors = FALSE)
  result <- list(has_data = FALSE, counts = empty_counts, n_total = 0, n_vc1 = 0,
                 n_assigned = 0, n_not_7pet = 0, n_undetermined = 0, n_unclassifiable = 0,
                 n_no_result = 0)
  if (is.null(df_typing) || nrow(df_typing) == 0) return(result)
  sub_col <- find_geno7pet_sublineage_column(df_typing)
  if (is.null(sub_col)) return(result)
  df <- df_typing
  if (!is.null(isolate_names)) {
    name_col <- .find_isolate_name_column(df)
    if (is.null(name_col)) return(result)
    df <- df[toupper(trimws(as.character(df[[name_col]]))) %in%
               toupper(trimws(as.character(isolate_names))), , drop = FALSE]
  }
  if (nrow(df) == 0) return(result)
  vc_col <- find_poppunk_lineage_column(df)
  status <- if (!is.null(vc_col)) geno7pet_gate_status(df[[vc_col]]) else rep(NA_character_, nrow(df))
  raw <- trimws(as.character(df[[sub_col]]))
  blank <- .is_blank_value(raw)
  literal_not_7pet <- !blank & grepl("^not[[:space:][:punct:]]*7pet$", raw, ignore.case = TRUE)
  # resolved in priority order so no isolate is counted twice - an isolate w/ an uncertain cluster is undetermined even though its column reads Not 7PET.
  undetermined <- !is.na(status) & status == "UNCERTAIN"
  non_7pet     <- !undetermined &
                    ((!is.na(status) & status == "NON_7PET") | (is.na(status) & literal_not_7pet))
  # Geno7PET ran but couldnt place the genome - not a class, so kept out of the assigned tally.
  unclassifiable <- !undetermined & !non_7pet & .is_geno7pet_unclassifiable(raw)
  assigned     <- !undetermined & !non_7pet & !unclassifiable & !blank & !literal_not_7pet
  result$n_total       <- nrow(df)
  result$n_vc1         <- sum(!is.na(status) & status == "SEVEN_PET")
  result$n_assigned    <- sum(assigned)
  result$n_not_7pet    <- sum(non_7pet)
  result$n_undetermined <- sum(undetermined)
  result$n_unclassifiable <- sum(unclassifiable)
  result$n_no_result   <- sum(!undetermined & !non_7pet & !unclassifiable & !assigned)
  if (any(assigned)) {
    tally <- as.data.frame(table(raw[assigned]), stringsAsFactors = FALSE)
    names(tally) <- c("class", "n")
    tally$correspondence <- GENO7PET_SUBLINEAGE_REFERENCE$correspondence[
      match(tally$class, GENO7PET_SUBLINEAGE_REFERENCE$class)
    ]
    # commonest first, ties broken by class so the ordering is stable between runs.
    tally <- tally[order(-tally$n, tally$class), c("class", "correspondence", "n")]
    rownames(tally) <- NULL
    result$counts <- tally
  }
  result$has_data <- result$n_assigned > 0 || result$n_undetermined > 0 || result$n_unclassifiable > 0 ||
                     result$n_not_7pet > 0
  result
}


# render the counts as a readable list, e.g. 12 isolates are 3.1.4 (AFR10/T10 and close Asian relatives) and 1 isolate is 2.0 (wave 2). max_items caps how many get named individually, collapsing the rest into a trailing N isolates across M further sublineages.
geno7pet_sublineage_list_text <- function(counts, include_correspondence = TRUE,
                                          max_items = Inf) {
  if (is.null(counts) || nrow(counts) == 0) return("")
  overflow <- NULL
  if (is.finite(max_items) && nrow(counts) > max_items) {
    overflow <- counts[(max_items + 1):nrow(counts), , drop = FALSE]
    counts   <- counts[seq_len(max_items), , drop = FALSE]
  }
  parts <- vapply(seq_len(nrow(counts)), function(i) {
    # class codes go out unstyled - the surrounding prose adds its own emphasis, & this text is reused in the LaTeX reports.
    class_text <- counts$class[i]
    if (include_correspondence && !is.na(counts$correspondence[i])) {
      class_text <- paste0(class_text, " (", counts$correspondence[i], ")")
    }
    paste0(counts$n[i], " ", if (counts$n[i] == 1) "isolate is" else "isolates are", " ", class_text)
  }, character(1))
  if (!is.null(overflow)) {
    overflow_n <- sum(overflow$n)
    parts <- c(parts, paste0(overflow_n, " ", if (overflow_n == 1) "isolate" else "isolates",
                             " across ", nrow(overflow), " further ",
                             if (nrow(overflow) == 1) "sublineage" else "sublineages"))
  }
  if (length(parts) == 1) return(parts)
  if (length(parts) == 2) return(paste(parts, collapse = " and "))
  paste0(paste(head(parts, -1), collapse = ", "), ", and ", tail(parts, 1))
}


# CONFIDENCE SCORING SYSTEM
calculate_7pet_confidence <- function(cluster_info, supporting_markers) {
  confidence_score <- 0
  confidence_factors <- c()
  # base score from PopPUNK cluster.
  if (!is.na(cluster_info$primary_cluster)) {
    if (cluster_info$primary_cluster == "1" && !cluster_info$is_concatenated) {
      confidence_score <- confidence_score + 50   # clean VC1 assignment!
      confidence_factors <- c(confidence_factors, "Clean PopPUNK cluster 1 assignment")
    } else if (cluster_info$primary_cluster == "1" && cluster_info$is_concatenated) {
      confidence_score <- confidence_score + 30   # concatenated/merged but contains 1!
      confidence_factors <- c(confidence_factors, "PopPUNK cluster 1 detected with quality concerns")
    } else if (cluster_info$is_novel) {
      # novel cluster - score depends heavily on supporting evidence.
      confidence_score <- confidence_score + 10  # small base score for novel!
      confidence_factors <- c(confidence_factors, paste0("Novel PopPUNK cluster ", cluster_info$primary_cluster, " detected"))
    }
  }
  # supporting evidence scoring (more important for novel clusters).
  evidence_multiplier <- if (cluster_info$is_novel) 1.5 else 1.0  # Boost evidence weight for novel clusters.
  if (supporting_markers$has_toxigenic) {
    score_boost <- round(25 * evidence_multiplier)
    confidence_score <- confidence_score + score_boost
    confidence_factors <- c(confidence_factors, "Complete toxigenic profile (*ctxA* + *ctxB*)")
  }
  if (supporting_markers$has_pandemic_st) {
    score_boost <- round(15 * evidence_multiplier)
    confidence_score <- confidence_score + score_boost
    confidence_factors <- c(confidence_factors, "Epidemic-associated sequence type (ST69/ST515)")
  }
  if (supporting_markers$has_epidemic_serogroup) {
    score_boost <- round(10 * evidence_multiplier)
    confidence_score <- confidence_score + score_boost
    confidence_factors <- c(confidence_factors, "Epidemic-associated serogroup (O1/O139)")
  }
  # quality penalty for concatenated/merged clusters.
  if (cluster_info$is_concatenated) {
    num_secondary_clusters <- length(cluster_info$secondary_clusters)
    quality_penalty <- min(15, num_secondary_clusters * 5)
    confidence_score <- confidence_score - quality_penalty
    confidence_factors <- c(confidence_factors, 
                            paste0("Quality concerns: ", num_secondary_clusters, " additional cluster(s) detected"))
  }
  # quality penalty for novel clusters (but less severe if there's strong supporting evidence).
  if (cluster_info$is_novel) {
    # count
    evidence_count <- sum(c(supporting_markers$has_toxigenic, 
                            supporting_markers$has_pandemic_st, 
                            supporting_markers$has_epidemic_serogroup))
    if (evidence_count >= 3) {
      # strong evidence - small penalty.
      quality_penalty <- 5
      confidence_factors <- c(confidence_factors, "Novel PopPUNK cluster with strong supporting evidence")
    } else if (evidence_count >= 2) {
      # moderate evidence - middling penalty.
      quality_penalty <- 15
      confidence_factors <- c(confidence_factors, "Novel PopPUNK cluster with moderate supporting evidence")
    } else {
      # weak evidence - significant penalty.
      quality_penalty <- 25
      confidence_factors <- c(confidence_factors, "Novel PopPUNK cluster with limited supporting evidence")
    }
    confidence_score <- confidence_score - quality_penalty
  }
  # then figure out confidence category.
  confidence_category <- if (confidence_score >= 80) {
    "Very High"
  } else if (confidence_score >= 60) {
    "High"
  } else if (confidence_score >= 40) {
    "Moderate"
  } else if (confidence_score >= 20) {
    "Low"
  } else {
    "Very Low"
  }
  return(list(
    score = max(0, min(100, confidence_score)),  # cap between 0-100!
    category = confidence_category,
    factors = confidence_factors
  ))
}


# function to get supporting markers for an isolate.
get_supporting_markers <- function(isolate_name, df_typing, vir_data) {
  # find isolate in typing data - try a few approaches.
  typing_idx <- NULL
  # first, try exact matching on common name columns.
  name_columns <- c("name", "NAME", "sample_name", "Sample_Name", "SAMPLE_NAME", 
                    "ID", "id", "isolate_id", "Isolate_ID", "sample_id", "Sample_ID")
  for (name_col in name_columns) {
    if (name_col %in% names(df_typing)) {
      exact_match <- which(df_typing[[name_col]] == isolate_name)
      if (length(exact_match) > 0) {
        typing_idx <- exact_match[1]
        break
      }
    }
  }
  # if exact match fails, try partial matching (in case there are prefixes / suffixes).
  if (is.null(typing_idx)) {
    for (name_col in name_columns) {
      if (name_col %in% names(df_typing)) {
        partial_match <- which(grepl(isolate_name, df_typing[[name_col]], fixed = TRUE) | 
                                 grepl(df_typing[[name_col]], isolate_name, fixed = TRUE))
        if (length(partial_match) > 0) {
          typing_idx <- partial_match[1]
          # keep this warning as its useful for troubleshooting thereafter.
          warning(paste("Using partial match for isolate", isolate_name, 
                        "- found in row", typing_idx, "with name:", df_typing[[name_col]][typing_idx]))
          break
        }
      }
    }
  }
  # if still no match, try to match by row number (if isolate name looks like a row number).
  if (is.null(typing_idx)) {
    row_num <- suppressWarnings(as.numeric(gsub("\\D", "", isolate_name)))
    if (!is.na(row_num) && row_num <= nrow(df_typing) && row_num > 0) {
      typing_idx <- row_num
      warning(paste("Using row number match for isolate", isolate_name, "- using row", typing_idx))
    }
  }
  # final fallback - but warn the user this is happening.
  if (is.null(typing_idx)) {
    typing_idx <- 1
    warning(paste("CRITICAL: Could not find isolate", isolate_name, 
                  "in typing data. Using row 1 as fallback - results may be incorrect!"))
    warning("Available names in typing data:", paste(head(df_typing$name, 10), collapse = ", "))
  }
  # check wether this isolate has a pandemic-associated ST (ST69 or ST515).
  st_col_names <- c(
    "MLST ST (O1/O139 (PubMLST))",   # normalise_typing() output
    "mlst_st_o1_o139_pub_mlst",       # clean_names() version of the above
    "MLST_ST (O1/O139 (PubMLST))",    # possible variant
    "ST",                              # fallback for simple ST columns
    "st"                               # lowercase fallback
  )
  has_pandemic_st <- FALSE
  for (st_col in st_col_names) {
    if (st_col %in% names(df_typing)) {
      st_value <- df_typing[[st_col]][typing_idx]
      if (!is.na(st_value) && !is.null(st_value) && st_value != "" && st_value != "-") {
        st_clean <- as.character(st_value)
        # get rid of any "ST" prefix and extract just the number.
        st_clean <- gsub("^ST", "", st_clean, ignore.case = TRUE)
        st_clean <- gsub("[^0-9]", "", st_clean)  # keep only numbers.
        if (st_clean != "" && nchar(st_clean) <= 4) {  
          st_numeric <- as.numeric(st_clean)
          if (!is.na(st_numeric)) {
            has_pandemic_st <- st_numeric %in% c(69, 515)
          }
        }
      }
      break
    }
  }
  # check serogroup.
  serogroup_col_names <- c("v_cholerae_serogroup", "V. CHOLERAE SEROGROUP")
  has_epidemic_serogroup <- FALSE
  for (serogroup_col in serogroup_col_names) {
    if (serogroup_col %in% names(df_typing)) {
      serogroup_value <- as.character(df_typing[[serogroup_col]][typing_idx])
      if (!is.na(serogroup_value) && serogroup_value != "" && serogroup_value != "-" && serogroup_value != "NA") {
        serogroup_clean <- toupper(trimws(serogroup_value))
        has_epidemic_serogroup <- serogroup_clean %in% c("O1", "O139")
      }
      break
    }
  }
  # check toxigenic status.
  has_toxigenic <- FALSE
  if (!is.null(vir_data)) {
    vir_names <- if("NAME" %in% names(vir_data)) {
      vir_data$NAME 
    } else if("name" %in% names(vir_data)) {
      vir_data$name 
    } else {
      rownames(vir_data)
    }
    vir_idx <- which(vir_names == isolate_name)
    if (length(vir_idx) > 0) {
      ctxA_status <- if("ctxA" %in% names(vir_data)) vir_data$ctxA[vir_idx[1]] else "Not found"
      ctxB_status <- if("ctxB" %in% names(vir_data)) vir_data$ctxB[vir_idx[1]] else "Not found"
      has_toxigenic <- (ctxA_status == "Present" && ctxB_status == "Present")
    }
  }
  return(list(
    has_toxigenic = has_toxigenic,
    has_pandemic_st = has_pandemic_st,
    has_epidemic_serogroup = has_epidemic_serogroup
  ))
}


# GTFCC ASSESSMENT LOGIC - another important function for the public health assessment notification.
enhanced_gtfcc_lineage_assessment <- function(df_typing, vir_data = NULL) {
  if (is.null(df_typing)) {
    return(list(
      meets_criteria = FALSE,
      summary = "GTFCC 7PET Lineage Assessment Limited: PopPUNK cluster data unavailable for lineage determination.",
      details = list(),
      quality_concerns = list()
    ))
  }
  # find VC column.
  vc_col_name <- NULL
  possible_vc_names <- c("vc", "VC", "Vc", "vC")
  for (col_name in possible_vc_names) {
    if (col_name %in% names(df_typing)) {
      vc_col_name <- col_name
      break
    }
  }
  if (is.null(vc_col_name)) {
    return(list(
      meets_criteria = FALSE,
      summary = "GTFCC 7PET Lineage Assessment Limited: PopPUNK cluster column not found.",
      details = list(),
      quality_concerns = list()
    ))
  }
  total_isolates <- nrow(df_typing)
  # analyse each isolate:
  definitive_7pet <- 0 # 'clean' VC1 assignments.
  probable_7pet <- 0 # concatenated/merged clusters containing "1" w/ supporting evidence.
  possible_7pet <- 0 # concatenated/merged clusters containing "1" without strong support.
  non_7pet <- 0 # all else...
  quality_concerns <- list()
  detailed_results <- list()
  for (i in 1:nrow(df_typing)) {
    isolate_name <- if("name" %in% names(df_typing)) {
      df_typing$name[i]
    } else if("NAME" %in% names(df_typing)) {
      df_typing$NAME[i]
    } else {
      paste0("Sample_", i)
    }
    cluster_value <- df_typing[[vc_col_name]][i]
    cluster_info <- parse_poppunk_cluster(cluster_value)
    # get the supporting markers.
    supporting_markers <- get_supporting_markers(isolate_name, df_typing, vir_data)
    # calculate the confidence.
    confidence <- calculate_7pet_confidence(cluster_info, supporting_markers)
    # then categorise isolate.
    if (!is.na(cluster_info$primary_cluster)) {
      if (cluster_info$primary_cluster == "1" && !cluster_info$is_concatenated) {
        # clean VC1 assignment.
        definitive_7pet <- definitive_7pet + 1
        category <- "definitive"
      } else if (cluster_info$primary_cluster == "1" && cluster_info$is_concatenated) {
        # concatenated/merged cluster containing "1".
        if (confidence$category %in% c("Very High", "High", "Moderate")) {
          probable_7pet <- probable_7pet + 1
          category <- "probable"
        } else {
          possible_7pet <- possible_7pet + 1
          category <- "possible"
        }
        # add to quality concerns:
        quality_concerns[[isolate_name]] <- list(
          cluster_assignment = cluster_value,
          confidence = confidence,
          supporting_markers = supporting_markers,
          concern_type = "merged",
          supporting_evidence = sum(c(supporting_markers$has_toxigenic, 
                                      supporting_markers$has_pandemic_st, 
                                      supporting_markers$has_epidemic_serogroup))
        )
      } else if (cluster_info$is_novel) {
        # novel cluster - assess based on supporting evidence.
        evidence_count <- sum(c(supporting_markers$has_toxigenic, 
                                supporting_markers$has_pandemic_st, 
                                supporting_markers$has_epidemic_serogroup))
        if (evidence_count >= 3 && confidence$category %in% c("Very High", "High", "Moderate")) {
          # strong evidence for 7PET despite novel cluster.
          probable_7pet <- probable_7pet + 1
          category <- "probable"
        } else if (evidence_count >= 2) {
          # some evidence for 7PET.
          possible_7pet <- possible_7pet + 1
          category <- "possible"
        } else {
          # insufficient evidence.
          non_7pet <- non_7pet + 1
          category <- "non_7pet"
        }
        # always add novel clusters to quality concerns for review.
        quality_concerns[[isolate_name]] <- list(
          cluster_assignment = cluster_value,
          confidence = confidence,
          supporting_markers = supporting_markers,
          concern_type = "novel",
          supporting_evidence = evidence_count
        )
      } else {
        # regular non-7PET cluster.
        non_7pet <- non_7pet + 1
        category <- "non_7pet"
      }
    } else {
      non_7pet <- non_7pet + 1
      category <- "non_7pet"
    }
    # store detailed results for each isolate.
    detailed_results[[isolate_name]] <- list(
      cluster_assignment = cluster_value,
      category = category,
      confidence = confidence,
      supporting_markers = supporting_markers
    )
  }  
  # generate summary.
  meets_criteria <- definitive_7pet > 0 || probable_7pet > 0
  # start building summary text.
  summary_parts <- c()
  if (definitive_7pet > 0) {
    summary_parts <- c(summary_parts, paste0(definitive_7pet, " isolates (", 
                                             format_pct_value(definitive_7pet/total_isolates * 100), 
                                             "%) are definitively 7PET (clean PopPUNK cluster VC1)"))
  }
  if (probable_7pet > 0) {
  # count how many are novel vs concatenated/merged.
    novel_probable <- 0
    concat_probable <- 0
    for (isolate_name in names(quality_concerns)) {
      concern <- quality_concerns[[isolate_name]]
      if (!is.null(concern$concern_type)) {
        if (concern$concern_type == "novel" && 
            !is.null(detailed_results[[isolate_name]]) && 
            detailed_results[[isolate_name]]$category == "probable") {
          novel_probable <- novel_probable + 1
        } else if (concern$concern_type == "merged" && 
                   !is.null(detailed_results[[isolate_name]]) && 
                   detailed_results[[isolate_name]]$category == "probable") {
          concat_probable <- concat_probable + 1
        }
      }
    }
    if (novel_probable > 0 && concat_probable > 0) {
      summary_parts <- c(summary_parts, 
                         paste0(probable_7pet, " isolates (", 
                                format_pct_value(probable_7pet/total_isolates * 100), 
                                "%) have an unresolved lineage assignment with supporting 7PET evidence (", novel_probable, " novel clusters, ",
                                concat_probable, " merged PopPUNK clusters)"))
    } else if (novel_probable > 0) {
      summary_parts <- c(summary_parts, 
                         paste0(probable_7pet, " isolates (", 
                                format_pct_value(probable_7pet/total_isolates * 100), 
                                "%) have an unresolved lineage assignment with strong supporting 7PET evidence (novel PopPUNK clusters)"))
    } else {
      summary_parts <- c(summary_parts, 
                         paste0(probable_7pet, " isolates (", 
                                format_pct_value(probable_7pet/total_isolates * 100), 
                                "%) have an unresolved lineage assignment with supporting 7PET evidence (merged PopPUNK clusters)"))
    }
  }
  if (possible_7pet > 0) {
    summary_parts <- c(summary_parts, 
                       paste0(possible_7pet, " isolates (", 
                              format_pct_value(possible_7pet/total_isolates * 100), 
                              "%) have an unresolved lineage assignment requiring quality review"))
  }
  # summary statement:
  if (meets_criteria) {
    # calculate different confidence levels separately.
    # main summary statement.
    main_summary <- paste0("> **Lineage Analysis:** A method for figuring out whether an isolate belongs to the pandemic lineage (7PET) or not, is to look at the PopPUNK cluster of the isolate. PopPUNK is a tool for classifying bacterial isolates into lineages. If the PopPUNK cluster of the isolate is VC1, then the isolate belongs to the current pandemic lineage (7PET) and is the only known epidemic-causing lineage. If the PopPUNK cluster of an isolate is not VC1 (but instead another VC number), there is still a small possibility that the isolate belongs to the pandemic lineage. If an isolate is classified by PopPUNK as belonging to PopPUNK cluster VC1870, then this means that PopPUNK has assigned your isolate to a novel lineage that is not currently in the PopPUNK database. If the isolate has a merged PopPUNK cluster assignment (e.g. 1_923 or 1_823_923_1496_1499), it may be assigning multiple PopPUNK clusters to the one isolate. In the first example, we can see that the isolate has been assigned clusters 1 and 923. This indicates that the isolate may well be 7PET, however the clustering algorithm has detected additional genomic DNA and assigned it to cluster 923 resulting in the merged PopPUNK cluster assignment. In cases like this, it is important to check the QC metrics for any isolate with a merged PopPUNK cluster, as isolate contamination may be interfering with lineage assignment.")
    # generate summary statement: 
    if (definitive_7pet > 0) {
      definitive_pct <- format_pct_value(definitive_7pet / total_isolates * 100)
      if ((probable_7pet > 0) || (possible_7pet > 0)) {
        # has both definitive & quality-impacted cases.
        may_be_7pet <- probable_7pet + possible_7pet
        may_be_pct <- format_pct_value(may_be_7pet / total_isolates * 100)
        # create detailed breakdown of the "MAY be 7PET" cases.
        may_be_details <- c()
        # add concatenated/merged cluster details (probable cases).
        if (probable_7pet > 0) {
          may_be_details <- c(may_be_details, 
                              paste0(probable_7pet, " isolate(s) with merged PopPUNK clusters containing '1' (e.g., 1_823, 1_923)"))
        }
        # add novel cluster details (possible cases).
        if (possible_7pet > 0) {
          may_be_details <- c(may_be_details,
                              paste0(possible_7pet, " isolate(s) with novel PopPUNK clusters (e.g., cluster 1870)"))
        }
        # combine all.
        details_text <- if (length(may_be_details) == 1) {
          may_be_details[1]
        } else if (length(may_be_details) == 2) {
          paste(may_be_details, collapse = " and ")
        } else {
          paste0(paste(head(may_be_details, -1), collapse = ", "), ", and ", tail(may_be_details, 1))
        }
        main_summary <- paste0(main_summary, " **Summary:** ", definitive_7pet, " of ", total_isolates, 
                               " isolates (", definitive_pct, "%) are 7PET pandemic lineage based on PopPUNK clustering. Additionally, ", 
                               may_be_7pet, " isolates (", may_be_pct, 
                               "%) MAY be 7PET (", details_text, 
                               "). It is important to note that merged or novel PopPUNK clusters may still be the 7PET lineage - in these cases supporting evidence is evaluated to determine whether an isolate is likely to be 7PET lineage or not.")
      } else {
        # ONLY definitive 7PET cases.
        main_summary <- paste0(main_summary, " **Summary:** ", definitive_7pet, " of ", total_isolates, 
                               " isolates (", definitive_pct, "%) are 7PET pandemic lineage based on PopPUNK clustering.")
      }
    } else if ((probable_7pet > 0) || (possible_7pet > 0)) {
      # NO definitive, but some quality-impacted potential cases.
      may_be_7pet <- probable_7pet + possible_7pet
      may_be_pct <- format_pct_value(may_be_7pet / total_isolates * 100)
      may_be_details <- c()
      if (probable_7pet > 0) {
        may_be_details <- c(may_be_details, 
                            paste0(probable_7pet, " isolate(s) with merged PopPUNK clusters"))
      }
      if (possible_7pet > 0) {
        may_be_details <- c(may_be_details,
                            paste0(possible_7pet, " isolate(s) with novel PopPUNK clusters"))
      }
      details_text <- paste(may_be_details, collapse = " and ")
      main_summary <- paste0(main_summary, " **Summary:** No definitive 7PET lineage detected. However, ", 
                             may_be_7pet, " isolates (", may_be_pct, 
                             "%) MAY be 7PET (", details_text, ").")
    } else {
        # NO 7PET evidence.
      main_summary <- paste0(main_summary, " **Summary:** No isolates show 7PET lineage evidence.")
    }
  } else {
    # NO isolate meet criteria.
    main_summary <- paste0("> **Lineage Analysis:** A method for figuring out whether an isolate belongs to the pandemic lineage (7PET) or not, is to look at the PopPUNK cluster of the isolate. PopPUNK is a tool for classifying bacterial isolates into lineages. If the PopPUNK cluster of the isolate is VC1, then the isolate belongs to the current pandemic lineage (7PET) and is the only known epidemic-causing lineage. If the PopPUNK cluster of an isolate is not VC1 (but instead another VC number), there is still a small possibility that the isolate belongs to the pandemic lineage. If an isolate is classified by PopPUNK as belonging to PopPUNK cluster VC1870, then this means that PopPUNK has assigned your isolate to a novel lineage that is not currently in the PopPUNK database. If the isolate has a merged PopPUNK cluster assignment (e.g. 1_923 or 1_823_923_1496_1499), it may be assigning multiple PopPUNK clusters to the one isolate. In the first example, we can see that the isolate has been assigned clusters 1 and 923. This indicates that the isolate may well be 7PET, however the clustering algorithm has detected additional genomic DNA and assigned it to cluster 923 resulting in the merged PopPUNK cluster assignment. In cases like this, it is important to check the QC metrics for any isolate with a merged PopPUNK cluster, as isolate contamination may be interfering with lineage assignment. No isolates in this dataset were assigned to PopPUNK cluster VC1 (7PET lineage) nor were any assigned to uncertain PopPUNK clusters (i.e. merged PopPUNK clusters or novel PopPUNK clusters).")
    # still report possible cases if they exist.
    if (possible_7pet > 0) {
      main_summary <- paste0(main_summary, " However, ", possible_7pet, " isolates (", 
                             format_pct_value(possible_7pet/total_isolates * 100), 
                             "%) have an unresolved lineage assignment requiring quality review.")
    }
  }
  return(list(
    meets_criteria = meets_criteria,
    summary = main_summary,
    counts = list(
      definitive = definitive_7pet,
      probable = probable_7pet,
      possible = possible_7pet,
      non_7pet = non_7pet,
      total = total_isolates
    ),
    quality_concerns = quality_concerns,
    detailed_results = detailed_results
  ))
}


# REPORTING FUNCTIONS.
generate_quality_concerns_report <- function(quality_concerns) {
  if (length(quality_concerns) == 0) {
    return("")
  }
  # function to determine 7PET likelihood based on supporting evidence.
  determine_7pet_likelihood <- function(supporting_markers, concern_type) {
    evidence_count <- 0
    evidence_items <- c()
    if (!is.null(supporting_markers)) {
      if (!is.null(supporting_markers$has_toxigenic) && supporting_markers$has_toxigenic) {
        evidence_count <- evidence_count + 1
        evidence_items <- c(evidence_items, "*ctxA* + *ctxB* present")
      }
      if (!is.null(supporting_markers$has_pandemic_st) && supporting_markers$has_pandemic_st) {
        evidence_count <- evidence_count + 1
        evidence_items <- c(evidence_items, "ST69/515 present")
      }
      if (!is.null(supporting_markers$has_epidemic_serogroup) && supporting_markers$has_epidemic_serogroup) {
        evidence_count <- evidence_count + 1
        evidence_items <- c(evidence_items, "O1/O139 present")
      }
    }
    # determine likelihood based on evidence count & cluster type.
    if (evidence_count >= 3) {
      return(list(
        likelihood = "Likely 7PET",
        reason = "Strong supporting evidence (all 7PET markers present)",
        evidence_items = evidence_items
      ))
    } else if (evidence_count == 2) {
      if (concern_type == "merged") {
        return(list(
          likelihood = "Likely 7PET", 
          reason = "merged PopPUNK cluster contains '1' with good supporting evidence",
          evidence_items = evidence_items
        ))
      } else {
        # a novel cluster thats toxigenic & an epidemic serogroup but has NO 7PET-associated sequence type is exactly what the reports flag as an isolate of interest, so it gets named that here too. the other 2-marker combos arent isolates of interest & keep the existing label.
        is_isolate_of_interest <- isTRUE(supporting_markers$has_toxigenic) &&
          isTRUE(supporting_markers$has_epidemic_serogroup) &&
          !isTRUE(supporting_markers$has_pandemic_st)
        if (is_isolate_of_interest) {
          return(list(
            likelihood = "Isolate of interest",
            reason = "Novel PopPUNK cluster, toxigenic and O1/O139, but no 7PET-associated sequence type (ST69/ST515)",
            evidence_items = evidence_items
          ))
        }
        return(list(
          likelihood = "Potential isolate of concern",
          reason = "Novel PopPUNK cluster with supporting 7PET evidence - lineage assignment unresolved",
          evidence_items = evidence_items
        ))
      }
    } else if (evidence_count == 1) {
      return(list(
        likelihood = "Unlikely 7PET",
        reason = "Limited supporting evidence",
        evidence_items = evidence_items
      ))
    } else {
      return(list(
        likelihood = "Likely Not 7PET",
        reason = "No supporting 7PET markers detected",
        evidence_items = evidence_items
      ))
    }
  }
  # start the unified report.
  report_html <- '
<div style="background-color: #fff8e1; border: 1px solid #ffcc02; border-radius: 5px; padding: 15px; margin: 15px 0;">
<h4 style="color: #e65100; margin-top: 0;">🔬 Isolates With Uncertain Lineage Assignment</h4>
<p>The following isolates have uncertain PopPUNK cluster assignments that may indicate isolate quality issues or novel variants:</p>
<ul>'
  # process all concerns in unified list.
  for (isolate_name in names(quality_concerns)) {
    concern <- quality_concerns[[isolate_name]]
    cluster_assignment <- if (!is.null(concern$cluster_assignment)) concern$cluster_assignment else "Unknown"
    concern_type <- if (!is.null(concern$concern_type)) concern$concern_type else "merged"
    # determine 7PET likelihood using evidence-based logic.
    likelihood_result <- determine_7pet_likelihood(concern$supporting_markers, concern_type)
    # build description BASED ON cluster type.
    cluster_description <- if (concern_type == "novel") {
      paste0("Novel cluster ", cluster_assignment)
    } else {
      paste0("Merged PopPUNK cluster ", cluster_assignment)
    }
    # format supporting evidence.
    evidence_text <- if (length(likelihood_result$evidence_items) > 0) {
      paste0("Supporting evidence: ", paste(likelihood_result$evidence_items, collapse = ", "))
    } else {
      "No supporting 7PET markers detected"
    }
    # setting colour based on likelihood (red = highest priority).
    likelihood_colour <- case_when(
      likelihood_result$likelihood == "Likely 7PET" ~ "#d32f2f", # red (high priority).
      likelihood_result$likelihood == "Potential isolate of concern" ~ "#f57c00", # orange (medium priority).
      likelihood_result$likelihood == "Isolate of interest" ~ "#9a7d0a", # dark yellow, matching the
                                                                        # Isolates of Interest flag.
      likelihood_result$likelihood == "Unlikely 7PET" ~ "#2e7d32", # green (low priority).
      likelihood_result$likelihood == "Likely Not 7PET" ~ "#2e7d32", # green (low priority).
      TRUE ~ "#666666"  # grey fallback.
    )
    report_html <- paste0(report_html, 
                          '<li><strong>', htmltools::htmlEscape(isolate_name), '</strong>: ', 
                          htmltools::htmlEscape(cluster_description), ' - ', evidence_text, 
                          '<br><em style="color: ', likelihood_colour, ';">→ ', 
                          likelihood_result$likelihood, '</em> - ', 
                          likelihood_result$reason, '</li>')
  }
  # finish the unified report w/ guidance.
  report_html <- paste0(report_html, '</ul>
<p style="margin-bottom: 0; font-size: 0.9em; color: #e65100;">
<strong>Interpretation:</strong> Merged PopPUNK clusters suggest potential isolate quality issues (contamination, mixed cultures, or assembly problems). Novel clusters may indicate genuine new lineages or assembly quality preventing proper cluster assignment. Isolates classified as "Likely 7PET" should be treated the same as PopPUNK cluster 1 (7PET) isolates until confirmation is complete through recommended actions below.
</p>
<p style="margin-bottom: 0; font-size: 0.9em; color: #e65100;">
<strong>Recommendation:</strong> Consider assembly quality review, repeat sequencing, or additional laboratory confirmation for definitive lineage determination.
</p>
</div>')
  return(report_html)
}


# function to generate tabular summary from all uploads.
# POTENTIAL ISOLATES OF CONCERN
#
# isolates in the 7PET pandemic lineage that do NOT carry a complete cholera toxin gene profile (ctxA + ctxB). they fall outside the GTFCC definition & are rightly left out of that count, but theyre not ordinary negatives - an incomplete profile can just as easily be an assembly or detection gap as a genuinely non-toxigenic strain.
#
# the isolate set is exactly the one the reports count as lineage only, so a banner built from this always agrees w/ the non-qualifying breakdown further down the same report.
#
# where the virulence table is supplied, each isolates per-gene toxin profile gets recorded so reports can say what was really found. Pathogenwatch writes Present, Incomplete or Not found, & the difference matters - ctxB in full w/ ctxA incomplete is a very different finding from ctxB alone w/ ctxA absent. has_ctx_detail is only TRUE if every isolate matched in the virulence table.
summarise_potential_isolates_of_concern <- function(enhanced_results, vir_data = NULL) {
  empty_profiles <- data.frame(ctxA = character(0), ctxB = character(0),
                               n = integer(0), stringsAsFactors = FALSE)
  result <- list(n = 0, isolates = character(0), isolate_labels = character(0),
                 reasons = character(0), n_incomplete_toxin = 0, n_unresolved_lineage = 0,
                 ctx_profiles = empty_profiles, has_ctx_detail = FALSE)
  if (is.null(enhanced_results) || is.null(enhanced_results$detailed_results) ||
      length(enhanced_results$detailed_results) == 0) {
    return(result)
  }
  for (isolate_name in names(enhanced_results$detailed_results)) {
    isolate_data <- enhanced_results$detailed_results[[isolate_name]]
    markers <- isolate_data$supporting_markers
    has_complete_toxigenic <- !is.null(markers) && isTRUE(markers$has_toxigenic)
    has_7pet_evidence <- !is.null(isolate_data$category) &&
      isolate_data$category %in% c("definitive", "probable", "possible")
    cluster_info <- parse_poppunk_cluster(isolate_data$cluster_assignment)
    # Two ways to be one criterion short of the GTFCC definition, and they are opposites:
    reason <- if (has_7pet_evidence && !has_complete_toxigenic) {
      # the lineage is there, the toxin profile is not.
      "incomplete_toxin"
    } else if (has_complete_toxigenic && isTRUE(cluster_info$is_novel) &&
               isTRUE(markers$has_pandemic_st) &&
               !.counts_toward_gtfcc(isolate_name, isolate_data, enhanced_results$quality_concerns)) {
      # the toxin profile & a 7PET-associated sequence type are there, but PopPUNK couldnt place the genome, so the lineage half of the definition is unconfirmed rather than absent.
      "unresolved_lineage"
    } else {
      NA_character_
    }
    if (is.na(reason)) next
    result$isolates <- c(result$isolates, isolate_name)
    result$reasons  <- c(result$reasons, reason)
    # name the isolate by the cluster it was actually given, so a report can print
    # "33816_1_8 (VC1)" or "SA1 (VC1870)" without naming a lineage category.
    cluster_raw <- trimws(as.character(isolate_data$cluster_assignment))
    cluster_display <- if (is.na(cluster_raw) || cluster_raw == "") {
      "no cluster assignment"
    } else if (grepl("^[0-9]", cluster_raw)) {
      paste0("VC", cluster_raw)
    } else {
      cluster_raw
    }
    result$isolate_labels <- c(result$isolate_labels,
                               paste0(isolate_name, " (", cluster_display, ")"))
  }
  result$n <- length(result$isolates)
  result$n_incomplete_toxin   <- sum(result$reasons == "incomplete_toxin")
  result$n_unresolved_lineage <- sum(result$reasons == "unresolved_lineage")
  if (result$n == 0 || is.null(vir_data) || nrow(vir_data) == 0) return(result)
  vir_name_col <- .find_isolate_name_column(vir_data)
  ctxA_col <- .find_col_by_key(vir_data, "CTXA")
  ctxB_col <- .find_col_by_key(vir_data, "CTXB")
  if (is.null(vir_name_col) || is.null(ctxA_col) || is.null(ctxB_col)) return(result)
  # only the incomplete-toxin isolates get a profile description - the unresolved-lineage ones carry both genes in full by definition.
  profiled <- result$isolates[result$reasons == "incomplete_toxin"]
  if (length(profiled) == 0) return(result)
  idx <- match(toupper(trimws(profiled)),
               toupper(trimws(as.character(vir_data[[vir_name_col]]))))
  ctxA_state <- .ctx_gene_state(vir_data[[ctxA_col]][idx])
  ctxB_state <- .ctx_gene_state(vir_data[[ctxB_col]][idx])
  # an unmatched isolate contributes nothing rather than being described as carrying neither gene.
  matched <- !is.na(idx)
  result$has_ctx_detail <- sum(matched) == length(profiled) && length(profiled) > 0
  if (any(matched)) {
    profiles <- as.data.frame(table(ctxA = ctxA_state[matched], ctxB = ctxB_state[matched]),
                              stringsAsFactors = FALSE)
    names(profiles)[names(profiles) == "Freq"] <- "n"
    profiles <- profiles[profiles$n > 0, c("ctxA", "ctxB", "n"), drop = FALSE]
    # ordered by how much toxin gene was actually detected (full = 2, partial = 1), commonest first within a tier, so the isolates closest to a complete profile lead the description rather than whichever group is just the biggest.
    detected_score <- function(state) ifelse(state == "full", 2L, ifelse(state == "partial", 1L, 0L))
    evidence <- detected_score(profiles$ctxA) + detected_score(profiles$ctxB)
    profiles <- profiles[order(-evidence, -profiles$n, profiles$ctxA, profiles$ctxB), , drop = FALSE]
    rownames(profiles) <- NULL
    result$ctx_profiles <- profiles
  }
  result
}


# classify a Pathogenwatch virulence gene call into full / partial / absent. Incomplete is what Pathogenwatch writes for a gene thats detected but not intact, & the aliases cover other spellings so an upstream wording change only degrades to absent as a last resort.
.ctx_gene_state <- function(x) {
  value <- toupper(trimws(as.character(x)))
  ifelse(is.na(value) | value == "", "absent",
    ifelse(value == "PRESENT", "full",
      ifelse(value %in% c("INCOMPLETE", "PARTIAL", "FRAGMENT", "FRAGMENTED", "TRUNCATED"),
             "partial", "absent")))
}


# describe the toxin-gene profiles of the potential isolates of concern in plain prose, e.g. 1 carries ctxB in full with ctxA incomplete, and 2 carry neither toxin gene. returns "" when theres nothing to describe. set latex = TRUE for the PDF reports, where gene names need \textit{} rather than markdown asterisks.
describe_ctx_profiles <- function(ctx_profiles, latex = FALSE, include_counts = TRUE) {
  if (is.null(ctx_profiles) || nrow(ctx_profiles) == 0) return("")
  gene <- function(name) if (latex) paste0("\\textit{", name, "}") else paste0("*", name, "*")
  phrase_for <- function(a_state, b_state, n) {
    verb <- if (n == 1) "carries" else "carry"
    states <- c(ctxA = a_state, ctxB = b_state)
    full_genes    <- names(states)[states == "full"]
    partial_genes <- names(states)[states == "partial"]
    absent_genes  <- names(states)[states == "absent"]
    detail <- if (length(full_genes) == 2) {
      # cant arise for this isolate set (both genes intact meets the GTFCC definition), but handled rather than falling through.
      paste0("both ", gene("ctxA"), " and ", gene("ctxB"), " in full")
    } else if (length(full_genes) == 1 && length(partial_genes) == 1) {
      paste0(gene(full_genes), " in full with ", gene(partial_genes), " incomplete")
    } else if (length(full_genes) == 1) {
      paste0(gene(full_genes), " in full with ", gene(absent_genes), " not detected")
    } else if (length(partial_genes) == 2) {
      paste0("both ", gene("ctxA"), " and ", gene("ctxB"), " in incomplete form")
    } else if (length(partial_genes) == 1) {
      paste0("an incomplete ", gene(partial_genes), " with ", gene(absent_genes), " not detected")
    } else {
      "neither toxin gene"
    }
    if (include_counts) paste0(n, " ", verb, " ", detail) else paste0(verb, " ", detail)
  }
  parts <- vapply(seq_len(nrow(ctx_profiles)), function(i) {
    phrase_for(ctx_profiles$ctxA[i], ctx_profiles$ctxB[i], ctx_profiles$n[i])
  }, character(1))
  if (length(parts) == 1) return(parts)
  if (length(parts) == 2) return(paste(parts, collapse = ", and "))
  paste0(paste(head(parts, -1), collapse = ", "), ", and ", tail(parts, 1))
}


# the full what was actually found sentence for a set of potential isolates of concern, ready to drop into either a markdown paragraph or a LaTeX banner. returns "" when the virulence table couldnt resolve every isolate, so no report describes profiles it only partly knows.
ctx_profile_sentence <- function(potential_concern, latex = FALSE) {
  if (is.null(potential_concern) || !isTRUE(potential_concern$has_ctx_detail)) return("")
  n_profiled <- potential_concern$n_incomplete_toxin
  if (is.null(n_profiled) || n_profiled == 0) return("")
  # when the set also holds unresolved-lineage isolates (which carry a complete profile), Of these would over-claim - only the incomplete-toxin ones are being described.
  mixed <- n_profiled < potential_concern$n
  if (n_profiled == 1) {
    detail <- describe_ctx_profiles(potential_concern$ctx_profiles, latex = latex,
                                    include_counts = FALSE)
    if (!nzchar(detail)) return("")
    return(if (mixed) paste0("The isolate with an incomplete toxin profile ", detail, ". ")
           else paste0("It ", detail, ". "))
  }
  detail <- describe_ctx_profiles(potential_concern$ctx_profiles, latex = latex)
  if (!nzchar(detail)) return("")
  if (mixed) paste0("Of the ", n_profiled, " with an incomplete toxin profile, ", detail, ". ")
  else paste0("Of these, ", detail, ". ")
}


# which GTFCC criterion couldnt be confirmed, phrased for whichever sub-cases are actually present. a dataset w/ only the far commoner incomplete-toxin case keeps its specific wording; the general wording only shows up when both kinds are there.
.potential_concern_criterion_phrase <- function(potential_concern, latex = FALSE) {
  ital <- function(x) if (latex) paste0("\\textit{", x, "}") else paste0("*", x, "*")
  n <- potential_concern$n
  n_toxin     <- potential_concern$n_incomplete_toxin
  n_unresolved <- potential_concern$n_unresolved_lineage
  toxin_phrase <- function(count) {
    paste0(if (count == 1) "belongs" else "belong", " to the 7PET pandemic lineage but ",
           if (count == 1) "does not carry" else "do not carry",
           " complete cholera toxin genes (", ital("ctxA"), " and ", ital("ctxB"), ")")
  }
  unresolved_phrase <- function(count) {
    paste0(if (count == 1) "carries" else "carry",
           " complete cholera toxin genes (", ital("ctxA"), " and ", ital("ctxB"),
           ") and a 7PET-associated sequence type, but ", if (count == 1) "could" else "could",
           " not be assigned to a known PopPUNK lineage")
  }
  if (n_unresolved == 0) return(toxin_phrase(n))
  if (n_toxin == 0)      return(unresolved_phrase(n))
  paste0("may meet the GTFCC definition for cholera but could not be confirmed against it: ",
         n_toxin, " ", toxin_phrase(n_toxin), ", and ", n_unresolved, " ", unresolved_phrase(n_unresolved))
}


# why these isolates shouldnt be read as negatives - which depends on WHICH criterion couldnt be confirmed. saying an incomplete toxin profile may reflect a detection gap about an isolate carrying both toxin genes in full would be nonsense.
.potential_concern_rationale <- function(potential_concern) {
  n_toxin      <- potential_concern$n_incomplete_toxin
  n_unresolved <- potential_concern$n_unresolved_lineage
  toxin_reason <- paste0("an incomplete toxin profile may simply reflect an assembly or detection ",
                         "gap, and membership of the 7PET lineage is itself the strongest indicator ",
                         "of epidemic potential in this analysis.")
  unresolved_reason <- paste0("the cholera toxin genes and a 7PET-associated sequence type are both ",
                              "present, and it is only the PopPUNK lineage assignment that is ",
                              "unresolved - which a novel cluster assignment does not settle either ",
                              "way.")
  if (n_unresolved == 0) return(toxin_reason)
  if (n_toxin == 0)      return(unresolved_reason)
  paste0("in each case only one of the two GTFCC criteria is unconfirmed, and the evidence that is ",
         "present points towards the pandemic lineage rather than away from it.")
}


# the orange potential isolates of concern banner for the 2 PDF reports, returned as a complete tcolorbox so both emit an identical banner from identical numbers. takes the whole summarise_potential_isolates_of_concern() result so the per-gene profiles travel w/ the count. returns "" when theres nothing to report.
potential_concern_banner_latex <- function(potential_concern, isolate_count,
                                           include_ctx_detail = TRUE) {
  if (is.null(potential_concern)) return("")
  n_potential <- potential_concern$n
  if (is.null(n_potential) || is.na(n_potential) || n_potential < 1) return("")
  pct <- .format_pct(n_potential, isolate_count)
  paste0(
    "\\begin{tcolorbox}[colback=orange!10,colframe=orange!50!black,",
    "title={POTENTIAL ISOLATES OF CONCERN - FURTHER INVESTIGATION NEEDED}]\n",
    "\\textbf{Potential ", if (n_potential == 1) "isolate" else "isolates", " of concern detected - ",
    n_potential, " of ", isolate_count, " ", if (isolate_count == 1) "isolate" else "isolates",
    " meeting quality thresholds", if (!is.na(pct)) paste0(" (", pct, "\\%)") else "", " ",
    .potential_concern_criterion_phrase(potential_concern, latex = TRUE), ".}\n\n",
    "\\textit{",
    # the per-gene profile is optional - the Level 3 report carries it in its Implications of Findings section, so repeating it in the banner would say the same thing twice. the Executive Summary has no such section & keeps it here.
    if (isTRUE(include_ctx_detail)) ctx_profile_sentence(potential_concern, latex = TRUE) else "",
    if (n_potential == 1) {
      paste0("This isolate does not fully meet the GTFCC definition for cholera and therefore is ",
             "not included in the total number of isolates meeting the GTFCC definition. Further ",
             "investigation of this isolate is recommended before its GTFCC status can be confirmed.")
    } else {
      paste0("These isolates do not fully meet the GTFCC definition for cholera and therefore are ",
             "not included in the total number of isolates meeting the GTFCC definition. Further ",
             "investigation of these isolates is recommended before their GTFCC status can be ",
             "confirmed.")
    },
    "}\n",
    "\\end{tcolorbox}\n\n"
  )
}


# ISOLATES OF INTEREST
#
# toxigenic isolates of an epidemic serogroup (O1 or O139) that confidently do NOT belong to the 7PET pandemic lineage. they fail the GTFCC definition on lineage alone, so they sit outside the GTFCC count & outside the potential isolates of concern flag, which is the mirror-image case. worth naming because toxigenic non-7PET O1/O139 isolates do cause sporadic cases & localised outbreaks.
#
# required of every isolate:
#   * a complete toxin profile (ctxA + ctxB), from supporting_markers$has_toxigenic
#   * a predicted serogroup of O1 or O139, resolved from the typing table (has_epidemic_serogroup cant be used - it doesnt say WHICH of the 2, & the report names it)
#   * not already counted toward the GTFCC total (see .counts_toward_gtfcc), so nothing gets double-reported
#
# and then one of 2 lineage situations:
#
#   KNOWN cluster - a clean, non-VC1 PopPUNK cluster, category non_7pet. the cluster string gets re-parsed rather than trusting the category, because a MERGED non-1 cluster like 9_12 is also categorised non_7pet while its assignment is uncertain.
#
#   NOVEL cluster (VC1870) - PopPUNK couldnt place the genome, so non-7PET cant be asserted from the cluster. only admitted when the isolate has NO 7PET-associated sequence type (ST69/ST515): without a pandemic ST its a candidate non-7PET toxigenic lineage, w/ one its far more likely a 7PET genome PopPUNK failed to place.
summarise_isolates_of_interest <- function(enhanced_results, typing_data = NULL) {
  result <- list(n = 0, isolates = character(0), isolate_labels = character(0),
                 clusters = character(0), serogroups = character(0),
                 cluster_types = character(0), n_known = 0, n_novel = 0)
  if (is.null(enhanced_results) || is.null(enhanced_results$detailed_results) ||
      length(enhanced_results$detailed_results) == 0 || is.null(typing_data) ||
      nrow(typing_data) == 0) {
    return(result)
  }
  serogroup_col <- find_serogroup_column(typing_data)
  name_col <- .find_isolate_name_column(typing_data)
  # without a serogroup call there is no way to make this claim, so make none.
  if (is.null(serogroup_col) || is.null(name_col)) return(result)
  typing_names <- toupper(trimws(as.character(typing_data[[name_col]])))
  for (isolate_name in names(enhanced_results$detailed_results)) {
    isolate_data <- enhanced_results$detailed_results[[isolate_name]]
    markers <- isolate_data$supporting_markers
    if (!isTRUE(markers$has_toxigenic)) next
    # never claim an isolate the report has already counted as meeting the GTFCC definition.
    if (.counts_toward_gtfcc(isolate_name, isolate_data, enhanced_results$quality_concerns)) next
    cluster_info <- parse_poppunk_cluster(isolate_data$cluster_assignment)
    if (is.na(cluster_info$primary_cluster)) next
    cluster_type <- if (isTRUE(cluster_info$is_novel)) {
      # a novel cluster says nothing about 7PET on its own, & a 7PET-associated ST would point the other way, so those are left to the lineage assessment.
      if (isTRUE(markers$has_pandemic_st)) next
      "novel"
    } else {
      # a merged cluster CONTAINING 1 is a probable-7PET case & belongs to the lineage assessment, but a merged cluster of non-1 clusters (e.g. 9_12) is still a confident call that the genome is outside 7PET, so it qualifies here.
      if (identical(cluster_info$primary_cluster, "1")) next
      if (!identical(isolate_data$category, "non_7pet")) next
      "known"
    }
    row <- match(toupper(trimws(isolate_name)), typing_names)
    if (is.na(row)) next
    serogroup <- .epidemic_serogroup_of(typing_data[[serogroup_col]][row])
    if (is.na(serogroup)) next
    # display the cluster as written, so a merged assignment stays visible as 9_12 rather than being reduced to its primary cluster.
    cluster_raw <- trimws(as.character(isolate_data$cluster_assignment))
    cluster_display <- if (grepl("^[0-9]", cluster_raw)) paste0("VC", cluster_raw) else cluster_raw
    result$isolates       <- c(result$isolates, isolate_name)
    result$isolate_labels <- c(result$isolate_labels,
                               paste0(isolate_name, " (", cluster_display, ", ", serogroup, ")"))
    result$clusters       <- c(result$clusters, cluster_display)
    result$serogroups     <- c(result$serogroups, serogroup)
    result$cluster_types  <- c(result$cluster_types, cluster_type)
  }
  result$n       <- length(result$isolates)
  result$n_known <- sum(result$cluster_types == "known")
  result$n_novel <- sum(result$cluster_types == "novel")
  result
}


# does this isolate count toward the GTFCC total? mirrors the inclusion rule the reports apply when they build that count, so anything already reported there never also shows up as an isolate of interest. the rule is toxin genes plus a definitive or probable lineage category. quality_concerns is kept in the signature for callers that pass it, but is unused.
.counts_toward_gtfcc <- function(isolate_name, isolate_data, quality_concerns = NULL) {
  if (!isTRUE(isolate_data$supporting_markers$has_toxigenic)) return(FALSE)
  isolate_data$category %in% c("definitive", "probable")
}


# serogroup O1, serogroup O139 or serogroups O1 and O139, depending whats actually in the set - the reports name the serogroup rather than saying an epidemic serogroup.
.serogroup_phrase <- function(serogroups, with_noun = TRUE) {
  present <- intersect(c("O1", "O139"), unique(serogroups))
  if (length(present) == 0) return("")
  noun <- if (!with_noun) "" else if (length(present) == 1) "serogroup " else "serogroups "
  paste0(noun, paste(present, collapse = " and "))
}


# the distinct PopPUNK clusters involved, e.g. "VC13 and VC49", truncated on long lists.
.cluster_phrase <- function(clusters, max_shown = 4) {
  distinct <- unique(clusters)
  numeric_key <- suppressWarnings(as.numeric(sub("^VC", "", distinct)))
  distinct <- distinct[order(is.na(numeric_key), numeric_key, distinct)]
  if (length(distinct) == 0) return("")
  if (length(distinct) > max_shown) {
    remaining <- length(distinct) - max_shown
    return(paste0(paste(head(distinct, max_shown), collapse = ", "), " and ", remaining,
                  if (remaining == 1) " further cluster" else " further clusters"))
  }
  if (length(distinct) == 1) return(distinct)
  if (length(distinct) == 2) return(paste(distinct, collapse = " and "))
  paste0(paste(head(distinct, -1), collapse = ", "), " and ", tail(distinct, 1))
}


# escape LaTeX special characters in a DATA value before it goes into one of the banner functions. the banners emit raw LaTeX which pandoc passes straight through, so anything interpolated has to be escaped here - a merged cluster like 9_12 otherwise hits LaTeX as a subscript outside math mode & kills the whole PDF.
.latex_escape <- function(x) {
  x <- gsub("\\\\", "\001", x)
  x <- gsub("([&%$#_{}])", "\\\\\\1", x)
  x <- gsub("~", "\\\\textasciitilde{}", x)
  x <- gsub("\\^", "\\\\textasciicircum{}", x)
  gsub("\001", "\\textbackslash{}", x, fixed = TRUE)
}


# RESIDUAL ISOLATES - everything left once the 3 flags have taken their isolates.
#
# counted from the assessments own results rather than by subtracting the flag totals, so the no. cant drift if a flags rule changes. also counts how many still carry a complete toxin profile - those are toxigenic non-7PET isolates of no epidemic serogroup, & little or no evidence on its own would hide the one fact about them a reader would want.
summarise_residual_isolates <- function(enhanced_results, flagged_isolates = character(0)) {
  result <- list(n = 0, n_toxigenic = 0, isolates = character(0))
  if (is.null(enhanced_results) || is.null(enhanced_results$detailed_results) ||
      length(enhanced_results$detailed_results) == 0) {
    return(result)
  }
  flagged <- toupper(trimws(as.character(flagged_isolates)))
  for (isolate_name in names(enhanced_results$detailed_results)) {
    if (toupper(trimws(isolate_name)) %in% flagged) next
    isolate_data <- enhanced_results$detailed_results[[isolate_name]]
    result$isolates <- c(result$isolates, isolate_name)
    if (isTRUE(isolate_data$supporting_markers$has_toxigenic)) {
      result$n_toxigenic <- result$n_toxigenic + 1
    }
  }
  result$n <- length(result$isolates)
  result
}


# the green no epidemic/pandemic potential banner - last in the sequence, so a reader sees red, orange, yellow & then whats left. only meaningful when something else WAS flagged: w/ nothing flagged theres no remainder & the all-clear banner already says so. returns "" in that case.
residual_isolates_banner_latex <- function(residual, isolate_count, something_else_flagged = TRUE) {
  if (is.null(residual) || is.null(residual$n) || residual$n < 1) return("")
  if (!isTRUE(something_else_flagged)) return("")
  pct <- .format_pct(residual$n, isolate_count)
  n <- residual$n
  paste0(
    "\\begin{tcolorbox}[colback=green!10,colframe=green!50!black,",
    "title={ISOLATES WITH NO EPIDEMIC/PANDEMIC POTENTIAL}]\n",
    "\\textbf{The remaining ", n, " of ", isolate_count, " ",
    if (isolate_count == 1) "isolate" else "isolates", " meeting quality thresholds",
    if (!is.na(pct)) paste0(" (", pct, "\\%)") else "",
    " show little or no evidence of epidemic or pandemic potential.}\n",
    if (residual$n_toxigenic > 0) {
      paste0("\n\\textit{Note that ", residual$n_toxigenic, " of ", if (n == 1) "these" else "these",
             " ", if (residual$n_toxigenic == 1) "carries" else "carry",
             " both cholera toxin genes (\\textit{ctxA} and \\textit{ctxB}) but ",
             if (residual$n_toxigenic == 1) "shows" else "show",
             " no other evidence of the 7PET pandemic lineage.}\n")
    } else "",
    "\\end{tcolorbox}\n\n"
  )
}


# THE EXECUTIVE SUMMARYS SINGLE ASSESSMENT BANNER
#
# the Level 3 report gives each isolate category its own banner, which is fine when the banners are a whole section. the Executive Summary has one page for everything, where 4 boxes would spend a quarter of it on 4 numbers - so it carries ONE box, coloured & headed by the highest-priority category present, w/ every other category on a single Also detected line beneath.
#
# colour ladder: red (meets the GTFCC definition) -> orange (potential concern) -> yellow (interest) -> green (nothing but residual). deliberately NOT folded any further - a dataset whose only finding is a toxigenic non-7PET O1 isolate gets a yellow box, not a green one, because green is the fastest-read all-clear on the page & has to keep meaning nothing here to act on.
executive_assessment_banner_latex <- function(n_gtfcc, potential_concern, isolates_of_interest,
                                              n_residual, isolate_count,
                                              data_quality_acceptable = TRUE,
                                              quality_data_available = TRUE,
                                              assembly_quality_score = NA,
                                              missing_inputs = character(0)) {
  box <- function(back, frame, title, body, also = "") {
    paste0("\\begin{tcolorbox}[colback=", back, ",colframe=", frame, ",title={", title, "}]\n",
           "\\textbf{", body, "}\n",
           if (nzchar(also)) paste0("\n\\textit{", also, "}\n") else "",
           "\\end{tcolorbox}\n\n")
  }
  if (!isTRUE(quality_data_available)) {
    return(box("orange!10", "orange!50!black",
               "ASSESSMENT NOT PERFORMED - ASSEMBLY STATISTICS NOT SUPPLIED",
               paste0("Genome quality could not be assessed, so no public health assessment was ",
                      "performed. No conclusion about the GTFCC status of these isolates should be ",
                      "drawn from this report.")))
  }
  if (!isTRUE(data_quality_acceptable)) {
    return(box("orange!10", "orange!50!black", "ASSESSMENT INCONCLUSIVE - DATA QUALITY CONCERNS",
               paste0("Results inconclusive due to data quality concerns (score: ",
                      assembly_quality_score, "/3.0, threshold $\\geq$ 1.5).")))
  }
  # without the lineage or the toxin genes there's nothing to base the GTFCC call on - so the report says so, rather than showing the green "no isolates of concern" box.
  if (length(missing_inputs) > 0) {
    files <- paste(missing_inputs, collapse = " and ")
    return(box("orange!10", "orange!50!black",
               "ASSESSMENT NOT PERFORMED - REQUIRED DATA NOT SUPPLIED",
               paste0("The GTFCC status of these isolates could not be assessed because the ", files,
                      if (length(missing_inputs) == 1) " file was" else " files were",
                      " not supplied. This does not mean that no isolates of public health concern are present - ",
                      "supply ", if (length(missing_inputs) == 1) "this file" else "these files",
                      " and regenerate the report.")))
  }
  n_potential <- if (!is.null(potential_concern)) potential_concern$n else 0
  n_interest  <- if (!is.null(isolates_of_interest)) isolates_of_interest$n else 0
  pct <- function(n) {
    p <- .format_pct(n, isolate_count)
    if (is.na(p)) "" else paste0(" (", p, "\\%)")
  }
  of_total <- function(n) paste0(n, " of ", isolate_count, " ",
                                 if (isolate_count == 1) "isolate" else "isolates",
                                 " meeting quality thresholds", pct(n))
  # every category EXCEPT the one already in the headline, so nothing is stated twice..
  also_line <- function(exclude) {
    items <- c(
      if (!("gtfcc" %in% exclude) && n_gtfcc > 0)
        paste0(n_gtfcc, " meeting the GTFCC definition"),
      if (!("potential" %in% exclude) && n_potential > 0)
        paste0(n_potential, " potential ", if (n_potential == 1) "isolate" else "isolates",
               " of concern (7PET lineage, incomplete toxin genes)"),
      if (!("interest" %in% exclude) && n_interest > 0)
        paste0(n_interest, " ", if (n_interest == 1) "isolate" else "isolates",
               " of interest (toxigenic ", .serogroup_phrase(isolates_of_interest$serogroups,
                                                             with_noun = FALSE), ", not 7PET)"),
      if (!("residual" %in% exclude) && n_residual > 0)
        paste0(n_residual, " with no epidemic/pandemic potential")
    )
    if (length(items) == 0) return("")
    paste0("Also detected: ", paste(items, collapse = "; "), ".")
  }
  if (n_gtfcc > 0) {
    box("red!10", "red!50!black",
        paste0(toupper(if (n_gtfcc == 1) "ISOLATE" else "ISOLATES"), " OF PUBLIC HEALTH CONCERN"),
        paste0(if (n_gtfcc == 1) "Isolate" else "Isolates", " of concern detected - ", of_total(n_gtfcc),
               " ", if (n_gtfcc == 1) "meets" else "meet", " the GTFCC definition for cholera."),
        also_line("gtfcc"))
  } else if (n_potential > 0) {
    box("orange!10", "orange!50!black", "POTENTIAL ISOLATES OF CONCERN - FURTHER INVESTIGATION NEEDED",
        paste0("No isolates meet the GTFCC definition for cholera. ", of_total(n_potential), " ",
               if (n_potential == 1) "belongs" else "belong",
               " to the 7PET pandemic lineage but ",
               if (n_potential == 1) "does not carry" else "do not carry",
               " complete cholera toxin genes - further investigation is recommended before ",
               if (n_potential == 1) "its" else "their", " GTFCC status can be confirmed."),
        also_line("potential"))
  } else if (n_interest > 0) {
    box("yellow!15", "yellow!60!black", "ISOLATES OF INTEREST",
        paste0("No isolates of epidemic/pandemic potential were detected. ", of_total(n_interest),
               " ", if (n_interest == 1) "is a toxigenic " else "are toxigenic ",
               .serogroup_phrase(isolates_of_interest$serogroups),
               if (n_interest == 1) " isolate" else " isolates",
               " that ", if (n_interest == 1) "is" else "are",
               " not 7PET - capable of sporadic cases and localised outbreaks, not epidemic cholera."),
        also_line("interest"))
  } else {
    box("green!10", "green!50!black", "NO ISOLATES OF PUBLIC HEALTH CONCERN",
        paste0("No isolates of epidemic/pandemic potential detected - none of the ", isolate_count,
               " ", if (isolate_count == 1) "isolate" else "isolates",
               " meeting quality thresholds ", if (isolate_count == 1) "meets" else "meet",
               " the GTFCC definition for cholera."),
        "")
  }
}


# the yellow isolates of interest banner for the PDF reports. third in the severity sequence: red (meets the GTFCC definition), orange (7PET but incomplete toxin profile), yellow (toxigenic epidemic serogroup but confidently not 7PET).
isolates_of_interest_banner_latex <- function(interest, isolate_count) {
  if (is.null(interest) || is.null(interest$n) || interest$n < 1) return("")
  n <- interest$n
  pct <- .format_pct(n, isolate_count)
  # every interpolated value gets escaped - this is raw LaTeX, so a merged cluster like 9_12 would otherwise reach the engine as a subscript & abort the whole render.
  serogroup_text <- .latex_escape(.serogroup_phrase(interest$serogroups))
  serogroup_bare <- .latex_escape(.serogroup_phrase(interest$serogroups, with_noun = FALSE))
  cluster_text   <- .latex_escape(.cluster_phrase(interest$clusters))
  paste0(
    "\\begin{tcolorbox}[colback=yellow!15,colframe=yellow!60!black,",
    "title={ISOLATES OF INTEREST}]\n",
    "\\textbf{", if (n == 1) "Isolate" else "Isolates", " of interest detected - ",
    n, " of ", isolate_count, " ", if (isolate_count == 1) "isolate" else "isolates",
    " meeting quality thresholds", if (!is.na(pct)) paste0(" (", pct, "\\%)") else "", " ",
    if (n == 1) {
      paste0("is a toxigenic \\textit{V. cholerae} isolate of ", serogroup_text)
    } else {
      paste0("are toxigenic \\textit{V. cholerae} isolates of ", serogroup_text)
    },
    # not assigned to the 7PET lineage rather than non-7PET, because a novel-cluster isolate hasnt been placed anywhere - calling it non-7PET would claim more than PopPUNK has established.
    " that ", if (n == 1) "has" else "have", " not been assigned to the 7PET lineage (PopPUNK ",
    if (length(unique(interest$clusters)) == 1) "cluster " else "clusters ",
    cluster_text, ").}\n\n",
    "\\textit{",
    if (n == 1) "It carries" else "They carry", " both cholera toxin genes but ",
    if (n == 1) "is" else "are", " not assigned to 7PET, so ",
    if (n == 1) "it falls" else "they fall",
    " outside the GTFCC definition for cholera and ", if (n == 1) "is" else "are",
    " not expected to cause epidemic cholera. Toxigenic non-7PET ",
    serogroup_bare,
    " isolates can nonetheless cause sporadic cases and localised outbreaks.}\n",
    "\\end{tcolorbox}\n\n"
  )
}


# spell out which PopPUNK situation each isolate of interest is in - a known non-VC1 cluster (a settled non-7PET call) or a novel cluster (an unplaced genome). always ends w/ a trailing space so it drops straight into the paragraph.
.interest_lineage_sentence <- function(interest) {
  known_clusters <- unique(interest$clusters[interest$cluster_types == "known"])
  novel_clusters <- unique(interest$clusters[interest$cluster_types == "novel"])
  n_known <- interest$n_known
  n_novel <- interest$n_novel
  # a single isolate reads as "It belongs to ..." rather than the stilted "Of these, 1 belongs ...".
  single <- (n_known + n_novel) == 1
  known_part <- if (n_known > 0) {
    paste0(if (single) "It belongs" else paste0(n_known, if (n_known == 1) " belongs" else " belong"),
           if (length(known_clusters) == 1) " to a non-7PET PopPUNK cluster (" else " to non-7PET PopPUNK clusters (",
           .cluster_phrase(known_clusters), ")")
  } else NULL
  novel_part <- if (n_novel > 0) {
    paste0(if (single) "It is" else paste0(n_novel, if (n_novel == 1) " is" else " are"),
           if (length(novel_clusters) == 1) " assigned to the novel PopPUNK cluster " else " assigned to novel PopPUNK clusters ",
           .cluster_phrase(novel_clusters))
  } else NULL
  parts <- c(known_part, novel_part)
  if (length(parts) == 0) return("")
  if (single) return(paste0(parts[1], ". "))
  paste0("Of these, ", paste(parts, collapse = " and "), ". ")
}


# the matching Isolates of Interest paragraph for an Implications of Findings section, in markdown (Level 2) or LaTeX (Level 3) from one source, same as potential_concern_paragraph().
isolates_of_interest_paragraph <- function(interest, total_isolates, latex = FALSE) {
  if (is.null(interest) || is.null(interest$n) || interest$n < 1) return("")
  n <- interest$n
  bold <- function(x) if (latex) paste0("\\textbf{", x, "}") else paste0("**", x, "**")
  ital <- function(x) if (latex) paste0("\\textit{", x, "}") else paste0("*", x, "*")
  pct_sign <- if (latex) "\\%" else "%"
  pct <- .format_pct(n, total_isolates)
  paragraph <- paste0(
    bold("Isolates of Interest:"), " ",
    n, " of ", total_isolates, " isolates",
    if (!is.na(pct)) paste0(" (", pct, pct_sign, ")") else "", " ",
    if (n == 1) "carries" else "carry", " both cholera toxin genes (", ital("ctxA"), " and ",
    ital("ctxB"), ") and ", if (n == 1) "is" else "are", " predicted to be ",
    .serogroup_phrase(interest$serogroups), ", but ", if (n == 1) "has" else "have",
    " not been assigned to the 7PET lineage. ",
    # the 2 lineage situations read very differently so theyre spelled out separately - a known non-VC1 cluster is a settled call, a novel cluster is an unplaced genome.
    .interest_lineage_sentence(interest),
    if (n == 1) "It therefore does" else "They therefore do",
    " not meet the GTFCC definition for cholera, which requires the 7PET pandemic lineage, and ",
    if (n == 1) "is" else "are", " not included in the count above. These lineages are not ",
    "associated with epidemic cholera, but toxigenic non-7PET ",
    .serogroup_phrase(interest$serogroups, with_noun = FALSE),
    " isolates are capable of causing sporadic cases and localised outbreaks.",
    if (interest$n_novel > 0) {
      paste0(" Note that a novel PopPUNK cluster assignment is not in itself evidence of a non-7PET ",
             "lineage - it means the genome did not match any lineage in the PopPUNK database. ",
             if (interest$n_novel == 1) "This isolate carries" else "These isolates carry",
             " no 7PET-associated sequence type (ST69/ST515), but ",
             if (interest$n_novel == 1) "its" else "their",
             " placement should be confirmed against the phylogenetic tree.")
    } else ""
  )
  labels <- interest$isolate_labels
  if (length(labels) > 0) {
    paragraph <- if (length(labels) > 5) {
      paste0(paragraph, " Isolates: ", paste(head(labels, 5), collapse = "; "), " and ",
             length(labels) - 5, " other ",
             if (length(labels) - 5 == 1) "isolate" else "isolates", ".")
    } else {
      paste0(paragraph, " Isolates: ", paste(labels, collapse = "; "), ".")
    }
  }
  paragraph
}


# formattign percentages in the implications paragraphs 
# SNP distances are counts, so every SNP figure a report prints is shown as a whole number - there is no half a SNP. a
# median of an even number of pairs, & the quartiles, land on .5/.25/.75 for integer data, which is where "13.5 SNPs" came
# from. base round() would also round half to even (round(12.5) is 12 but round(13.5) is 14), so .5 is pushed up here
# consistently instead. only the printed figure is rounded - the diversity thresholds are still tested against the exact
# value, so a band is never widened by rounding. used by all 4 report templates so they agree.
format_snp_count <- function(x) {
  out <- rep(NA_character_, length(x))
  ok <- !is.na(x) & is.finite(x)
  if (any(ok)) out[ok] <- formatC(floor(as.numeric(x[ok]) + 0.5), format = "d")
  out
}


# the same rounding as a number, for callers that need it numerically (e.g. pluralising "1 SNP" vs "2 SNPs").
round_snp_count <- function(x) floor(as.numeric(x) + 0.5)


format_pct_value <- function(x, digits = 1) {
  out <- rep(NA_character_, length(x))
  ok <- !is.na(x) & is.finite(x)
  if (any(ok)) {
    formatted <- sprintf(paste0("%.", digits, "f"), round(x[ok], digits))
    out[ok] <- sub("\\.0+$", "", formatted)
  }
  out
}


.format_pct <- function(count, total) {
  if (is.null(total) || is.na(total) || total <= 0) return(NA_character_)
  format_pct_value(count / total * 100)
}


# the closing Isolates that Do Not Meet the GTFCC Definition paragraph. its job is the arithmetic - every quality-passing isolate outside the GTFCC count has to be accounted for. isolates already described in full above get summarised in one clause & cross-referenced rather than restated category by category, so only the categories that appear nowhere else are spelled out.
non_qualifying_paragraph <- function(lineage_only, toxigenic_only, unassignable, no_evidence,
                                     total_isolates, potential_concern = NULL,
                                     isolates_of_interest = NULL, latex = FALSE,
                                     heading = "Isolates that Do Not Meet the GTFCC Definition:",
                                     see_other_reports = FALSE) {
  total <- lineage_only + toxigenic_only + unassignable + no_evidence
  if (total < 1) return("")
  bold <- function(x) if (latex) paste0("\\textbf{", x, "}") else paste0("**", x, "**")
  ital <- function(x) if (latex) paste0("\\textit{", x, "}") else paste0("*", x, "*")
  pct_sign <- if (latex) "\\%" else "%"
  pct_of <- function(n) {
    p <- .format_pct(n, total_isolates)
    if (is.na(p)) "" else paste0(" (", p, pct_sign, ")")
  }
  isolates_word <- function(n) if (n == 1) "isolate" else "isolates"
  n_pc  <- if (!is.null(potential_concern)) potential_concern$n else 0
  n_ioi <- if (!is.null(isolates_of_interest)) isolates_of_interest$n else 0
  # what is left in each category once the isolates described above are taken out of it.
  rem_lineage <- max(0, lineage_only -
                       (if (!is.null(potential_concern)) potential_concern$n_incomplete_toxin else 0))
  rem_toxigenic <- max(0, toxigenic_only -
                         (if (!is.null(isolates_of_interest)) isolates_of_interest$n_known else 0))
  rem_unassignable <- max(0, unassignable -
                            (if (!is.null(isolates_of_interest)) isolates_of_interest$n_novel else 0) -
                            (if (!is.null(potential_concern)) potential_concern$n_unresolved_lineage else 0))
  # toxigenic non-7PET isolates of no epidemic serogroup get folded into the little or no evidence group rather than given their own clause, since they carry no 7PET evidence beyond the toxin genes - but the toxin genes get named in a trailing note, because thats the one fact about them a reader would otherwise never see.
  residual <- rem_toxigenic + no_evidence
  parts <- c(
    if (rem_lineage > 0) paste0(rem_lineage, " ", isolates_word(rem_lineage), pct_of(rem_lineage), " ",
                                if (rem_lineage == 1) "belongs" else "belong",
                                " to the 7PET lineage (PopPUNK cluster VC1) but ",
                                if (rem_lineage == 1) "has" else "have",
                                " incomplete cholera toxin genes (", ital("ctxAB"), ")"),
    if (rem_unassignable > 0) paste0(rem_unassignable, " ", isolates_word(rem_unassignable), pct_of(rem_unassignable), " ",
                                     if (rem_unassignable == 1) "carries" else "carry",
                                     " complete cholera toxin genes but could not be assigned to a known PopPUNK lineage"),
    if (residual > 0) paste0(residual, " ", isolates_word(residual), pct_of(residual),
                             " show little or no evidence which may confirm them as 7PET lineage ",
                             "cholera as defined under the GTFCC definition for cholera",
                             if (rem_toxigenic > 0) {
                               paste0(" - note that ", rem_toxigenic, " of these ",
                                      if (rem_toxigenic == 1) "carries" else "carry",
                                      " both cholera toxin genes (", ital("ctxA"), " and ", ital("ctxB"),
                                      ") but ", if (rem_toxigenic == 1) "shows" else "show",
                                      " no other evidence of the 7PET pandemic lineage")
                             } else "")
  )
  join <- function(x) {
    if (length(x) == 0) return("")
    if (length(x) == 1) return(x)
    if (length(x) == 2) return(paste(x, collapse = ", and "))
    paste0(paste(head(x, -1), collapse = ", "), ", and ", tail(x, 1))
  }
  above_parts <- c(
    if (n_pc > 0)  paste0(n_pc, " as potential ", isolates_word(n_pc), " of concern"),
    if (n_ioi > 0) paste0(n_ioi, " as ", isolates_word(n_ioi), " of interest")
  )
  text <- paste0(bold(heading), " ", total, " of ", total_isolates, " ", isolates_word(total_isolates),
                 " meeting quality thresholds", pct_of(total), " do not meet the criteria outlined in ",
                 "the GTFCC definition for cholera. ")
  if (length(above_parts) > 0) {
    text <- paste0(text, n_pc + n_ioi, " of these ", if (n_pc + n_ioi == 1) "is" else "are",
                   " detailed above (", paste(above_parts, collapse = "; "), ").",
                   # w/ one category left, The remaining 25 isolates ... reads better than Of the remainder, 25 isolates ....
                   if (length(parts) == 1) paste0(" The remaining ", parts, ".")
                   else if (length(parts) > 1) paste0(" Of the remainder, ", join(parts), ".")
                   else "")
  } else {
    text <- paste0(text, join(parts), ".")
  }
  if (see_other_reports) {
    text <- paste0(text, " (", ital(paste0("See level 1 or level 2 reports for details on individual ",
                                           isolates_word(total))), ")")
  }
  text
}


# the full Potential Isolates of Concern paragraph for an Implications of Findings section, built once here so the Level 2 (markdown) & Level 3 (LaTeX) reports say the same thing in their own markup. returns "" when theres nothing to report. total_isolates is the quality-passing denominator the section works in.
potential_concern_paragraph <- function(potential_concern, total_isolates, latex = FALSE) {
  if (is.null(potential_concern) || is.null(potential_concern$n) || potential_concern$n < 1) return("")
  n <- potential_concern$n
  bold  <- function(x) if (latex) paste0("\\textbf{", x, "}") else paste0("**", x, "**")
  ital  <- function(x) if (latex) paste0("\\textit{", x, "}") else paste0("*", x, "*")
  pct_sign <- if (latex) "\\%" else "%"
  pct <- .format_pct(n, total_isolates)
  paragraph <- paste0(
    bold("Potential Isolates of Concern - Further Investigation Needed:"), " ",
    n, " of ", total_isolates, " isolates",
    if (!is.na(pct)) paste0(" (", pct, pct_sign, ")") else "", " ",
    .potential_concern_criterion_phrase(potential_concern, latex = latex), ". ",
    ctx_profile_sentence(potential_concern, latex = latex),
    if (n == 1) {
      paste0("This isolate therefore does not fully meet the GTFCC definition for cholera and is not ",
             "included in the count above - but it should not be read as a negative: ",
             .potential_concern_rationale(potential_concern),
             " Further investigation of this isolate is recommended before its GTFCC status can be ",
             "confirmed.")
    } else {
      paste0("These isolates therefore do not fully meet the GTFCC definition for cholera and are not ",
             "included in the count above - but they should not be read as negatives: ",
             .potential_concern_rationale(potential_concern),
             " Further investigation of these isolates is recommended before their GTFCC status can ",
             "be confirmed.")
    }
  )
  # name the isolates so a reader can go find them, truncated on long lists the same way the surrounding implications text does.
  labels <- potential_concern$isolate_labels
  if (length(labels) > 0) {
    paragraph <- if (length(labels) > 5) {
      paste0(paragraph, " Isolates: ", paste(head(labels, 5), collapse = "; "), " and ",
             length(labels) - 5, " other ",
             if (length(labels) - 5 == 1) "isolate" else "isolates", ".")
    } else {
      paste0(paragraph, " Isolates: ", paste(labels, collapse = "; "), ".")
    }
  }
  paragraph
}


generate_tabular_summary <- function(values) {
  if (is.null(values$df_metadata)) {
    return(data.frame(Error = "Missing metadata file"))
  }
  # start w/ the metadata as the base.
  metadata <- values$df_metadata
  # ensure that we have a consistent ID column to join on (NAME is usually the isolate identifier but because we sometimes use clean_names it can be lowercase and some files also use Genome.Name also which is confusing so this way we make sure we get everything).
  id_col <- NULL
  possible_id_cols <- c("NAME", "name", "Genome.Name", "Genome Name", "genome.name", "genome name", "isolate", "id")
  for (col in possible_id_cols) {
    if (col %in% names(metadata)) {
      id_col <- col
      break
    }
  }
  if (is.null(id_col)) {
    return(data.frame(Error = "Could not identify isolate ID column in metadata"))
  }
  summary_df <- data.frame(
    Isolate_ID = metadata[[id_col]],
    stringsAsFactors = FALSE
  )
  metadata_mapping <- list(
    "Collection_Date" = c("DATE", "Date", "date", "collection_date", "Collection Date"), 
    "Country" = c("COUNTRY", "Country", "country"),
    "Isolation_Source" = c("ISOLATION", "Isolation", "isolation", "SOURCE", "Source", "source", "Sample source"),
    "Detailed_Source"  = c("SOURCE", "Source", "source", "SOURCE.(DETAILED)", "SOURCE (DETAILED)", "Source (Detailed)", "source_detailed", "SOURCE_DETAILED", "Sample source"),
    "Longitude" = c("LONGITUDE", "Longitude", "longitude", "long", "LONG"),
    "Latitude" = c("LATITUDE", "Latitude", "latitude", "lat", "LAT"),
    "AMR_Risk_Category" = c("AMR_RISK", "AMR.RISK", "amr_risk", "amr.risk"),
    "AMR_Phenotype" = c("AMR.PHENOTYPE", "AMR_PHENOTYPE", "amr.phenotype", "amr_phenotype", "AMR Phenotype")
  )
  # function to find column in metadata based on possible names.
  find_column <- function(df, possible_names) {
    for (name in possible_names) {
      if (name %in% names(df)) {
        return(name)
      }
    }
    # try case-insensitive matching if not found.
    for (name in possible_names) {
      matches <- grep(paste0("^", name, "$"), names(df), ignore.case = TRUE)
      if (length(matches) > 0) {
        return(names(df)[matches[1]])
      }
    }
    return(NULL)
  }
  # add each mapped metadata column (if exists).
  for (target_col in names(metadata_mapping)) {
    source_col <- find_column(metadata, metadata_mapping[[target_col]])
    if (!is.null(source_col)) {
      summary_df[[target_col]] <- metadata[[source_col]]
    }
  }
  # add typing info if avail.
  if (!is.null(values$df_typing)) {
    typing_id_col <- find_column(values$df_typing, possible_id_cols)
    if (!is.null(typing_id_col)) {
      typing_col_mapping <- list(
        "Lineage" = c("vc", "VC", "lineage", "LINEAGE", "Lineage", "typing/PopPUNK/Lineage"),
        "Sublineage" = c("GENO7PET SUBLINEAGE", "geno7pet_sublineage", "Geno7PET Sublineage", "typing/Geno7PET/Sublineage", "typing_geno7pet_sublineage", "sublineage", "SUBLINEAGE", "Sublineage"),
        "Serogroup" = c("v_cholerae_serogroup", "V_CHOLERAE_SEROGROUP", "V. CHOLERAE SEROGROUP", "V..CHOLERAE.SEROGROUP", "V CHOLERAE SEROGROUP", "v. cholerae serogroup", "V. Cholerae Serogroup", "v..cholerae.serogroup", "serogroup", "SEROGROUP", "Serogroup", "typing/Vista/Serogroup"),
        "MLST_ST" = c("mlst_st_non_o1_o139_pub_mlst", "MLST_ST", "mlst_st", "ST", "st", "typing/MLST/ST"),
        "Inc_Types" = c("Inc Types", "INC TYPES", "inc_types", "Inc.Types", "typing/PlasmidFinder/Inc Types")
      )
      # find which columns exist in the typing data.
      typing_cols <- c(typing_id_col)
      for (target_col in names(typing_col_mapping)) {
        source_col <- find_column(values$df_typing, typing_col_mapping[[target_col]])
        if (!is.null(source_col)) {
          typing_cols <- c(typing_cols, source_col)
        }
      }
      if (length(typing_cols) > 1) {
        typing_df <- values$df_typing[, typing_cols, drop = FALSE]
        colnames(typing_df)[colnames(typing_df) == typing_id_col] <- "Isolate_ID"
        # rename columns to standardised names.
        for (target_col in names(typing_col_mapping)) {
          source_col <- find_column(typing_df, typing_col_mapping[[target_col]])
          if (!is.null(source_col) && source_col != target_col) {
            colnames(typing_df)[colnames(typing_df) == source_col] <- target_col
          }
        }
        summary_df <- merge(summary_df, typing_df, by = "Isolate_ID", all.x = TRUE)
        # Geno7PET only applies within 7PET (PopPUNK cluster 1), so the class gets resolved against the isolates cluster here exactly as it is for the tooltips & popups, rather than left to read as a real sublineage call.
        if (all(c("Lineage", "Sublineage") %in% names(summary_df))) {
          sublineage_status <- geno7pet_gate_status(summary_df$Lineage)
          summary_df$Sublineage[.is_geno7pet_unclassifiable(summary_df$Sublineage)] <- GENO7PET_UNCLASSIFIABLE_TEXT
          summary_df$Sublineage[!is.na(sublineage_status) & sublineage_status == "NON_7PET"]  <- GENO7PET_NON_7PET_TEXT
          summary_df$Sublineage[!is.na(sublineage_status) & sublineage_status == "UNCERTAIN"] <- GENO7PET_UNCERTAIN_TEXT
        }
      }
    }
  }
  # add key AMR info.
  if (!is.null(values$amr)) {
    amr_id_col <- find_column(values$amr, possible_id_cols)
    if (!is.null(amr_id_col)) {
      # look for 4 key antibiotics.
      key_abx_mapping <- list(
        "Doxycycline" = c("Doxycycline", "doxycycline", "DOXYCYCLINE", "Doxy", "doxy", "DOXY", "DOX", "dox", "antibiotics/Doxycycline"),
        "Azithromycin" = c("Azithromycin", "azithromycin", "AZITHROMYCIN", "Azith", "azith", "AZITH", "AZM", "azm", "antibiotics/Azithromycin"),
        "Ciprofloxacin" = c("Ciprofloxacin", "ciprofloxacin", "CIPROFLOXACIN", "Cipro", "cipro", "CIPRO", "CIP", "cip", "antibiotics/Ciprofloxacin"),
        "Tetracycline" = c("Tetracycline", "tetracycline", "TETRACYCLINE", "Tetra", "tetra", "TETRA", "TET", "tet", "antibiotics/Tetracycline")
      )
      # find which antibiotics exist in the AMR data.
      amr_cols <- c(amr_id_col)
      found_abx <- list()
      for (abx in names(key_abx_mapping)) {
        found_col <- find_column(values$amr, key_abx_mapping[[abx]])
        if (!is.null(found_col)) {
          amr_cols <- c(amr_cols, found_col)
          found_abx[[found_col]] <- abx  
        }
      }
      if (length(amr_cols) > 1) {
        amr_df <- values$amr[, amr_cols, drop = FALSE]
        colnames(amr_df)[colnames(amr_df) == amr_id_col] <- "Isolate_ID"
        # rename columns to standardised antibiotic names.
        for (col in names(found_abx)) {
          if (col %in% colnames(amr_df)) {
            colnames(amr_df)[colnames(amr_df) == col] <- found_abx[[col]]
          }
        }
        summary_df <- merge(summary_df, amr_df, by = "Isolate_ID", all.x = TRUE)
      }
    }
  }
  # add key virulence info.
  if (!is.null(values$vir)) {
    vir_id_col <- find_column(values$vir, possible_id_cols)
    if (!is.null(vir_id_col)) {
      # look for key virulence genes.
      vir_gene_mapping <- list(
        "ctxA" = c("ctxA", "CTXA", "ctx_a", "CTX_A", "virulence/ctxA"),
        "ctxB" = c("ctxB", "CTXB", "ctx_b", "CTX_B", "virulence/ctxB"),
        "VPI1_island" = c("VPI-1 genomic island", "VPI-1.genomic.island", "virulence/VPI-1 genomic island"),
        "TCP_cluster" = c("TCP cluster", "TCP.cluster", "tcp_cluster", "TCP", "tcp", "virulence/TCP cluster")
      )
      # find which virulence genes exist in the data.
      vir_cols <- c(vir_id_col)
      found_genes <- list()
      for (gene in names(vir_gene_mapping)) {
        found_col <- find_column(values$vir, vir_gene_mapping[[gene]])
        if (!is.null(found_col)) {
          vir_cols <- c(vir_cols, found_col)
          found_genes[[found_col]] <- gene  
        }
      }
      if (length(vir_cols) > 1) {
        vir_df <- values$vir[, vir_cols, drop = FALSE]
        colnames(vir_df)[colnames(vir_df) == vir_id_col] <- "Isolate_ID"
        # rename columns to standardised gene names.
        for (col in names(found_genes)) {
          if (col %in% colnames(vir_df)) {
            colnames(vir_df)[colnames(vir_df) == col] <- found_genes[[col]]
          }
        }
        summary_df <- merge(summary_df, vir_df, by = "Isolate_ID", all.x = TRUE)
      }
    }
  }
  # add assembly stats if avail.
  if (!is.null(values$df_stats)) {
    stats_id_col <- find_column(values$df_stats, possible_id_cols)
    if (!is.null(stats_id_col)) {
      stats_mapping <- list(
        "Genome_Size" = c("Total.length", "TOTAL.LENGTH", "total_length", "genome_size", "GENOME_SIZE", "GENOME LENGTH", "GENOME.LENGTH", "GENOME_LENGTH", "genome length", "genome.length", "genome_length", "Genome Length", "Genome.Length", "Genome_Length", "assemblyStats/Genome length"),
        "Contig_Count" = c("No..contigs", "NO..CONTIGS", "contig_count", "CONTIG_COUNT", "contigs", "CONTIGS", "assemblyStats/No. contigs"),
        "N50" = c("N50", "n50", "assemblyStats/N50"),
        "GC_Content" = c("%.GC.CONTENT", "% GC CONTENT", "%_GC_CONTENT", "% gc content", "%.gc.content", "%_gc_content", "%.GC.Content", "assemblyStats/GC content")
      )
      # find which stats exist in data.
      stats_cols <- c(stats_id_col)
      found_stats <- list()
      for (stat in names(stats_mapping)) {
        found_col <- find_column(values$df_stats, stats_mapping[[stat]])
        if (!is.null(found_col)) {
          stats_cols <- c(stats_cols, found_col)
          found_stats[[found_col]] <- stat 
        }
      }
      if (length(stats_cols) > 1) {
        stats_df <- values$df_stats[, stats_cols, drop = FALSE]
        colnames(stats_df)[colnames(stats_df) == stats_id_col] <- "Isolate_ID"
        # rename columns to standardised names as per.
        for (col in names(found_stats)) {
          if (col %in% colnames(stats_df)) {
            colnames(stats_df)[colnames(stats_df) == col] <- found_stats[[col]]
          }
        }
        summary_df <- merge(summary_df, stats_df, by = "Isolate_ID", all.x = TRUE)
      }
    }
  }
     # reorder columns into a logical sequence. #
  col_order <- c(
    "Isolate_ID", "Lineage", "Sublineage", "Serogroup", "MLST_ST", "Inc_Types",
    "Collection_Date", "Country", "Isolation_Source", "Detailed_Source", "Longitude", "Latitude",
    "AMR_Risk_Category", "AMR_Phenotype", "Doxycycline", "Azithromycin", "Ciprofloxacin", "Tetracycline",
    "ctxA", "ctxB", "VPI1_island", "TCP_cluster", 
    "Genome_Size", "Contig_Count", "N50", "Average_Coverage"
  )
  # only include columns that actually exist in df.
  col_order <- col_order[col_order %in% names(summary_df)]
  remaining_cols <- setdiff(names(summary_df), col_order)
  col_order <- c(col_order, remaining_cols)
  # reorder columns.
  summary_df <- summary_df[, col_order]
  # log.
  message("Tabular summary generated with columns: ", paste(names(summary_df), collapse = ", "))
  return(summary_df)
}


# function to detect what level of precision the users date input has - needed for sample timeline in level 1 report - this returns: "day" (full date), "month" (month + year), or "year" (year only).
detect_date_precision <- function(date_value) {
  value <- as.character(date_value)
  if (is.na(value) || trimws(value) == "") {
    return(NA_character_)
  }
  clean_value <- trimws(value)
  # get rid of suffixes like 1st, 2nd, 3rd, 4th etc...
  clean_value <- gsub("\\b(\\d{1,2})(st|nd|rd|th)\\b", "\\1", clean_value, ignore.case = TRUE)
  # YEAR ONLY: Just a 4-digit number like "2022".
  if (grepl("^\\d{4}$", clean_value)) {
    return("year")
  }
  # MONTH + YEAR patterns (no day component).
  month_year_patterns <- c( # what each means...
    "^[A-Za-z]+ \\d{4}$", # "February 2022" or "Feb 2022".
    "^\\d{1,2}/\\d{4}$", # "02/2022".
    "^\\d{1,2}-\\d{4}$", # "02-2022".
    "^\\d{4}-\\d{1,2}$", # "2022-02".
    "^\\d{4}/\\d{1,2}$" # "2022/02".
  )
  for (pattern in month_year_patterns) {
    if (grepl(pattern, clean_value, ignore.case = TRUE)) {
      return("month")
    }
  }
  # FULL DATE: If we get here & it looks like it has a day component:
  full_date_patterns <- c(
    "\\d{1,2}[/-]\\d{1,2}[/-]\\d{2,4}", # various numeric formats...
    "\\d{1,2} [A-Za-z]+ \\d{4}", # "21 February 2022".
    "[A-Za-z]+ \\d{1,2},? \\d{4}", # "February 21, 2022".
    "\\d{4}[/-]\\d{1,2}[/-]\\d{1,2}" # ISO format "2022-02-21".
  )
  for (pattern in full_date_patterns) {
    if (grepl(pattern, clean_value, ignore.case = TRUE)) {
      return("day")
    }
  }
  # if we can find a year but nothing else, assume year precision:
  if (grepl("\\b(19|20)\\d{2}\\b", clean_value)) {
    return("year")
  }
  return(NA_character_)
}


# function to get the overall precision level for a dataset - this returns the coarsest precision found (if ANY are year-only, uses year aggregation) - this is also important for the timeline code to decide how to aggregate.
get_dataset_date_precision <- function(df) {
  if (!"date_precision" %in% names(df)) {
    return("day")  # default to day if we dont have precision info.
  }
  # get precision values, excluding NA's:
  precisions <- df$date_precision[!is.na(df$date_precision)]
  if (length(precisions) == 0) {
    return("day")
  }
  # if ANY dates are year-only, use year aggregation to prevent stacking:
  if ("year" %in% precisions) {
    return("year")
  }
  # if any are month-only, use month aggregation:
  if ("month" %in% precisions) {
    return("month")
  }
  # all dates have full day precision:
  return("day")
}


# function to parse different date formats & return standardised dates.
parse_date_for_display <- function(date_values) {
  parsed_dates <- rep(as.Date(NA), length(date_values))
  for (i in seq_along(date_values)) {
    value <- as.character(date_values[i])
    if (is.na(value) || trimws(value) == "") {
      parsed_dates[i] <- NA
      next
    }
    # clean the value & remove ordinals suffixes.
    clean_value <- trimws(value)
    clean_value <- gsub("\\b(\\d{1,2})(st|nd|rd|th)\\b", "\\1", clean_value, ignore.case = TRUE)
    parsed_date <- NA
    # strategy 1: if its just a year, create January 1st of that year.
    if (grepl("^\\d{4}$", clean_value)) {
      year_val <- as.numeric(clean_value)
      if (year_val >= 1900 && year_val <= 2030) {
        parsed_dates[i] <- as.Date(paste0(year_val, "-01-01"))
        next
      }
    }
    # strategy 2: try to parse as full date.
    date_formats <- c( # example different date formats:
      "%d %B %Y", # 21 February 2022.
      "%d %b %Y", # 21 Feb 2022.
      "%d/%m/%Y", # 21/02/2022.
      "%d-%m-%Y", # 21-02-2022.
      "%d.%m.%Y", # 21.02.2022.
      "%B %Y", # February 2022 -> will become 1st of month.
      "%b %Y", # Feb 2022 -> will become 1st of month.
      "%m/%Y", # 02/2022 -> will become 1st of month.
      "%m-%Y", # 02-2022 -> will become 1st of month.
      "%Y-%m-%d", # 2022-02-21.
      "%Y/%m/%d", # 2022/02/21.
      "%d-%B-%Y", # 21-February-2022.
      "%d %B, %Y", # 21 February, 2022.
      "%B %d, %Y", # February 21, 2022.
      "%d %b, %Y" # 21 Feb, 2022.
    )
    # give each date format a go
    for (fmt in date_formats) {
      tryCatch({
        test_date <- as.Date(clean_value, format = fmt)
        if (!is.na(test_date)) {
          parsed_dates[i] <- test_date
          break
        }
      }, error = function(e) NULL)
    }
    # if standard formats fail, try lubridate?
    if (is.na(parsed_dates[i])) {
      tryCatch({
        test_date <- dmy(clean_value)
        if (!is.na(test_date)) {
          parsed_dates[i] <- test_date
        }
      }, error = function(e) {
        tryCatch({
          test_date <- mdy(clean_value)
          if (!is.na(test_date)) {
            parsed_dates[i] <- test_date
          }
        }, error = function(e) {
          tryCatch({
            test_date <- ymd(clean_value)
            if (!is.na(test_date)) {
              parsed_dates[i] <- test_date
            }
          }, error = function(e) NULL)
        })
      })
    }
    # last resort here- if we can extract a year, use January 1st of that year...
    if (is.na(parsed_dates[i])) {
      year_match <- regmatches(clean_value, regexpr("\\b(19|20)\\d{2}\\b", clean_value))
      if (length(year_match) > 0) {
        year_val <- as.numeric(year_match[1])
        if (year_val >= 1900 && year_val <= 2030) {
          parsed_dates[i] <- as.Date(paste0(year_val, "-01-01"))
        }
      }
    }
  }
  return(parsed_dates)
}


# SIMPLIFIED function to add parsed dates to dataframe.
add_parsed_dates <- function(df, date_col_name = NULL) {
  # find date column.
  if (is.null(date_col_name)) {
    # include DATE.1 as fallback for duplicate column scenarios.
    possible_names <- c("date", "DATE", "Date", "DATE.1", "date.1", 
                        "collection_date", "COLLECTION_DATE", "year", "YEAR")
    for (name in possible_names) {
      if (name %in% names(df)) {
        date_col_name <- name
        break
      }
    }
  }
  if (is.null(date_col_name) || !date_col_name %in% names(df)) {
    df$parsed_date <- as.Date(NA)
    df$date_precision <- NA_character_
    return(df)
  }
  # parse dates.
  df$parsed_date <- parse_date_for_display(df[[date_col_name]])
  # also detect & store the precision for each date.
  df$date_precision <- sapply(df[[date_col_name]], detect_date_precision)
  return(df)
}


# create date range function.
create_date_range_summary <- function(df) {
  # add parsed dates.
  if (!"parsed_date" %in% names(df)) {
    df <- add_parsed_dates(df)
  }
  # get valid dates.
  valid_dates <- df$parsed_date[!is.na(df$parsed_date)]
  if (length(valid_dates) == 0) {
    return("Date range unavailable")
  }
  # sort dates to get proper chronological order.
  valid_dates <- sort(valid_dates)
  min_date <- min(valid_dates)
  max_date <- max(valid_dates)
  # find which rows correspond to min and max dates.
  min_row <- which(df$parsed_date == min_date)[1]  # take 1st match.
  max_row <- which(df$parsed_date == max_date)[1]  # take 1st match.
  # try get OG date column to preserve formatting.
  original_date_col <- NULL
  possible_names <- c("date", "DATE", "Date", "collection_date", "COLLECTION_DATE", "year", "YEAR")
  for (name in possible_names) {
    if (name %in% names(df)) {
      original_date_col <- name
      break
    }
  }
  if (!is.null(original_date_col) && !is.null(min_row) && !is.null(max_row)) {
    # get OG formatting for min & max dates.
    min_original <- as.character(df[[original_date_col]][min_row])
    max_original <- as.character(df[[original_date_col]][max_row])
    if (min_date == max_date) {
      # single date.
      return(min_original)
    } else {
      # date range using OG formatting.
      return(paste(min_original, "to", max_original))
    }
  } else {
    # fallback to standardised formatting if we can't find OGs.
    if (min_date == max_date) {
      # single date.
      return(format(min_date, "%d %B %Y"))
    } else {
      # date range.
      min_formatted <- format(min_date, "%d %B %Y")
      max_formatted <- format(max_date, "%d %B %Y")
      return(paste(min_formatted, "to", max_formatted))
    }
  }
}


# function for backwards compatibility.
standardise_date_column <- function(df, date_col_name = NULL) {
  return(add_parsed_dates(df, date_col_name))
}


# one sentence for the report intros saying how many isolates have no collection date and/or location, or "" if there are none.
# these are usually isolates that add_missing_analysed_isolates() gave an empty row because the metadata file had none - they are counted in the
# report's isolate total, so the intro has to say why they are absent from the map/timeline rather than leave the numbers looking inconsistent.
missing_metadata_sentence <- function(df, has_timeline = TRUE) {
  if (is.null(df) || nrow(df) == 0) return("")
  no_date <- if ("parsed_date" %in% names(df)) is.na(df$parsed_date) else rep(FALSE, nrow(df))
  no_loc  <- if (all(c("latitude", "longitude") %in% names(df))) is.na(df$latitude) | is.na(df$longitude) else rep(FALSE, nrow(df))
  n_both <- sum(no_date & no_loc)
  n_date <- sum(no_date & !no_loc)
  n_loc  <- sum(no_loc & !no_date)
  isolates <- function(n) paste0(n, " isolate", if (n == 1) "" else "s")
  has <- function(n) if (n == 1) "has" else "have"
  parts <- c(
    if (n_both > 0) paste(isolates(n_both), has(n_both), "no collection date or location"),
    if (n_date > 0) paste(isolates(n_date), has(n_date), "no collection date"),
    if (n_loc  > 0) paste(isolates(n_loc),  has(n_loc),  "no location")
  )
  if (length(parts) == 0) return("")
  placed_on <- if (has_timeline) "the map or timeline" else "the map"
  parts_text <- if (length(parts) == 1) parts else paste(paste(head(parts, -1), collapse = ", "), "and", tail(parts, 1))
  paste0(" Of the ", nrow(df), " isolates, ", parts_text,
         " recorded in the metadata file, so ", if (sum(no_date | no_loc) == 1) "it cannot" else "they cannot",
         " be placed on ", placed_on, ".")
}


# another function for backwards compatibility but for date range summary.
create_date_summary <- function(df) {
  return(create_date_range_summary(df))
}


##################################################
### STATIC MAP LAYOUT (Level 3 scatterpie map) ###
##################################################
#
# Mapping code for level 3 map was optimised in terms of its performance using Claude Opus 5
#
# Everything below exists to make the Level 3 geographic distribution map render at a sensible,
# CONSISTENT physical size no matter what the underlying dataset looks like - a single city block, a
# whole continent, or a global scatter with one far-flung outlier.
#
# The problem this replaces: the old implementation picked each pie's radius *in degrees* from a
# 28-step ladder of hardcoded `geographic_extent` thresholds. But how big a pie actually looks on the
# printed page is:
#
#     pie_size_mm  =  radius_degrees  x  (panel_width_mm / lon_span_degrees)
#
# ...and `panel_width_mm` was nowhere in that calculation. It is not a constant either: coord_sf()
# enforces panel_h/panel_w = lat_span / (lon_span * cos(latitude)), so the panel letterboxes inside
# the figure by a data-dependent amount. Measured across realistic datasets the panel width varied
# from 10% to 87% of the available canvas - a ~10x swing the ladder could not see. The observable
# result was largest-pie diameter swinging 3.8x between datasets and smallest pies landing at ~1mm,
# where the slices are physically invisible.
#
# The approach here inverts the direction of reasoning: decide the sizes in MILLIMETRES ON THE PAGE
# first, then convert to data units exactly once, using a scale that is known rather than guessed.
# Three things make that possible:
#
#   1. Work in EPSG:3857 (Web Mercator) metres rather than degrees. The units are then isotropic, so
#      x and y millimetres are interchangeable and a scatterpie is a TRUE CIRCLE instead of an
#      ellipse stretched vertically by 1/cos(latitude) (which is +9% at Bangladesh, +41% at 45N).
#   2. Pad the bounding box outward until its aspect ratio matches the map panel's aspect ratio.
#      Padding only ever expands, so no isolate is ever cropped out of view. The panel then fills the
#      canvas completely for every dataset, and the degrees-to-millimetres scale becomes a constant.
#   3. Size the pies as a fraction of the panel's short side, floored at a readability threshold, and
#      scaled so that pie AREA is proportional to isolate count (the cartographic standard).
#
# All of this is a pure function of (coordinates, counts, panel size), so it can be tested exhaustively
# without rendering anything - see the scenario harness in tests/.


# Web Mercator (EPSG:3857) sphere radius, as used by the standard definition and by OSM tiles.
MAP_EARTH_RADIUS_M <- 6378137


# forward/inverse Web Mercator, in closed form. deliberately not routed through sf::st_transform() - these get called on every point of every map, & the closed form avoids building an sf object just to project a pair of numeric vectors. latitude is clamped to the +/-85.05113 degree limit where Mercators y goes to infinity, same clamp the tile scheme uses.
lonlat_to_webmercator <- function(lon, lat) {
  lat <- pmax(pmin(lat, 85.05112878), -85.05112878)
  list(
    x = MAP_EARTH_RADIUS_M * lon * pi / 180,
    y = MAP_EARTH_RADIUS_M * log(tan(pi / 4 + (lat * pi / 180) / 2))
  )
}

webmercator_to_lonlat <- function(x, y) {
  list(
    lon = (x / MAP_EARTH_RADIUS_M) * 180 / pi,
    lat = (2 * atan(exp(y / MAP_EARTH_RADIUS_M)) - pi / 2) * 180 / pi
  )
}


# expand a bounding box (never shrink it) until its height/width ratio equals target_aspect, growing symmetrically about the centre. this is what stops coord_sf() letterboxing the panel - once the data aspect matches the panel aspect, the panel fills its cell exactly & the mm-per-metre scale is the same for every dataset. min_span guards the degenerate all-isolates-at-one-site case.
pad_bbox_to_aspect <- function(xmin, xmax, ymin, ymax, target_aspect, min_span = 1000) {
  cx <- (xmin + xmax) / 2
  cy <- (ymin + ymax) / 2
  w <- max(xmax - xmin, min_span)
  h <- max(ymax - ymin, min_span * target_aspect)
  # grow whichever dimension is deficient relative to the target aspect.
  if (h / w < target_aspect) {
    h <- w * target_aspect
  } else {
    w <- h / target_aspect
  }
  list(xmin = cx - w / 2, xmax = cx + w / 2,
       ymin = cy - h / 2, ymax = cy + h / 2,
       width = w, height = h)
}


# nearest-neighbour distance for each point, used by the overlap governor to work out how crowded the map actually is in page space. dist() is O(n^2) in memory, fine for the few hundred distinct sites a real dataset has but not for tens of thousands, so beyond max_n points it estimates the distribution from a random subsample. seeded, so the same dataset always maps the same.
nearest_neighbour_distances <- function(x, y, max_n = 2000) {
  n <- length(x)
  if (n < 2) return(numeric(0))
  if (n > max_n) {
    set.seed(42)
    idx <- sample.int(n, max_n)
    x <- x[idx]; y <- y[idx]
  }
  d <- as.matrix(stats::dist(cbind(x, y)))
  diag(d) <- Inf
  apply(d, 1, min)
}


# merge sites that sit so close together their pies would draw basically on top of each other, summing the isolate counts & putting the merged pie at the count-weighted centroid. without this, dense datasets render as unreadable confetti of overlapping minimum-size pies. counts are preserved exactly - it changes the spatial resolution of the display, not the data - & the no. merged gets reported in the map subtitle.
#
# complete-linkage clustering rather than single-linkage, because it guarantees every merged cluster is at most min_sep_m across - single-linkage would let a chain of just-close-enough sites collapse into one pie spanning an arbitrarily large area. above max_exact sites the O(n^2) distance matrix gets impractical, so it falls back to snapping to a grid of the same size, which is O(n).
aggregate_close_locations <- function(df, value_cols, min_sep_m, max_exact = 1200) {
  n <- nrow(df)
  if (n < 2 || !is.finite(min_sep_m) || min_sep_m <= 0) {
    df$n_merged_here <- 1L
    return(df)
  }
  if (n > max_exact) {
    key <- paste(round(df$X / min_sep_m), round(df$Y / min_sep_m), sep = "_")
  } else {
    d <- stats::dist(cbind(df$X, df$Y))
    key <- as.character(stats::cutree(stats::hclust(d, method = "complete"), h = min_sep_m))
  }
  if (length(unique(key)) == n) {
    df$n_merged_here <- 1L
    return(df)
  }
  split_idx <- split(seq_len(n), key)
  out <- lapply(split_idx, function(i) {
    w <- df$total[i]
    if (sum(w) <= 0) w <- rep(1, length(i))
    row <- data.frame(
      X = stats::weighted.mean(df$X[i], w),
      Y = stats::weighted.mean(df$Y[i], w),
      total = sum(df$total[i]),
      n_merged_here = length(i)
    )
    for (cl in value_cols) row[[cl]] <- sum(df[[cl]][i])
    row
  })
  out <- do.call(rbind, out)
  rownames(out) <- NULL
  out[, c("X", "Y", value_cols, "total", "n_merged_here"), drop = FALSE]
}


# area-proportional symbol sizing: pie AREA scales w/ isolate count, the standard encoding for a quantity shown as a circle, so radius goes as sqrt(count). an older version ramped the RADIUS through 1 of 3 piecewise power curves picked by the max/min count ratio, which meant a pie of a given size meant different things in different reports.
#
# r_min_mm is a hard readability floor rather than part of the scale - a pie showing up to 8 slices needs roughly 3.5mm of diameter before the slices are distinguishable in print, & a strictly-proportional scale would put the smallest sites below that on any skewed dataset. Flannery scaling (exponent 0.57 rather than 0.5) is there because readers underestimate the area of larger circles, but its off by default so the encoding stays literally area-proportional.
compute_pie_radii <- function(counts, r_min_mm, r_max_mm, flannery = FALSE) {
  exponent <- if (isTRUE(flannery)) 0.57 else 0.5
  n_max <- suppressWarnings(max(counts, na.rm = TRUE))
  if (!is.finite(n_max) || n_max <= 0) return(rep(r_min_mm, length(counts)))
  r <- r_max_mm * (counts / n_max)^exponent
  pmax(r_min_mm, pmin(r_max_mm, r))
}


# crowding relief factor, applied by pulling the size CEILING down rather than multiplying every radius. multiplying uniformly would keep the relative encoding but drag the smallest pies back below the readability floor, which is the one thing the floor exists to prevent. reducing the ceiling takes the space back from the largest pies, where nearly all the overlapping area is, while the smallest stay pinned at a legible size.
#
# the crowding measure is the 10th percentile of nearest-neighbour distance, robust to a handful of coincident sites. mild overlap is deliberately allowed since overlapping symbols are normal on proportional-symbol maps, so tolerance > 1. floored at min_scale so a genuinely dense dataset accepts overlap rather than shrinking into invisibility.
compute_overlap_scale <- function(x, y, r, tolerance = 1.35, min_scale = 0.55) {
  if (length(x) < 2) return(1)
  nn <- nearest_neighbour_distances(x, y)
  nn <- nn[is.finite(nn) & nn > 0]
  if (!length(nn)) return(1)
  d_low <- as.numeric(stats::quantile(nn, 0.10))
  r_med <- stats::median(r)
  if (!is.finite(d_low) || !is.finite(r_med) || r_med <= 0) return(1)
  if (2 * r_med <= tolerance * d_low) return(1)
  max(min_scale, (tolerance * d_low) / (2 * r_med))
}


# fraction of sites whose pie overlaps at least 1 other pie. purely diagnostic - the scenario test harness asserts on it, & it doesnt change the rendering.
compute_overlap_fraction <- function(x, y, r) {
  n <- length(x)
  if (n < 2) return(0)
  if (n > 1500) {
    set.seed(42)
    idx <- sample.int(n, 1500); x <- x[idx]; y <- y[idx]; r <- r[idx]; n <- 1500
  }
  d <- as.matrix(stats::dist(cbind(x, y)))
  diag(d) <- Inf
  rsum <- outer(r, r, "+")
  mean(apply(d < rsum, 1, any))
}


# THE ENTRY POINT. takes the per-site summary table the Level 3 map builds (1 row per distinct coordinate, 1 column per Frontline AMR Score level, plus a total) & the physical size of the map panel in mm, & returns everything needed to draw the map: projected coordinates, per-pie radii in metres, & the axis limits for coord_sf().
#
# the calculation is a small fixed-point iteration rather than a single pass, because the steps are mutually dependent - the metres-per-mm scale depends on the bounding box, the pie radii depend on that scale, & the bounding box has to be padded by the largest pie radius so edge pies dont get sliced in half by the panel border. 3 passes is enough to settle.
compute_map_layout <- function(location_summary, value_cols,
                               panel_w_mm, panel_h_mm,
                               r_max_frac = 0.057, r_min_frac = 0.014,
                               r_max_bounds = c(2.6, 7.5),
                               r_min_bounds = c(1.75, 3.2),
                               merge_close_sites = TRUE, max_coverage = 0.42,
                               flannery = FALSE) {
  stopifnot(panel_w_mm > 0, panel_h_mm > 0)
  target_aspect <- panel_h_mm / panel_w_mm
  short_side_mm <- min(panel_w_mm, panel_h_mm)

  # target pie sizes in mm on the page, as a fraction of the panels short side, then clamped into absolute bounds so they stay both legible & non-overwhelming at any panel size. r_max_frac is the ceiling only, the readability floor is untouched.
  r_max_mm <- min(max(r_max_frac * short_side_mm, r_max_bounds[1]), r_max_bounds[2])
  r_min_mm <- min(max(r_min_frac * short_side_mm, r_min_bounds[1]), r_min_bounds[2])
  r_min_mm <- min(r_min_mm, r_max_mm)

  # project once, up front - everything from here on is in isotropic metres.
  xy <- lonlat_to_webmercator(location_summary$LONGITUDE, location_summary$LATITUDE)
  df <- data.frame(X = xy$x, Y = xy$y, total = location_summary$total)
  for (cl in value_cols) df[[cl]] <- location_summary[[cl]]
  n_input_sites <- nrow(df)

  m_per_mm <- NA_real_
  scale_factor <- 1
  merged <- FALSE

  # how far to zoom out when the isolates dont span a meaningful area on their own. 2 genuinely different situations wanting different answers - a handful of sites a few hundred metres apart is a real spatial pattern that should fill the panel, so it just needs a small floor to stop the pies being clipped, whereas every isolate sharing 1 coordinate has no spatial pattern at all & gets a ~20km frame instead, enough to place the site in its town.
  raw_span <- max(diff(range(df$X)), diff(range(df$Y)))
  span_floor <- if (raw_span < 1) 20000 else 1000

  for (pass in 1:3) {
    # bbox of the (possibly already merged) sites, padded to the panel aspect so the panel fills.
    bb <- pad_bbox_to_aspect(min(df$X), max(df$X), min(df$Y), max(df$Y), target_aspect,
                             min_span = span_floor)
    m_per_mm <- bb$width / panel_w_mm

    # on the first pass only, merge sites that would draw on top of each other. done once rather than every pass, so the merge threshold isnt chased by the scale changes it causes.
    if (pass == 1 && isTRUE(merge_close_sites)) {
      before <- nrow(df)
      # baseline rule: merge anything closer than 1 floor-pie DIAMETER apart, since at that separation 2 floor-sized pies overlap by more than half their area & read as one blob.
      #
      # then a saturation check on top. past a certain no. of sites theres simply not enough panel to draw them all at a legible size, because the constraint is area rather than scale. so when total pie area would cover more than max_coverage of the panel, the merge distance gets widened & the sites re-merged until it fits - trading spatial resolution, which the subtitle reports, for legibility. re-merging always starts from the ORIGINAL sites rather than merging cumulatively, so complete-linkage keeps its guarantee.
      df_raw <- df
      sep <- 2 * r_min_mm * m_per_mm
      for (attempt in 1:6) {
        cand <- aggregate_close_locations(df_raw, value_cols, min_sep_m = sep)
        r_try <- compute_pie_radii(cand$total, r_min_mm, r_max_mm, flannery = flannery)
        coverage <- sum(pi * r_try^2) / (panel_w_mm * panel_h_mm)
        if (coverage <= max_coverage || nrow(cand) <= 3) break
        sep <- sep * sqrt(coverage / max_coverage)
      }
      df <- cand
      merged <- nrow(df) < before
      bb <- pad_bbox_to_aspect(min(df$X), max(df$X), min(df$Y), max(df$Y), target_aspect,
                               min_span = span_floor)
      m_per_mm <- bb$width / panel_w_mm
    } else if (pass == 1) {
      df$n_merged_here <- 1L
    }

    # size once at the full ceiling to measure crowding, then re-size against a reduced ceiling if the map is too dense. re-deriving the radii rather than scaling them is what keeps the readability floor intact & radius proportional to sqrt(count) at the same time.
    df$r_mm <- compute_pie_radii(df$total, r_min_mm, r_max_mm, flannery = flannery)
    scale_factor <- compute_overlap_scale(df$X, df$Y, df$r_mm * m_per_mm)
    r_max_eff <- max(r_min_mm, r_max_mm * scale_factor)
    df$r_mm <- compute_pie_radii(df$total, r_min_mm, r_max_eff, flannery = flannery)
    df$r_m <- df$r_mm * m_per_mm

    # widen the box so the biggest pie cannot be clipped by the panel edge, then re-pad to aspect.
    clear <- max(df$r_m) * 1.15
    bb <- pad_bbox_to_aspect(min(df$X) - clear, max(df$X) + clear,
                             min(df$Y) - clear, max(df$Y) + clear, target_aspect,
                             min_span = span_floor)
    m_per_mm <- bb$width / panel_w_mm
  }

  # final radii against the settled scale.
  df$r_m <- df$r_mm * m_per_mm

  list(
    data = df,
    xlim = c(bb$xmin, bb$xmax),
    ylim = c(bb$ymin, bb$ymax),
    m_per_mm = m_per_mm,
    target_aspect = target_aspect,
    panel_w_mm = panel_w_mm,
    panel_h_mm = panel_h_mm,
    r_min_mm = min(df$r_mm),
    r_max_mm = max(df$r_mm),
    r_floor_mm = r_min_mm,
    r_ceiling_mm = r_max_eff,
    overlap_scale = scale_factor,
    overlap_fraction = compute_overlap_fraction(df$X, df$Y, df$r_m),
    n_input_sites = n_input_sites,
    n_display_sites = nrow(df),
    n_sites_merged = n_input_sites - nrow(df),
    merged = merged
  )
}


# measure the true drawn size of the largest panel in a (possibly patchwork-composed) plot, in mm, by rendering it to a throwaway device & reading the panel viewport back out of the grid display list. this lets the map size itself against the panel it will ACTUALLY get, instead of a constant that goes stale the moment anything in the layout changes.
#
# picking the right viewport matters more than it looks. a patchwork composition holds several viewports whose names begin panel - 1 per sub-plot, 1 per surrounding cell, & outer containers spanning the whole grid. just taking the largest is WRONG, since the outer container is always biggest & using it hands back the dimensions of the entire figure instead of the maps cell. that failure is quiet: the panel letterboxes inside its own column & every pie renders at a fraction of its intended size, while every internal check still agrees w/ itself.
#
# so the caller passes the bounds the maps panel provably cant exceed, & the largest panel WITHIN those bounds is the one we want. returns NULL on any failure so callers can fall back to their analytic estimate rather than failing the whole report.
# NB: this documents measure_largest_panel_mm(), which is defined further down - compute_size_legend_breaks() follows immediately below.


# breaks for the Level 3 maps pie-size legend, given the isolate count at each displayed site. pure function of (counts, radius floor, radius ceiling), so it lives w/ the rest of the map layout engine & is testable without rendering.
#
# returns the break values (largest first) & their radii in mm. the middle break is picked so its CIRCLE sits halfway in size between the largest & smallest rather than at the median count - w/ radius as sqrt(count) the median lands a long way up the size range & the 3 circles come out visually bunched. the label is back-calculated from that radius, so it stays the isolate count that genuinely produces the circle drawn.
compute_size_legend_breaks <- function(totals, r_floor_mm, r_ceiling_mm) {
  totals <- totals[!is.na(totals) & totals > 0]
  if (length(totals) == 0) return(list(breaks = integer(0), radii = numeric(0)))
  n_max <- max(totals)
  n_min <- min(totals)
  r_of   <- function(n) pmax(r_floor_mm, r_ceiling_mm * sqrt(n / n_max))
  n_of_r <- function(r) round(n_max * (r / r_ceiling_mm)^2)
  # a single site, or a dataset where every site holds the same count, has 1 size in it - drawing a largest & a smallest circle would repeat the same circle & the same label.
  breaks <- if (n_max > n_min) {
    n_mid <- n_of_r((r_of(n_max) + r_of(n_min)) / 2)
    if (n_mid > n_min && n_mid < n_max) c(n_max, n_mid, n_min) else c(n_max, n_min)
  } else {
    n_max
  }
  # unique() also covers the middle break rounding onto one of the ends.
  breaks <- unique(breaks[breaks > 0])
  if (!length(breaks)) breaks <- n_max
  list(breaks = breaks, radii = r_of(breaks))
}


measure_largest_panel_mm <- function(plot, width_in, height_in,
                                     max_w_mm = Inf, max_h_mm = Inf) {
  tryCatch({
    grDevices::pdf(NULL, width = width_in, height = height_in)
    on.exit(grDevices::dev.off(), add = TRUE)
    print(plot)
    grid::grid.force()
    vps <- grid::grid.ls(viewports = TRUE, grobs = FALSE, print = FALSE)
    nms <- unique(vps$name[grepl("^panel", vps$name)])
    if (!length(nms)) return(NULL)
    dims <- lapply(nms, function(nm) {
      ok <- tryCatch({ grid::seekViewport(nm); TRUE }, error = function(e) FALSE)
      if (!ok) return(NULL)
      d <- c(grid::convertWidth(grid::unit(1, "npc"), "mm", valueOnly = TRUE),
             grid::convertHeight(grid::unit(1, "npc"), "mm", valueOnly = TRUE))
      grid::upViewport(0)
      if (any(!is.finite(d)) || any(d <= 0)) return(NULL)
      if (d[1] > max_w_mm || d[2] > max_h_mm) return(NULL)
      d
    })
    dims <- Filter(Negate(is.null), dims)
    if (!length(dims)) return(NULL)
    dims[[which.max(vapply(dims, function(d) d[1] * d[2], numeric(1)))]]
  }, error = function(e) NULL)
}


###############################################
### SELF-CONTAINED HTML REPORT SIZE CONTROL ###
###############################################
#
# the Level 1 & 2 reports render w/ self_contained: true, so every byte of JS/CSS/font a widget asks for gets base64-embedded into the single .html the user downloads. 2 library defaults dominated that, & being fixed costs they inflated every report equally - measured on a real 15.0 MB Level 1 report, ggiraph embedded 8.4 MB of fonts & plotly shipped its full 3.6 MB bundle, against under 0.5 MB of actual report data.
#
# the functions below remove both without changing what any plot looks like. call sites are the girafe() calls in each template, & enable_compact_plotly_bundle() in each templates setup chunk.

# zero-byte font set for girafe(). ggiraphs default base64-embeds 3 font families in 4 faces each (8.4 MB) so SVG text renders identically on a machine lacking them, but the reports only ever use regular-weight Liberation Sans, so the other 11 faces are dead weight.
#
# an empty font set embeds nothing. the SVG still names Liberation Sans exactly as before & text positions, sizes & metrics are unchanged, because those get computed at render time from the font on the rendering machine rather than the embedded copy. girafe_font_face_css() then maps that name onto a font the viewer already has.
#
# returns a font_set carrying no HTML dependencies, or NULL if gdtools is missing - girafe(font_set = NULL) is girafes own default, so the report still renders, just at the old larger size.
girafe_font_set <- function() {
  if (!requireNamespace("gdtools", quietly = TRUE)) {
    warning("gdtools not available - interactive figures will embed their full font set, ",
            "adding several MB to this report.")
    return(NULL)
  }
  gdtools::font_set()
}


# CSS aliasing the Liberation font names onto locally-installed equivalents. companion to girafe_font_set(): since the Liberation fonts arent embedded any more, a viewer on Windows/macOS would otherwise get the browsers default font for the SVG text. these @font-face rules resolve the names through local() sources only, so they cost zero bytes & make no network requests.
girafe_font_face_css <- function() {
  families <- list(
    c("Liberation Sans",  "Arial", "Helvetica Neue", "Helvetica", "Nimbus Sans", "DejaVu Sans"),
    c("Liberation Serif", "Times New Roman", "Times", "Nimbus Roman", "DejaVu Serif"),
    c("Liberation Mono",  "Courier New", "Courier", "Nimbus Mono PS", "DejaVu Sans Mono")
  )
  rules <- unlist(lapply(families, function(f) {
    src <- paste0(sprintf("local('%s')", f), collapse = ", ")
    vapply(c("normal", "italic"), function(style) {
      sprintf("@font-face{font-family:'%s';font-style:%s;font-weight:100 900;src:%s;}",
              f[1], style, src)
    }, character(1))
  }))
  paste0("<style type=\"text/css\">\n", paste(rules, collapse = "\n"), "\n</style>")
}


# make plotly widgets embed only the plotly.js bundle they actually use. plotly ships its full 3.6 MB bundle by default - every trace type it supports, including 3D/WebGL, mapbox & finance - but these reports only draw scatter, bar & heatmap traces (the last via heatmaply, which returns plotly objects too), all of which live in plotly.js 1.1 MB cartesian partial bundle.
#
# registers a knit_print method for plotly objects rather than wrapping each chart, so all plotly output in the document gets shrunk, including charts heatmaply produces indirectly & any added later. the bundle is pinned to cartesian rather than left at plotlys auto on purpose - auto picks per widget, so a document mixing a scatter (-> basic) & a heatmap (-> cartesian) would embed 2 different plotly.js builds & finish larger. if a report ever gains a trace type outside cartesian, widen this or that chart renders blank.
#
# call once from a report templates setup chunk. no-op if plotly/htmlwidgets are missing, & any failure degrades to plotlys normal full-bundle behaviour.
enable_compact_plotly_bundle <- function(type = "cartesian") {
  ok <- tryCatch({
    # plotly has no knit_print method of its own - its widgets print through htmlwidgets' method - so grab that and delegate to it. Calling the knit_print
    # *generic* here instead would dispatch straight back into this method and recurse until the C stack blows up.....
    htmlwidget_knit_print <- utils::getFromNamespace("knit_print.htmlwidget", "htmlwidgets")
    knit_print_plotly <- function(x, ...) {
      x <- tryCatch(
        plotly::partial_bundle(x, type = type, local = TRUE, minified = TRUE),
        error = function(e) x  
      )
      htmlwidget_knit_print(x, ...)
    }
    registerS3method("knit_print", "plotly", knit_print_plotly,
                     envir = asNamespace("knitr"))
    TRUE
  }, error = function(e) {
    warning("Could not enable the compact plotly.js bundle (", conditionMessage(e),
            ") - reports will render correctly but will be several MB larger.")
    FALSE
  })
  invisible(ok)
}


# END OF UTILS.R #


#######################################################################