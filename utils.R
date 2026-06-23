#######################################################################
#
# utils.R - Utility functions for generating cholera genomic report cards using VibReport.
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
# translate the new column names back to the internal names that the rest of the app expects, so nothing downstream needs to change.
#
# Each mapping entry lists ALL known aliases for that column across Pathogenwatch versions. 
# To handle a future rename, just add the new name to the relevant alias list.
#
# Helper function that do the actual renaming work: Takes a dataframe, a target internal column name, and a vector of known aliases to search for. 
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

  # Before col_map runs, check if we have the three-column DAY/MONTH/YEAR format.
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
                                           "MLST ST", "ST", "mlst_st")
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
# the new format uses "genes/Antibiotic/geneName" namespacing. Strip down to just the gene name so the technical report table still renders correctly.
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
# the new format uses "variants/Antibiotic/(gene)mutation" namespacing. Strip down to "(gene)mutation" so the technical report table still renders correctly.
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
# Pathogenwatch silently excludes assemblies that exceed its internal QC thresholds (e.g. >1000 contigs) from its analysis outputs (as of 06/05/2026). Those isolates still appear in
# the users private metadata file, but are absent from every analysis export (Typing, Assembly stats, Antibiotics, Virulence, etc.). If we leave them in
# df_metadata they produce NA rows throughout the report and inflate the isolate count in the executive summary.
#
# To fix, well collect isolate names from whichever analysis files have been uploaded, take the union (since Pathogenwatch is consistent - an isolate either
# passes and appears in all files, or fails and appears in none), then drop any metadata rows whose name is not in that set.
#
# returns a list with:
#   $metadata   - the filtered dataframe
#   $n_removed  - how many rows were dropped
#   $removed    - character vector of the dropped isolate names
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
  # collect isolate names from every analysis file that was actually uploaded. (accept either 'name' or 'NAME' to be safe...)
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


####################################################################################


# Prepare metadata for use inside report templates.
#
# This replaces the pattern of calling clean_names() on already-normalised data inside the Rmd chunks, which was causing a mismatch between uppercase column
# names set by normalise_metadata() and the lowercase names the report code expected. Instead of lowercasing everything (which messes up column names that
# downstream utils functions rely on), we can just add lowercase aliases for handful of columns the report accesses directly by name. The uppercase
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


# Canonical AMR phenotype column detection helpers
.AMR_PHENO_ALIASES <- c(
  "AMR_PHENOTYPE",
  "AMR PHENOTYPE",
  "AMR.PHENOTYPE",
  "PHENOTYPE",
  "AMR_PROFILE",
  "RESISTANCE_PROFILE",
  "ANTIMICROBIAL_PHENOTYPE"
)


.AMR_PHENO_TESTED_ALIASES <- c(
  "AMR_PHENOTYPE_TESTED",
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


# Resolve AMR status for a metadata dataframe inside report templates: app.R calculates AMR_STATUS before passing data to the report, so in the normal flow it already exists. 
# This function is the single place that handles all three cases cleanly, replacing the duplicated tryCatch blocks that previously appeared inline in the Rmd.
# examples:
# Case 1 – amr_phenotype column present (user added it to private metadata):
#          recalculate from phenotype, takes priority.
# Case 2 – AMR_STATUS already present (set by app.R from Antibiotics.csv):
#          normalise the casing and use it as-is.
# Case 3 – neither present: set every row to UNKNOWN so downstream code doesnt crash looking for the column.
resolve_amr_status <- function(df) {
  if (is.null(df)) return(df)
  # look for amr_phenotype regardless of case.
  phenotype_col <- find_amr_phenotype_column(df)
  if (!is.null(phenotype_col)) {
    message("resolve_amr_status: using AMR phenotype column '", phenotype_col, "'")
    df <- df %>%
      mutate(
        AMR_STATUS = case_when(
          grepl("DOX", .data[[phenotype_col]], ignore.case = TRUE) &
            grepl("AZM", .data[[phenotype_col]], ignore.case = TRUE) &
            grepl("CIP", .data[[phenotype_col]], ignore.case = TRUE) ~ "CRITICAL-STATUS",
          (grepl("DOX", .data[[phenotype_col]], ignore.case = TRUE) &
             (grepl("AZM", .data[[phenotype_col]], ignore.case = TRUE) |
                grepl("CIP", .data[[phenotype_col]], ignore.case = TRUE))) |
            (grepl("AZM", .data[[phenotype_col]], ignore.case = TRUE) &
               grepl("CIP", .data[[phenotype_col]], ignore.case = TRUE)) ~ "HIGH-STATUS",
          grepl("DOX", .data[[phenotype_col]], ignore.case = TRUE) |
            grepl("AZM", .data[[phenotype_col]], ignore.case = TRUE) |
            grepl("CIP", .data[[phenotype_col]], ignore.case = TRUE) ~ "LOW-STATUS",
          TRUE ~ "UNKNOWN"
        )
      )
    return(df)
  }
  # look for an existing AMR_STATUS column, case-insensitively.
  status_col <- names(df)[toupper(names(df)) == "AMR_STATUS"]
  if (length(status_col) > 0) {
    status_col <- status_col[1]
    message("resolve_amr_status: using existing column '", status_col, "'")
    if (status_col != "AMR_STATUS") {
      df <- df %>% rename(AMR_STATUS = !!sym(status_col))
    }
    df <- df %>% mutate(AMR_STATUS = toupper(as.character(AMR_STATUS)))
    return(df)
  }
  # neither column found - add a placeholder so downstream code doesn't fail.
  message("resolve_amr_status: no AMR data found, setting AMR_STATUS to UNKNOWN")
  df$AMR_STATUS <- "UNKNOWN"
  return(df)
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
  # filename patterns from your Vibriowatch/Pathogenwatch analysis. Private isolate metadata
  # is not pattern-matched directly - instead it is inferred at the end from whatever file
  # remains unmatched once all other known file types have been accounted for.
  classifications <- list()
  unmatched_files <- list()
  
  # patterns are matched case-sensitively (ignore.case = FALSE) so that Pathogenwatch's
  # capital-M 'Metadata.csv' export cannot accidentally match a user's private metadata file.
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
        # case-sensitive matching is intentional - it's what distinguishes Pathogenwatch's
        # capital-M 'Metadata.csv' from a user's private metadata file further down.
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
  # if exactly one unmatched file remains and it isn't Pathogenwatch's capital-M 'Metadata.csv'
  # export (which should have been caught above, but we double-check here to be safe), we treat
  # it as the user's private isolate metadata regardless of what it's actually called.
  # if two or more files are unmatched we can't safely guess, so we leave them for the user
  # to assign manually via the individual file inputs.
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
      "Please use the individual file inputs to assign these manually."
    ))
  }
  
  return(list(
    matched = classifications,
    unmatched = unmatched_files
  ))
}


# function to auto-populate file inputs from dropzone.
auto_populate_from_dropzone <- function(session, classified_files) {
  # this function updates the individual file inputs based on what was classified from the multi-file upload.
  for (file_type in names(classified_files$matched)) {
    file_info <- classified_files$matched[[file_type]]
    file_obj <- list(
      name = file_info$filename,
      size = file_info$size,
      type = ifelse(grepl("\\.nwk$", file_info$filename), "text/plain", "text/csv"),
      datapath = file_info$datapath
    )
    # we cant directly update fileInput, but we can store this in the reactive values - the individual fileInputs will show as "populated" in the UI.
    message(paste("Auto-populated", file_type, "with", file_info$filename))
  }
  return(classified_files)
}


# function to check if all required files for a report are present - really all files are required to generate reports. This is a function we kept in just so users make sure to upload all files.
check_required_files <- function(values, report_type) {
  # Base required files for all report types.
  required <- c("tree", "tree_metadata", "df_metadata")
  # Additional requirements for mid-level and technical reports.
  if (report_type == "mid" || report_type == "technical") {
    required <- c(required, "amr", "vir", "snp_matrix", "df_typing")
  }
  if (report_type == "technical") {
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
# Aligned with the GTFCC-recommended frontline drugs that drive the existing AMR_STATUS critical/high/low classification.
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
    # Tidy up the values into a stable vocabulary.
    dplyr::mutate(
      genotype_call = dplyr::case_when(
        toupper(as.character(genotype_call_raw)) == "RESISTANT"    ~ "Resistant",
        toupper(as.character(genotype_call_raw)) == "INTERMEDIATE" ~ "Intermediate",
        toupper(as.character(genotype_call_raw)) == "NOT_FOUND"    ~ "Not found",
        TRUE                                                       ~ NA_character_
      )
    ) %>%
    dplyr::select(isolate, abbr, full_name, class, genotype_call)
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
  # Tested set per isolate: if the user provided a tested column AND it had content, use that. Otherwise fall back to the frontline panel.
  build_pheno_rows <- function(isolate, pheno_parsed, tested_parsed) {
    resistant_abbrs <- pheno_parsed$matched
    if (length(tested_parsed$matched) > 0) {
      tested_abbrs <- tested_parsed$matched
      tested_source <- "explicit"
    } else {
      tested_abbrs <- AMR_FRONTLINE_PANEL
      tested_source <- "assumed_frontline"
    }
    # sanity check: every resistant abbr should be in the tested set. If not,add it (you cant be R to something you didnt test) and emit a warning for the parse_warnings slot upstream.
    tested_abbrs <- union(tested_abbrs, resistant_abbrs)
    # Build the row set: one row per tested antibiotic, plus any abbr thats in the genotype data but not in the tested set (those become NT).
    tibble::tibble(
      isolate        = isolate,
      abbr           = tested_abbrs,
      phenotype_call = dplyr::if_else(tested_abbrs %in% resistant_abbrs, "R", "S"),
      tested_source  = tested_source
    )
  }
  pheno_long <- purrr::pmap_dfr(
    list(parsed$isolate, parsed$pheno_parsed, parsed$tested_parsed),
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
        TRUE ~ ""
      )
    ) %>%
    dplyr::select(isolate, abbr, full_name, class,
                  phenotype_call, genotype_call, category, notes)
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
  # pairs we couldnt assess because the phenotype named an agent Vibriowatch doesnt predict a genotype for.
  # kept out of the scored stats, but we report the count and which agents so theyre never invisible.
  no_geno <- concordance_df %>%
    dplyr::filter(category == "Not in genotype panel")
  not_assessable_agents <- paste(sort(unique(no_geno$full_name)), collapse = ", ")
  # pairs counted for concordance stats exclude Untested and Not in panel rows... (we dont have enough information to call those concordant or otherwise).
  scored <- concordance_df %>%
    dplyr::filter(!category %in% c("Untested", "Not in genotype panel"))
  total <- nrow(scored)
  if (total == 0) {
    return(list(total = 0, concordant = 0, pct = 0,
                pheno_only = 0, geno_only = 0, partial = 0,
                not_assessable = nrow(no_geno),
                not_assessable_agents = not_assessable_agents,
                n_isolates = dplyr::n_distinct(concordance_df$isolate)))
  }
  concordant_n <- sum(scored$category %in% c("Concordant R", "Concordant S",
                                             "Concordant (R/I)"))
  list(
    total                 = total,
    concordant            = concordant_n,
    pheno_only            = sum(scored$category == "Phenotype-only R"),
    geno_only             = sum(scored$category == "Genotype-only R"),
    partial               = sum(scored$category == "Possible discordance (S/I)"),
    not_assessable        = nrow(no_geno),
    not_assessable_agents = not_assessable_agents,
    n_isolates            = dplyr::n_distinct(concordance_df$isolate),
    pct                   = round(100 * concordant_n / total, 1)
  )
}


# generate dynamic AMR summary.
generate_amr_summary <- function(amr_data) {
  if (is.null(amr_data) || nrow(amr_data) == 0) {
    return("No AMR data available.")
  }
  # Drop the isolate identifier column by name rather than by position: Previously this was amr_data[, 5:ncol(amr_data)], which assumed exactly 4 non-antibiotic columns — 
  # that assumption broke when Pathogenwatch changed its export format. Now we just exclude any column whose name matches a known identifier pattern and keep everything else as antibiotic data.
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
  
  # Build resistant sentence fragments.
  resist_rows <- amr_summary_df %>% filter(RESISTANT > 0)
  resist_text <- if (nrow(resist_rows) > 0) {
    resist_rows$antibiotic_fmt <- highlight_abx(resist_rows$antibiotic)
    glue_data(resist_rows,
              "{RESISTANT} isolate(s) were resistant to {antibiotic_fmt}")
  } else {
    character(0)
  }
  
  # Build intermediate sentence fragments (same pattern).
  inter_rows <- amr_summary_df %>% filter(INTERMEDIATE > 0)
  inter_text <- if (nrow(inter_rows) > 0) {
    inter_rows$antibiotic_fmt <- highlight_abx(inter_rows$antibiotic)
    glue_data(inter_rows,
              "{INTERMEDIATE} isolate(s) had intermediate resistance to {antibiotic_fmt}")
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


# generate AMR status stratification summary.
generate_amr_risk_summary <- function(metadata) {
  if (is.null(metadata) || nrow(metadata) == 0) {
    return("No AMR status data available.")
  }
  # check for standardised AMR_STATUS column.
  if (!"AMR_STATUS" %in% names(metadata)) {
    # try to calculate from AMR phenotype data if available. Uses the canonical detection helper so all column-name variants are handled.
    phenotype_col <- find_amr_phenotype_column(metadata)
    if (!is.null(phenotype_col)) {
      metadata <- metadata %>%
        mutate(
          AMR_STATUS = case_when(
            grepl("DOX", .data[[phenotype_col]], ignore.case = TRUE) &
              grepl("AZM", .data[[phenotype_col]], ignore.case = TRUE) &
              grepl("CIP", .data[[phenotype_col]], ignore.case = TRUE) ~ "CRITICAL-STATUS",
            (grepl("DOX", .data[[phenotype_col]], ignore.case = TRUE) &
               (grepl("AZM", .data[[phenotype_col]], ignore.case = TRUE) | 
                  grepl("CIP", .data[[phenotype_col]], ignore.case = TRUE))) |
              (grepl("AZM", .data[[phenotype_col]], ignore.case = TRUE) &
                 grepl("CIP", .data[[phenotype_col]], ignore.case = TRUE)) ~ "HIGH-STATUS",
            grepl("DOX", .data[[phenotype_col]], ignore.case = TRUE) |
              grepl("AZM", .data[[phenotype_col]], ignore.case = TRUE) |
              grepl("CIP", .data[[phenotype_col]], ignore.case = TRUE) ~ "LOW-STATUS",
            TRUE ~ NA_character_
          )
        )
    } else {
      return("No AMR profile data available (neither AMR_STATUS nor amr_phenotype columns found).")
    }
  }
  # count isolates by AMR status.
  risk_counts <- metadata %>%
    count(AMR_STATUS) %>%
    arrange(match(AMR_STATUS, c("CRITICAL-STATUS", "HIGH-STATUS", "LOW-STATUS")))
  risk_sentences <- c()
  # critical status.
  high_risk <- risk_counts %>% filter(AMR_STATUS == "CRITICAL-STATUS") %>% pull(n)
  if (length(high_risk) > 0 && high_risk > 0) {
    risk_sentences <- c(risk_sentences, 
                        glue("**{high_risk}** isolates were classified as having a **CRITICAL-STATUS** AMR profile, meaning they are potentially resistant to all three first-line antibiotics"))
  }
  # high status.
  medium_risk <- risk_counts %>% filter(AMR_STATUS == "HIGH-STATUS") %>% pull(n)
  if (length(medium_risk) > 0 && medium_risk > 0) {
    risk_sentences <- c(risk_sentences, 
                        glue("**{medium_risk}** isolates were classified as having a **HIGH-STATUS** AMR profile, meaning they are potentially resistant to two of the three key antibiotics"))
  }
  # low status.
  low_risk <- risk_counts %>% filter(AMR_STATUS == "LOW-STATUS") %>% pull(n)
  if (length(low_risk) > 0 && low_risk > 0) {
    risk_sentences <- c(risk_sentences, 
                        glue("**{low_risk}** isolates were classified as having a **LOW-STATUS** AMR profile, meaning they are potentially resistant to one or none of the key antibiotics"))
  }
  # if theres specific locations, analyse by location.
  if ("isolation" %in% names(metadata) && any(!is.na(metadata$isolation))) {
    risk_by_location <- metadata %>%
      filter(!is.na(isolation), !is.na(AMR_STATUS)) %>%
      count(isolation, AMR_STATUS) %>%
      pivot_wider(names_from = AMR_STATUS, values_from = n, values_fill = 0)
    high_risk_locations <- metadata %>%
      filter(AMR_STATUS == "CRITICAL-STATUS" & !is.na(isolation)) %>%
      distinct(isolation) %>%
      pull(isolation)
    if (length(high_risk_locations) > 0) {
      location_summary <- glue("Critical-Status AMR profiles were detected in: **{paste(high_risk_locations, collapse = ', ')}**")
      risk_sentences <- c(risk_sentences, location_summary)
    }
  }
  if (length(risk_sentences) == 0) {
    return("No AMR risk classification was possible.")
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
    if (cluster_num >= 1870) {  # vibriowatch threshold for novel clusters.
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
  total_7pet_evidence <- definitive_7pet + probable_7pet + possible_7pet
  meets_criteria <- definitive_7pet > 0 || probable_7pet > 0
  # start building the summary text.
  summary_parts <- c()
  if (definitive_7pet > 0) {
    summary_parts <- c(summary_parts, paste0(definitive_7pet, " isolates (", 
                                             round(definitive_7pet/total_isolates * 100, 1), 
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
                                round(probable_7pet/total_isolates * 100, 1), 
                                "%) are possibly 7PET (", novel_probable, " novel clusters, ", 
                                concat_probable, " merged PopPUNK clusters, both with supporting evidence)"))
    } else if (novel_probable > 0) {
      summary_parts <- c(summary_parts, 
                         paste0(probable_7pet, " isolates (", 
                                round(probable_7pet/total_isolates * 100, 1), 
                                "%) are possibly 7PET (novel PopPUNK clusters with strong supporting evidence)"))
    } else {
      summary_parts <- c(summary_parts, 
                         paste0(probable_7pet, " isolates (", 
                                round(probable_7pet/total_isolates * 100, 1), 
                                "%) are possibly 7PET (merged PopPUNK clusters with supporting evidence)"))
    }
  }
  if (possible_7pet > 0) {
    summary_parts <- c(summary_parts, 
                       paste0(possible_7pet, " isolates (", 
                              round(possible_7pet/total_isolates * 100, 1), 
                              "%) are possibly 7PET (requiring quality review)"))
  }
  # summary statement.
  if (meets_criteria) {
    # calculate different confidence levels separately.
    confident_7pet <- definitive_7pet + probable_7pet  # high-confidence cases!
    total_with_evidence <- definitive_7pet + probable_7pet + possible_7pet  # all evidence levels!
    # main summary statement.
    main_summary <- paste0("> **Lineage Analysis:** A method for figuring out whether an isolate belongs to the pandemic lineage (7PET) or not, is to look at the PopPUNK cluster of the isolate. PopPUNK is a tool for classifying bacterial isolates into lineages. If the PopPUNK cluster of the isolate is VC1, then the isolate belongs to the current pandemic lineage (7PET) and is the only known epidemic-causing lineage. If the PopPUNK cluster of an isolate is not VC1 (but instead another VC number), there is still a small possibility that the isolate belongs to the pandemic lineage. If an isolate is classified by PopPUNK as belonging to PopPUNK cluster VC1870, then this means that PopPUNK has assigned your isolate to a novel lineage that is not currently in the PopPUNK database. If the isolate has a merged PopPUNK cluster assignment (e.g. 1_923 or 1_823_923_1496_1499), it may be assigning multiple PopPUNK clusters to the one isolate. In the first example, we can see that the isolate has been assigned clusters 1 and 923. This indicates that the isolate may well be 7PET, however the clustering algorithm has detected additional genomic DNA and assigned it to cluster 923 resulting in the merged PopPUNK cluster assignment. In cases like this, it is important to check the QC metrics for any isolate with a merged PopPUNK cluster, as sample contamination may be interfering with lineage assignment.")
    # generate summary statement: 
    if (definitive_7pet > 0) {
      definitive_pct <- round(definitive_7pet / total_isolates * 100, 1)
      if ((probable_7pet > 0) || (possible_7pet > 0)) {
        # has both definitive & quality-impacted cases.
        may_be_7pet <- probable_7pet + possible_7pet
        may_be_pct <- round(may_be_7pet / total_isolates * 100, 1)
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
      may_be_pct <- round(may_be_7pet / total_isolates * 100, 1)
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
    main_summary <- paste0("> **Lineage Analysis:** A method for figuring out whether an isolate belongs to the pandemic lineage (7PET) or not, is to look at the PopPUNK cluster of the isolate. PopPUNK is a tool for classifying bacterial isolates into lineages. If the PopPUNK cluster of the isolate is VC1, then the isolate belongs to the current pandemic lineage (7PET) and is the only known epidemic-causing lineage. If the PopPUNK cluster of an isolate is not VC1 (but instead another VC number), there is still a small possibility that the isolate belongs to the pandemic lineage. If an isolate is classified by PopPUNK as belonging to PopPUNK cluster VC1870, then this means that PopPUNK has assigned your isolate to a novel lineage that is not currently in the PopPUNK database. If the isolate has a merged PopPUNK cluster assignment (e.g. 1_923 or 1_823_923_1496_1499), it may be assigning multiple PopPUNK clusters to the one isolate. In the first example, we can see that the isolate has been assigned clusters 1 and 923. This indicates that the isolate may well be 7PET, however the clustering algorithm has detected additional genomic DNA and assigned it to cluster 923 resulting in the merged PopPUNK cluster assignment. In cases like this, it is important to check the QC metrics for any isolate with a merged PopPUNK cluster, as sample contamination may be interfering with lineage assignment. No isolates in this dataset were assigned to PopPUNK cluster VC1 (7PET lineage) nor were any assigned to uncertain PopPUNK clusters (i.e. merged PopPUNK clusters or novel PopPUNK clusters).")
    # still report possible cases if they exist.
    if (possible_7pet > 0) {
      main_summary <- paste0(main_summary, " However, ", possible_7pet, " isolates (", 
                             round(possible_7pet/total_isolates * 100, 1), 
                             "%) show possible 7PET evidence requiring quality review.")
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
        return(list(
          likelihood = "Possibly 7PET",
          reason = "Novel PopPUNK cluster with moderate supporting evidence", 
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
<h4 style="color: #e65100; margin-top: 0;">🔬 Samples With Uncertain Lineage Assignment</h4>
<p>The following isolates have uncertain PopPUNK cluster assignments that may indicate sample quality issues or novel variants:</p>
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
      likelihood_result$likelihood == "Possibly 7PET" ~ "#f57c00", # orange (medium priority).
      likelihood_result$likelihood == "Unlikely 7PET" ~ "#2e7d32", # green (low priority).
      likelihood_result$likelihood == "Likely Not 7PET" ~ "#2e7d32", # green (low priority).
      TRUE ~ "#666666"  # grey fallback.
    )
    report_html <- paste0(report_html, 
                          '<li><strong>', isolate_name, '</strong>: ', 
                          cluster_description, ' - ', evidence_text, 
                          '<br><em style="color: ', likelihood_colour, ';">→ ', 
                          likelihood_result$likelihood, '</em> - ', 
                          likelihood_result$reason, '</li>')
  }
  # finish the unified report w/ guidance.
  report_html <- paste0(report_html, '</ul>
<p style="margin-bottom: 0; font-size: 0.9em; color: #e65100;">
<strong>Interpretation:</strong> Merged PopPUNK clusters suggest potential sample quality issues (contamination, mixed cultures, or assembly problems). Novel clusters may indicate genuine new lineages or assembly quality preventing proper cluster assignment. Isolates classified as "Likely 7PET" should be treated the same as PopPUNK cluster 1 (7PET) isolates until confirmation is complete through recommended actions below.
</p>
<p style="margin-bottom: 0; font-size: 0.9em; color: #e65100;">
<strong>Recommendation:</strong> Consider assembly quality review, repeat sequencing, or additional laboratory confirmation for definitive lineage determination.
</p>
</div>')
  return(report_html)
}


# function to generate tabular summary from all uploads.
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
        # re-name columns to standardised names.
        for (target_col in names(typing_col_mapping)) {
          source_col <- find_column(typing_df, typing_col_mapping[[target_col]])
          if (!is.null(source_col) && source_col != target_col) {
            colnames(typing_df)[colnames(typing_df) == source_col] <- target_col
          }
        }
        summary_df <- merge(summary_df, typing_df, by = "Isolate_ID", all.x = TRUE)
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
    "Isolate_ID", "Lineage", "Serogroup", "MLST_ST", "Inc_Types", 
    "Collection_Date", "Country", "Isolation_Source", "Detailed_Source", "Longitude", "Latitude",
    "AMR_Risk_Category", "AMR_Phenotype", "Doxycycline", "Azithromycin", "Ciprofloxacin", "Tetracycline",
    "ctxA", "ctxB", "TCP_cluster", 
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


# function to detect what level of precision the users date input has - needed for sample timeline in technical report - this returns: "day" (full date), "month" (month + year), or "year" (year only).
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
  month_year_patterns <- c( # What each means...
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
    "\\d{1,2}[/-]\\d{1,2}[/-]\\d{2,4}", # Various numeric formats...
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


# another function for backwards compatibility but for date range summary.
create_date_summary <- function(df) {
  return(create_date_range_summary(df))
}


# END OF UTILS.R #


#######################################################################