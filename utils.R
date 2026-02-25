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


# get template path.
get_template_path <- function(template_name) {
  # try these locations in order:
  possible_paths <- c(
    file.path(getwd(), "report_templates", template_name),  
    file.path(getwd(), template_name),                    
    template_name                                         
  )
  # print all paths we're checking.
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
  # if we get here, none of the paths exist.
  message("WARNING: No template found!")
  return(NULL)  # return NULL instead of a path that doesn't exist.
}


# function to handle file classification.
classify_uploaded_files <- function(file_list) {
  # this function takes the uploaded files and matches them to expected file types based on filename patterns from your Vibriowatch analysis.
  classifications <- list()
  unmatched_files <- list()
  # define the file patterns we expect to see from Pathogenwatch/Vibriowatch output.
  file_patterns <- list(
    # process tree metadata - look for "contextual" anywhere in filename (THIS IS WHY ITS IMPORTANT TO NAME YOUR CONTEXTUAL COLLECTION AS '...whatevergoeshere..._contextual').
    "tree_metadata" = list(
      patterns = c(".*contextual.*\\.csv$"),  
      description = "Tree Metadata"
    ),
    # then process regular metadata - EXCLUDE files that have "contextual".
    "df_metadata" = list(
      patterns = c(".*metadata\\.csv$"),  
      description = "Isolate Metadata"
    ),
    "amr" = list(
      patterns = c("amr\\.csv$", ".*amr\\.csv$"),
      description = "AMR Profile"
    ),
    "df_inctyper" = list(
      patterns = c("inctyper\\.csv$", ".*inctyper\\.csv$"),
      description = "Inctyper Data"
    ),
    "df_mlst" = list(
      patterns = c("mlstpubmlst.*\\.csv$", "mlst.*pubmlst.*\\.csv$"),
      description = "MLST-PubMLST"
    ),
    "amr_genes" = list(
      patterns = c(".*amr.*genes\\.csv$", ".*genes.*amr\\.csv$"),
      description = "AMR Genes"
    ),
    "snp_data" = list(
      patterns = c(".*amr.*snps\\.csv$", ".*snps.*amr\\.csv$"),
      description = "AMR SNPs"
    ),
    "snp_matrix" = list(
      patterns = c(".*difference.*matrix\\.csv$", ".*matrix.*difference\\.csv$"),
      description = "Difference Matrix"
    ),
    
    "score_matrix" = list(
      patterns = c(".*score.*matrix\\.csv$", ".*matrix.*score\\.csv$"),
      description = "Score Matrix"
    ),
    "df_species" = list(
      patterns = c(".*species.*prediction\\.csv$", ".*prediction.*species\\.csv$"),
      description = "Species Prediction"
    ),
    "df_stats" = list(
      patterns = c(".*stats\\.csv$", ".*assembly.*stats\\.csv$"),
      description = "Assembly Stats"
    ),
    "df_typing" = list(
      patterns = c(".*typing\\.csv$", ".*isolate.*typing\\.csv$"),
      description = "Isolate Typing"
    ),
    "vir" = list(
      patterns = c(".*vista\\.csv$", ".*virulence.*vista\\.csv$"),
      description = "Virulence (Vista)"
    ),
    "tree" = list(
      patterns = c(".*\\.nwk$", ".*tree.*\\.nwk$"),
      description = "Phylogenetic Tree"
    )
  )
  # go through each uploaded file and try to match it.
  for (i in seq_along(file_list$name)) {
    filename <- tolower(file_list$name[i])
    matched <- FALSE
    # try to match against each pattern in priority order.
    for (file_type in names(file_patterns)) {
      # skip if this file type already has a match.
      if (file_type %in% names(classifications)) {
        next
      }
      patterns <- file_patterns[[file_type]]$patterns
      for (pattern in patterns) {
        if (grepl(pattern, filename, ignore.case = TRUE)) {
          # if this is df_metadata, make sure the file doesn't have "contextual"!
          if (file_type == "df_metadata" && grepl("contextual", filename)) {
            message(paste("Skipping", file_list$name[i], "for df_metadata because it contains 'contextual'"))
            next
          }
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
  # if we couldn't match this file, add it to unmatched.
    if (!matched) {
      message(paste("No match found for:", file_list$name[i]))
      unmatched_files[[length(unmatched_files) + 1]] <- list(
        filename = file_list$name[i],
        datapath = file_list$datapath[i],
        size = file_list$size[i]
      )
    }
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
    # create temp file object that mimics what fileInput provides.
    file_obj <- list(
      name = file_info$filename,
      size = file_info$size,
      type = ifelse(grepl("\\.nwk$", file_info$filename), "text/plain", "text/csv"),
      datapath = file_info$datapath
    )
    # we can't directly update fileInput, but we can store this in the reactive values.
    # the individual fileInputs will show as "populated" in the UI.
    message(paste("Auto-populated", file_type, "with", file_info$filename))
  }
  return(classified_files)
}


# function to check if all required files for a report are present - really all files are required to generate reports. This is a function we kept in just so users make sure to upload all files.
check_required_files <- function(values, report_type) {
  # base required files for all report types.
  required <- c("tree", "tree_metadata", "df_metadata")
  # additional requirements based on report type.
  if(report_type == "mid" || report_type == "technical") {
    required <- c(required, "amr", "vir", "snp_matrix", "df_species", "df_typing")
  }
  # technical report requires even more files.
  if(report_type == "technical") {
    required <- c(required, "df_stats", "df_mlst", "snp_data", "amr_genes", "score_matrix")
  }
  # check if all required files are avail.
  missing <- character(0)
  for(file in required) {
    if(is.null(values[[file]])) {
      missing <- c(missing, file)
    }
  }
  return(list(
    complete = length(missing) == 0,
    missing = missing
  ))
}


# function to generate a dynamic species summary.
generate_species_summary <- function(df_species) {
  if (is.null(df_species) || nrow(df_species) == 0) {
    return("No species data available.")
  }
  species_counts <- df_species %>%
    count(species_name) %>%
    arrange(desc(n))
  total <- sum(species_counts$n)
  species_sentences <- glue::glue("{species_counts$n} are *{species_counts$species_name}*")
  if (nrow(species_counts) == 1) {
    final_sentence <- species_sentences
  } else if (nrow(species_counts) == 2) {
    final_sentence <- paste(species_sentences, collapse = " and ")
  } else {
    final_sentence <- paste0(
      paste(head(species_sentences, -1), collapse = ", "),
      ", and ",
      tail(species_sentences, 1)
    )
  }
  return(glue("**Species Identification:** In the Species Prediction table, **{total} isolates** were identified: {final_sentence}."))
}


# generate dynamic AMR summary.
generate_amr_summary <- function(amr_data) {
  if (is.null(amr_data) || nrow(amr_data) == 0) {
    return("No AMR data available.")
  }
  # extract only the antimicrobial columns.
  amr_cols <- amr_data[, 5:ncol(amr_data)]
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
  highlight_abx <- function(name) {
    if (name %in% first_line) {
      glue("**{name}** *(first-line treatment)*")
    } else {
      name
    }
  }
  # build resistant sentence fragments.
  resist_text <- amr_summary_df %>%
    filter(RESISTANT > 0) %>%
    rowwise() %>%
    mutate(fragment = glue("{RESISTANT} isolates were resistant to {highlight_abx(antibiotic)}")) %>%
    pull(fragment)
  # build intermediate sentence fragments.
  inter_text <- amr_summary_df %>%
    filter(INTERMEDIATE > 0) %>%
    rowwise() %>%
    mutate(fragment = glue("{INTERMEDIATE} had intermediate resistance to {highlight_abx(antibiotic)}")) %>%
    pull(fragment)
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
  # build summary sentences for each VF.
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
  # convert to long format.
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
  # count close pairs.
  n_close_pairs <- nrow(snp_long)
  # analyse SNP distances.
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
    # try to calculate from amr_phenotype if avail.
    if ("amr_phenotype" %in% names(metadata) || "AMR.PHENOTYPE" %in% names(metadata)) {
      phenotype_col <- if ("AMR.PHENOTYPE" %in% names(metadata)) "AMR.PHENOTYPE" else "amr_phenotype"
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
  # generate status sentences.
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


# helper function to find name columns.
find_name_column <- function(df) {
  possible_names <- c("NAME", "name", "Genome.Name", "Genome Name", "genome.name", "isolate", "id")
  for (name in possible_names) {
    if (name %in% names(df)) {
      return(name)
    }
  }
  return(NULL)
}


# Enhanced PopPUNK cluster analysis.
parse_poppunk_cluster <- function(cluster_value) {
  cluster_str <- as.character(cluster_value)
  # handle missing/invalid values.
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
  # check if it's a simple cluster (just "1" or "VC1").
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
     # check if "1" is among the clusters.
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


# ENHANCED CONFIDENCE SCORING SYSTEM - some of this function has been deprecated, although part of this function is still necesssary for app to function.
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
    # count the supporting evidences.
    evidence_count <- sum(c(supporting_markers$has_toxigenic, 
                            supporting_markers$has_pandemic_st, 
                            supporting_markers$has_epidemic_serogroup))
    if (evidence_count >= 3) {
      # strong evidence - minimal penalty.
      quality_penalty <- 5
      confidence_factors <- c(confidence_factors, "Novel PopPUNK cluster with strong supporting evidence")
    } else if (evidence_count >= 2) {
      # moderate evidence - some penalty.
      quality_penalty <- 15
      confidence_factors <- c(confidence_factors, "Novel PopPUNK cluster with moderate supporting evidence")
    } else {
      # weak evidence - significant penalty.
      quality_penalty <- 25
      confidence_factors <- c(confidence_factors, "Novel PopPUNK cluster with limited supporting evidence")
    }
    confidence_score <- confidence_score - quality_penalty
  }
  # quality score bonus (if assembly quality data avail). 
  if (!is.null(supporting_markers$quality_score) && !is.na(supporting_markers$quality_score)) {
    if (supporting_markers$quality_score >= 2.5) {
      confidence_score <- confidence_score + 5
      confidence_factors <- c(confidence_factors, "Optimal assembly quality")
    } else if (supporting_markers$quality_score < 1.5) {
      confidence_score <- confidence_score - 10
      confidence_factors <- c(confidence_factors, "Suboptimal assembly quality")
    }
  }
  # figure out confidence category here.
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


# helper function to get supporting markers for an isolate.
get_supporting_markers <- function(isolate_name, df_typing, vir_data, quality_data) {
  # find isolate in typing data - try multiple approaches.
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
          # keep this warning as it's useful for troubleshooting after.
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
  # check ST.
  st_col_names <- c("mlst_st_non_o1_o139_pub_mlst", "MLST ST (Non-O1/O139 (PubMLST))")
  has_pandemic_st <- FALSE
  for (st_col in st_col_names) {
    if (st_col %in% names(df_typing)) {
      st_value <- df_typing[[st_col]][typing_idx]
      # ST value validation and conversion.
      if (!is.na(st_value) && !is.null(st_value) && st_value != "" && st_value != "-") {
        # handle various ST formats - clean.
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
        # clean & standardise serogroup value.
        serogroup_clean <- toupper(trimws(serogroup_value))
        has_epidemic_serogroup <- serogroup_clean %in% c("O1", "O139")
      }
      break
    }
  }
  # check toxigenic status.
  has_toxigenic <- FALSE
  if (!is.null(vir_data)) {
    # try find isolate in virulence data.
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
  # quality score (PLACEHOLDER).
  quality_score <- NA
  if (!is.null(quality_data)) {
    # this would need to be implemented based on the quality data structure.
  }
  return(list(
    has_toxigenic = has_toxigenic,
    has_pandemic_st = has_pandemic_st,
    has_epidemic_serogroup = has_epidemic_serogroup,
    quality_score = quality_score
  ))
}


# GTFCC ASSESSMENT LOGIC - another important function for the public health assessment notification.
enhanced_gtfcc_lineage_assessment <- function(df_typing, vir_data = NULL, quality_data = NULL) {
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
  definitive_7pet <- 0  # clean VC1 assignments.
  probable_7pet <- 0    # concatenated/merged clusters containing "1" w/ supporting evidence.
  possible_7pet <- 0    # concatenated/merged clusters containing "1" without strong support.
  non_7pet <- 0         # everything else...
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
    supporting_markers <- get_supporting_markers(isolate_name, df_typing, vir_data, quality_data)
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
        if (confidence$category %in% c("High", "Moderate")) {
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
        if (evidence_count >= 3 && confidence$category %in% c("High", "Moderate")) {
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
    # main summary statement - start with just background explanation.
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
        # combine all details.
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
      # create detailed breakdown of everything.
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
    likelihood_color <- case_when(
      likelihood_result$likelihood == "Likely 7PET" ~ "#d32f2f",      # red (high priority).
      likelihood_result$likelihood == "Possibly 7PET" ~ "#f57c00",    # orange (medium priority).
      likelihood_result$likelihood == "Unlikely 7PET" ~ "#2e7d32",    # green (low priority).
      likelihood_result$likelihood == "Likely Not 7PET" ~ "#2e7d32",  # green (low priority).
      TRUE ~ "#666666"  # grey fallback.
    )
    report_html <- paste0(report_html, 
                          '<li><strong>', isolate_name, '</strong>: ', 
                          cluster_description, ' - ', evidence_text, 
                          '<br><em style="color: ', likelihood_color, ';">→ ', 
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
  # check if we have all required files.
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
  # generate the base summary dataframe.
  summary_df <- data.frame(
    Isolate_ID = metadata[[id_col]],
    stringsAsFactors = FALSE
  )
  # add basic metadata - more flexible approach with case-insensitive matching.
  metadata_mapping <- list(
    "Collection_Date" = c("DATE", "Date", "date", "collection_date", "Collection Date"),
    "Country" = c("COUNTRY", "Country", "country"),
    "Isolation_Source" = c("ISOLATION", "Isolation", "isolation", "SOURCE", "Source", "source"),
    "Longitude" = c("LONGITUDE", "Longitude", "longitude", "long", "LONG"),
    "Latitude" = c("LATITUDE", "Latitude", "latitude", "lat", "LAT"),
    "AMR_Risk_Category" = c("AMR_RISK", "AMR.RISK", "amr_risk", "amr.risk"),
    "Detailed_Source" = c("SOURCE.(DETAILED)", "SOURCE (DETAILED)", "Source (Detailed)", "source_detailed", "SOURCE_DETAILED"),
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
  # add the species info if its avail.
  if (!is.null(values$df_species)) {
    # identify the ID column in species dataframe.
    species_id_col <- find_column(values$df_species, possible_id_cols)
    if (!is.null(species_id_col)) {
      # find species column.
      species_col <- find_column(values$df_species, c("species_name", "Species Name", "Species.Name", "species name", "Species_Name", "species", "SPECIES", "Species"))
      if (!is.null(species_col)) {
        species_df <- values$df_species[, c(species_id_col, species_col)]
        colnames(species_df)[colnames(species_df) == species_id_col] <- "Isolate_ID"
        colnames(species_df)[colnames(species_df) == species_col] <- "Species"
        summary_df <- merge(summary_df, species_df, by = "Isolate_ID", all.x = TRUE)
      }
    }
  }
  # add typing info if avail.
  if (!is.null(values$df_typing)) {
    typing_id_col <- find_column(values$df_typing, possible_id_cols)
    if (!is.null(typing_id_col)) {
      # search for various typing columns:
      typing_col_mapping <- list(
        "Lineage" = c("vc", "VC", "lineage", "LINEAGE", "Lineage"),
        "Clade" = c("Clade", "clade", "CLADE"),
        "Serogroup" = c("v_cholerae_serogroup", "V_CHOLERAE_SEROGROUP", "V. CHOLERAE SEROGROUP", "V..CHOLERAE.SEROGROUP", "V CHOLERAE SEROGROUP", "v. cholerae serogroup", "V. Cholerae Serogroup", "v..cholerae.serogroup", "serogroup", "SEROGROUP", "Serogroup"),
        "PredBiotype" = c("pred_biotype", "PRED_BIOTYPE", "biotype", "BIOTYPE", "Biotype", "BIOTYPE PHENOTYPE", "BIOTYPE.PHENOTYPE"),
        "MLST_ST" = c("mlst_st_non_o1_o139_pub_mlst", "MLST_ST", "mlst_st", "ST", "st"),
        "Inc_Types" = c("Inc Types", "INC TYPES", "inc_types", "Inc.Types")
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
  # add MLST info if avail.
  if (!is.null(values$df_mlst)) {
    mlst_id_col <- find_column(values$df_mlst, possible_id_cols)
    if (!is.null(mlst_id_col)) {
      # locate MLST sequence type column.
      st_col <- find_column(values$df_mlst, c("ST", "st", "sequence_type", "SEQUENCE_TYPE"))
      if (!is.null(st_col)) {
        mlst_df <- values$df_mlst[, c(mlst_id_col, st_col)]
        colnames(mlst_df)[colnames(mlst_df) == mlst_id_col] <- "Isolate_ID"
        colnames(mlst_df)[colnames(mlst_df) == st_col] <- "MLST_Sequence_Type"
        summary_df <- merge(summary_df, mlst_df, by = "Isolate_ID", all.x = TRUE)
      }
    }
  }
  # add key AMR info.
  if (!is.null(values$amr)) {
    amr_id_col <- find_column(values$amr, possible_id_cols)
    if (!is.null(amr_id_col)) {
      # look for 4 key antibiotics.
      key_abx_mapping <- list(
        "Doxycycline" = c("Doxycycline", "doxycycline", "DOXYCYCLINE", "Doxy", "doxy", "DOXY", "DOX", "dox"),
        "Azithromycin" = c("Azithromycin", "azithromycin", "AZITHROMYCIN", "Azith", "azith", "AZITH", "AZM", "azm"),
        "Ciprofloxacin" = c("Ciprofloxacin", "ciprofloxacin", "CIPROFLOXACIN", "Cipro", "cipro", "CIPRO", "CIP", "cip"),
        "Tetracycline" = c("Tetracycline", "tetracycline", "TETRACYCLINE", "Tetra", "tetra", "TETRA", "TET", "tet")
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
        # re-name columns to standardised antibiotic names.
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
        "ctxA" = c("ctxA", "CTXA", "ctx_a", "CTX_A"),
        "ctxB" = c("ctxB", "CTXB", "ctx_b", "CTX_B"),
        "TCP_cluster" = c("TCP cluster", "TCP.cluster", "tcp_cluster", "TCP", "tcp")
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
      # search for key stats.
      stats_mapping <- list(
        "Genome_Size" = c("Total.length", "TOTAL.LENGTH", "total_length", "genome_size", "GENOME_SIZE", "GENOME LENGTH", "GENOME.LENGTH", "GENOME_LENGTH", "genome length", "genome.length", "genome_length", "Genome Length", "Genome.Length", "Genome_Length"),
        "Contig_Count" = c("No..contigs", "NO..CONTIGS", "contig_count", "CONTIG_COUNT", "contigs", "CONTIGS"),
        "N50" = c("N50", "n50"),
        "GC_Content" = c("%.GC.CONTENT", "% GC CONTENT", "%_GC_CONTENT", "% gc content", "%.gc.content", "%_gc_content", "%.GC.Content")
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
        # re-name columns to standardised names as per.
        for (col in names(found_stats)) {
          if (col %in% colnames(stats_df)) {
            colnames(stats_df)[colnames(stats_df) == col] <- found_stats[[col]]
          }
        }
        summary_df <- merge(summary_df, stats_df, by = "Isolate_ID", all.x = TRUE)
      }
    }
  }
  # reorder columns in a logical sequence.
  col_order <- c(
    "Isolate_ID", "Species", "Lineage", "Clade", "Serogroup", "PredBiotype", "MLST_Sequence_Type", "MLST_ST", "Inc_Types", 
    "Collection_Date", "Country", "Isolation_Source", "Detailed_Source", "Longitude", "Latitude",
    "AMR_Risk_Category", "AMR_Phenotype", "Doxycycline", "Azithromycin", "Ciprofloxacin", "Tetracycline",
    "ctxA", "ctxB", "TCP_cluster", 
    "Genome_Size", "Contig_Count", "N50", "Average_Coverage"
  )
  # only include columns that actually exist in dataframe.
  col_order <- col_order[col_order %in% names(summary_df)]
  # add any remaining columns at the finish.
  remaining_cols <- setdiff(names(summary_df), col_order)
  col_order <- c(col_order, remaining_cols)
  # reorder columns.
  summary_df <- summary_df[, col_order]
  # log the columns we found for debugging in case we need to debug.
  message("Tabular summary generated with columns: ", paste(names(summary_df), collapse = ", "))
  return(summary_df)
}


# function to detect what level of precision the users date input has - needed for sample timeline in technical report -
# Returns: "day" (full date), "month" (month + year), or "year" (year only).
detect_date_precision <- function(date_value) {
  value <- as.character(date_value)
  # handle NA / empty values.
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
  month_year_patterns <- c(         # What each means...
    "^[A-Za-z]+ \\d{4}$",           # "February 2022" or "Feb 2022".
    "^\\d{1,2}/\\d{4}$",            # "02/2022".
    "^\\d{1,2}-\\d{4}$",            # "02-2022".
    "^\\d{4}-\\d{1,2}$",            # "2022-02".
    "^\\d{4}/\\d{1,2}$"             # "2022/02".
  )
  for (pattern in month_year_patterns) {
    if (grepl(pattern, clean_value, ignore.case = TRUE)) {
      return("month")
    }
  }
  # FULL DATE: If we get here & it looks like it has a day component:
  full_date_patterns <- c(
    "\\d{1,2}[/-]\\d{1,2}[/-]\\d{2,4}",  # Various numeric formats...
    "\\d{1,2} [A-Za-z]+ \\d{4}",          # "21 February 2022".
    "[A-Za-z]+ \\d{1,2},? \\d{4}",        # "February 21, 2022".
    "\\d{4}[/-]\\d{1,2}[/-]\\d{1,2}"      # ISO format "2022-02-21".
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


# function to get the overall precision level for a dataset.
# returns the coarsest precision found (if ANY are year-only, uses year aggregation).
# this is also important for the timeline code to decide how to aggregate.
get_dataset_date_precision <- function(df) {
  if (!"date_precision" %in% names(df)) {
    return("day")  # default to day if we don't have precision info.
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
      # skip if NA / empty.
    if (is.na(value) || trimws(value) == "") {
      parsed_dates[i] <- NA
      next
    }
    # clean the value & remove ordinals suffixes.
    clean_value <- trimws(value)
    clean_value <- gsub("\\b(\\d{1,2})(st|nd|rd|th)\\b", "\\1", clean_value, ignore.case = TRUE)
    parsed_date <- NA
    # strategy 1: if it's just a year, create January 1st of that year (previous defined functions override this for sample timeline specifically).
    if (grepl("^\\d{4}$", clean_value)) {
      year_val <- as.numeric(clean_value)
      if (year_val >= 1900 && year_val <= 2030) {
        parsed_dates[i] <- as.Date(paste0(year_val, "-01-01"))
        next
      }
    }
    # strategy 2: try to parse as full date.
    date_formats <- c(   # different date formats:
      "%d %B %Y",        # 21 February 2022.
      "%d %b %Y",        # 21 Feb 2022.
      "%d/%m/%Y",        # 21/02/2022.
      "%d-%m-%Y",        # 21-02-2022.
      "%d.%m.%Y",        # 21.02.2022.
      "%B %Y",           # February 2022 -> will become 1st of month.
      "%b %Y",           # Feb 2022 -> will become 1st of month.
      "%m/%Y",           # 02/2022 -> will become 1st of month.
      "%m-%Y",           # 02-2022 -> will become 1st of month.
      "%Y-%m-%d",        # 2022-02-21.
      "%Y/%m/%d",        # 2022/02/21.
      "%d-%B-%Y",        # 21-February-2022.
      "%d %B, %Y",       # 21 February, 2022.
      "%B %d, %Y",       # February 21, 2022.
      "%d %b, %Y"        # 21 Feb, 2022.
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
    # last resort here: if we can extract a year, use January 1st of that year...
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
  # add parsed dates if not already present.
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
    # fallback to standardised formatting if we can't find OG's.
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