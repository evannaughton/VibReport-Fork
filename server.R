##############################
###      SERVER LOGIC      ###
##############################
server <- function(input, output, session) {
  updateTabItems(session, "tabs", "upload")
  # ui.R is built once when the app starts, so its Sys.Date() default is the app's start date - reset it to today for each new session.
  updateDateInput(session, "report_date", value = Sys.Date())
  # every file this session writes (rendered reports, their copied resources, CSV repair copies) goes in its own folder, and is not loose in tempdir().
  session_dir <- file.path(tempdir(), paste0("vibreport_session_", session$token))
  dir.create(session_dir, showWarnings = FALSE, recursive = TRUE)
  session$onSessionEnded(function() unlink(session_dir, recursive = TRUE))
  # important information box, shown at the start of every session - it can only be closed with the OK button - also reopened by link in the footer.
  show_terms <- function() showModal(modalDialog(
    title = "Important Information",
    p("This web portal is for research purposes only. VibReport and its outputs – reports or ‘genomic report cards’ – have not been validated for clinical use."),
    p("The portal relates to the manuscript: ",
      "Evan P. Naughton, Mpanga Kasonde, Avril Coghlan, Jolynne Mokaya, Guus van de Steeg, Florent Lassalle, Kevin Pepper, Lia Bote, David Murphy, Harriet Ng’ombe, Charlie C. Luchen, Caroline Chisenga, Nicholas R. Thomson, Matthew J. Dorman (2026). ",
      "Automated genomic surveillance report cards to enable pathogen control and elimination exemplified by cholera. ",
      if (is.na(MANUSCRIPT_URL)) em("Preprint forthcoming.") else tagList(em("medRxiv"), " (preprint). ", tags$a(href = MANUSCRIPT_URL, target = "_blank", MANUSCRIPT_URL))),
    p("VibReport is designed to produce reports using analyses generated from bacterial genome sequencing data. No potentially-identifiable or identifiable personal data are stored or required by VibReport."),
    footer = tagList(
      p(class = "terms-confirm", HTML("By using this web portal you confirm that you <strong>understand the limitations of this research tool</strong>.")),
      modalButton("OK")
    ),
    easyClose = FALSE,
    size = "m"
  ))
  show_terms()
  observeEvent(input$show_terms, show_terms())
  # idle timeout - the browser sends input$user_activity (at most once a minute) while user is moving the mouse, typing, scrolling etc...
  # 
  # a session idle for IDLE_TIMEOUT_MINS is closed, so a forgotten tab doesnt keep its temp folder (and uploaded data in memory) forever.
  last_activity <- reactiveVal(Sys.time())
  idle_warning_shown <- FALSE
  observeEvent(input$user_activity, {
    last_activity(Sys.time())
    if (idle_warning_shown) {
      removeNotification("idle_warning")
      idle_warning_shown <<- FALSE
    }
  })
  observe({
    invalidateLater(60 * 1000)
    idle_mins <- as.numeric(difftime(Sys.time(), isolate(last_activity()), units = "mins"))
    if (idle_mins >= IDLE_TIMEOUT_MINS) {
      message("Closing session after ", round(idle_mins), " minutes of inactivity")
      removeNotification("idle_warning")
      session$sendCustomMessage("vibreport_idle_timeout", list(minutes = IDLE_TIMEOUT_MINS))
      # close only once the message above has reached the browser.
      session$onFlushed(function() session$close(), once = TRUE)
    } else if (idle_mins >= IDLE_TIMEOUT_MINS - IDLE_WARNING_MINS && !idle_warning_shown) {
      showNotification(
        paste0("You have been inactive for a while. This session will close in ", IDLE_WARNING_MINS,
               " minutes, and your uploaded files and generated reports will be cleared, unless you move the mouse or press a key."),
        duration = NULL, type = "warning", id = "idle_warning"
      )
      idle_warning_shown <<- TRUE
    }
  })
  # function to calculate predicted AMR resistance from AMR profile data.
  calculate_amr_risk_from_profile <- function(amr_data, metadata) {
    if (is.null(amr_data) || nrow(amr_data) == 0) {
      return(metadata)
    }
    amr_cols <- tolower(names(amr_data))
    meta_cols <- tolower(names(metadata))
    dup_cols <- which(duplicated(names(metadata)))
    if (length(dup_cols) > 0) {
      message("WARNING: Found duplicate column names in metadata: ", 
              paste(names(metadata)[dup_cols], collapse=", "))
      for (i in dup_cols) {
        names(metadata)[i] <- paste0(names(metadata)[i], "_", i)
        message("Renamed duplicate column to: ", names(metadata)[i])
      }
      meta_cols <- tolower(names(metadata))
    }
    amr_name_col <- which(amr_cols %in% c("genome.name", "genome name", "Genome.Name", "Genome Name", "name", "NAME", "isolate", "id"))
    meta_name_col <- which(meta_cols %in% c("name", "NAME", "genome.name", "genome name", "Genome.Name", "Genome Name", "isolate", "id", "genome.name"))
    if (length(amr_name_col) == 0 || length(meta_name_col) == 0) {
      warning("Cannot match AMR data to metadata - missing name columns")
      return(metadata)
    }
    amr_name_colname <- names(amr_data)[amr_name_col[1]]
    meta_name_colname <- names(metadata)[meta_name_col[1]]
    doxy_col <- which(amr_cols %in% c("doxycycline", "dox", "doxy", "Doxycycline"))
    azi_col <- which(amr_cols %in% c("azithromycin", "azm", "azi", "Azithromycin"))
    cipro_col <- which(amr_cols %in% c("ciprofloxacin", "cip", "cipro", "Ciprofloxacin"))
    if (length(doxy_col) == 0 || length(azi_col) == 0 || length(cipro_col) == 0) {
      warning("One or more required antibiotic columns not found in AMR data")
      return(metadata)
    }
    doxy_colname <- names(amr_data)[doxy_col[1]]
    azi_colname <- names(amr_data)[azi_col[1]]
    cipro_colname <- names(amr_data)[cipro_col[1]]
    message("Found doxycycline column: ", doxy_colname)
    message("Found azithromycin column: ", azi_colname)
    message("Found ciprofloxacin column: ", cipro_colname)
    message("Doxycycline values: ", paste(unique(amr_data[[doxy_colname]]), collapse=", "))
    message("Azithromycin values: ", paste(unique(amr_data[[azi_colname]]), collapse=", "))
    message("Ciprofloxacin values: ", paste(unique(amr_data[[cipro_colname]]), collapse=", "))
    # DF for storing AMR resistance calls. Built by the shared build_frontline_score_table() in
    # utils.R rather than inline, so the scores the reports resolve straight from the antibiotics
    # export are the same numbers as the ones joined onto the metadata here - see the note there.
    amr_risk_df <- build_frontline_score_table(amr_data, name_col = amr_name_colname)
    if (is.null(amr_risk_df)) {
      warning("Could not build frontline AMR score table from AMR data")
      return(metadata)
    }
    names(amr_risk_df)[names(amr_risk_df) == "NAME"] <- amr_name_colname
    message("AMR_RESISTANCE_SCORE values calculated: ", paste(unique(amr_risk_df$AMR_RESISTANCE_SCORE), collapse=", "))
    message("First few AMR_RESISTANCE_LABEL values: ", paste(head(amr_risk_df$AMR_RESISTANCE_LABEL), collapse=", "))
    message("Joining by setting '", amr_name_colname, "' = '", meta_name_colname, "'")
    # match the genome names with metadata and add the AMR_RESISTANCE_SCORE/LABEL columns.
    joined <- left_join(
      metadata,
      amr_risk_df,
      by = setNames(amr_name_colname, meta_name_colname)
    )
    # check if join worked.
    if ("AMR_RESISTANCE_SCORE" %in% names(joined)) {
      message("Join successful! AMR_RESISTANCE_SCORE column created with values: ",
              paste(unique(joined$AMR_RESISTANCE_SCORE), collapse=", "))
    } else {
      message("Join failed! AMR_RESISTANCE_SCORE column not created.")
    }
    # if the join failed and produced no usable scores at all, this is a fallback.
    if (!"AMR_RESISTANCE_SCORE" %in% names(joined) || all(is.na(joined$AMR_RESISTANCE_SCORE))) {
      message("Standard join didn't produce usable results, trying fallback method...")
      joined$AMR_RESISTANCE_SCORE <- NA_real_
      joined$AMR_RESISTANCE_LABEL <- "No Frontline AMR Score available (no AMR genotype data)"
      amr_risk_df$clean_name <- trimws(tolower(amr_risk_df[[amr_name_colname]]))
      joined$clean_name <- trimws(tolower(joined[[meta_name_colname]]))
      for (i in 1:nrow(joined)) {
        meta_name <- joined$clean_name[i]
        # find the matching row in AMR resistance data.
        match_idx <- which(amr_risk_df$clean_name == meta_name)
        if (length(match_idx) > 0) {
          joined$AMR_RESISTANCE_SCORE[i] <- amr_risk_df$AMR_RESISTANCE_SCORE[match_idx[1]]
          joined$AMR_RESISTANCE_LABEL[i] <- amr_risk_df$AMR_RESISTANCE_LABEL[match_idx[1]]
          message("Matched '", joined[[meta_name_colname]][i], "' to '",
                  amr_risk_df[[amr_name_colname]][match_idx[1]], "' with score ",
                  amr_risk_df$AMR_RESISTANCE_SCORE[match_idx[1]])
        }
      }
      joined$clean_name <- NULL
    }
    message("Final AMR_RESISTANCE_SCORE values: ", paste(unique(joined$AMR_RESISTANCE_SCORE), collapse=", "))
    message("AMR resistance calculation completed")
    return(joined)
  }
  # function for consistent AMR_RESISTANCE_SCORE naming across the app.
  standardise_amr_risk_column <- function(metadata) {
    possible_names <- c("AMR_RESISTANCE_SCORE", "amr_resistance_score", "AMR.RESISTANCE.SCORE")
    existing_col <- possible_names[possible_names %in% names(metadata)]
    if (length(existing_col) > 0) {
      result <- metadata
      if (existing_col[1] != "AMR_RESISTANCE_SCORE") {
        result <- metadata %>%
          rename(AMR_RESISTANCE_SCORE = existing_col[1])
      }
      return(result)
    }
    return(metadata)
  }
  # values to store data & state.
  values <- reactiveValues(
  # file storage:
    tree = NULL,
    tree_metadata = NULL,
    df_metadata = NULL,
    raw_df_metadata = NULL,
    amr_genes = NULL,
    amr = NULL,
    snp_data = NULL,
    df_stats = NULL,
    df_typing = NULL,
    df_inctyper = NULL,
    df_mlst = NULL,
    snp_matrix = NULL,
    score_matrix = NULL,
    vir = NULL,
    # state management:
    qc_excluded_isolates = NULL,
    metadata_missing_isolates = NULL,
    files_validated = FALSE,
    processed_data = NULL,
    metadata = NULL,
    report_title = NULL,
    report_date = NULL,
    geo_level = NULL,
    geo_value = NULL,
    report_type = NULL,
    report_file = NULL,
    report_generated = FALSE,
    error_message = NULL,
    uploaded_image_path = NULL,
    uploaded_image_name = NULL
  )
  # output template status.
  output$template_status <- renderPrint({
    mid_template <- get_template_path("level_2_report.Rmd")
    tech_template <- get_template_path("level_1_report.Rmd")
    cat("Level 2 template:\n")
    cat("Path:", mid_template, "\n")
    cat("Exists:", file.exists(mid_template), "\n\n")
    cat("Level 1 template:\n")
    cat("Path:", tech_template, "\n")
    cat("Exists:", file.exists(tech_template), "\n\n")
    cat("Current working directory:", getwd(), "\n")
    if (dir.exists("report_templates")) {
      cat("Files in report_templates:\n")
      cat(paste(" -", list.files("report_templates"), collapse = "\n"))
    } else {
      cat("report_templates directory does not exist\n")
    }
  })
  # DEBUG params when generate is clicked.
  output$params_debug <- renderPrint({
    req(input$generate_report)
    isolate({
      list(
        report_title = input$report_title,
        report_date = input$report_date,
        metadata = !is.null(values$df_metadata),
        tree_data = !is.null(values$tree),
        tree_metadata = !is.null(values$tree_metadata),
        sample_data = list(
          typing = !is.null(values$df_typing),
          amr = !is.null(values$amr),
          vir = !is.null(values$vir),
          snp_matrix = !is.null(values$snp_matrix),
          df_stats = !is.null(values$df_stats),
          df_mlst = !is.null(values$df_mlst),
          score_matrix = !is.null(values$score_matrix),
          amr_genes = !is.null(values$amr_genes),
          snp_data = !is.null(values$snp_data),
          df_inctyper = !is.null(values$df_inctyper)
        )
      )
    })
  })
  # function for reading CSV files.
  read_csv_file <- function(file) {
    if (is.null(file)) return(NULL)
    tryCatch({
      raw_text <- readLines(file$datapath, encoding = "UTF-8", warn = FALSE)
      # Strip UTF-8 BOM from the first line if present... Pathogenwatch occasionally exports nearly-empty files (e.g. plasmidfinder when no replicons were detected) that contain nothing but a BOM marker - without this step those files crash into the error handler below...
      if (length(raw_text) > 0) {
        raw_text[1] <- sub("^\xef\xbb\xbf", "", raw_text[1])
      }
      # Drop any lines that are entirely whitespace, then check whether anything useful remains.
      raw_text <- raw_text[nzchar(trimws(raw_text))]
      if (length(raw_text) == 0) {
        # This is a clean, expected empty - NO read failure. Return NULL quietly.
        message("File appears empty after BOM/whitespace removal: ", file$name, " - treating as no data")
        return(NULL)
      }
      fixed_file_path <- tempfile("fixed_", tmpdir = session_dir, fileext = ".csv")
      writeLines(c(raw_text, ""), fixed_file_path)
      # read the CSV file.
      data <- read.csv(fixed_file_path, 
                       stringsAsFactors = FALSE, 
                       check.names = FALSE, 
                       na.strings = c("", "NA", "<NA>"),
                       blank.lines.skip = TRUE,
                       fill = TRUE)  
      unlink(fixed_file_path)
      # check if DF is empty.
      if (nrow(data) == 0) {
        showNotification("File is empty", type = "warning")
        return(NULL)
      }
      # replace empty strings with NA across all character columns.
      data[] <- lapply(data, function(x) {
        if (is.character(x)) {
          # trim whitespace first, then convert anything blank to NA.
          x[trimws(x) == ""] <- NA
        }
        return(x)
      })
      # the Inc Types column from PlasmidFinder needs NAs converted back to "No" rather than left as NA.
      if ("Inc Types" %in% names(data)) {
        data[["Inc Types"]][is.na(data[["Inc Types"]])] <- "No"
      }
      # columns that are entirely NA can cause problems downstream - convert to character type so they at least have a consistent type.
      all_na_cols <- sapply(data, function(x) all(is.na(x)))
      if (any(all_na_cols)) {
        for (col in names(data)[all_na_cols]) {
          data[[col]] <- as.character(data[[col]])
        }
      }
      return(data)
    }, error = function(e) {
      # something actually went wrong - try second approach before giving up.
      message("Error in first read attempt, trying different method...")
      tryCatch({
        # fread from data.table is more tolerant of malformed CSVs than base read.csv.
        if (requireNamespace("data.table", quietly = TRUE)) {
          data <- data.table::fread(file$datapath, data.table = FALSE, fill = TRUE)
          data[] <- lapply(data, function(x) {
            if (is.character(x)) {
              x[trimws(x) == ""] <- NA
            }
            return(x)
          })
          if ("Inc Types" %in% names(data)) {
            data[["Inc Types"]][is.na(data[["Inc Types"]])] <- "No"
          }
          return(data)
        } else {
          # last resort if data.table isnt available - open raw connection: read the lines manually, and write a clean temp file for read.csv.
          con <- file(file$datapath, "r")
          lines <- readLines(con, warn = FALSE)
          close(con)
          if (length(lines) > 0) {
            fixed_final_path <- tempfile("fixed_final_", tmpdir = session_dir, fileext = ".csv")
            writeLines(c(lines, ""), fixed_final_path)
            data <- utils::read.csv(fixed_final_path, 
                                    stringsAsFactors = FALSE,
                                    check.names = FALSE,
                                    na.strings = c("", "NA", "<NA>"),
                                    blank.lines.skip = TRUE,
                                    fill = TRUE)
            unlink(fixed_final_path)
            data[] <- lapply(data, function(x) {
              if (is.character(x)) {
                x[trimws(x) == ""] <- NA
              }
              return(x)
            })
            if ("Inc Types" %in% names(data)) {
              data[["Inc Types"]][is.na(data[["Inc Types"]])] <- "No"
            }
            return(data)
          }
        }
      }, error = function(e2) {
        message("Fallback read attempt also failed: ", e2$message)
        showNotification(paste("Error reading file - both methods failed:", file$name), type = "error")
        return(NULL)
      })
      message("Error in file: ", file$name, " - ", e$message)
      showNotification(paste("Error reading file:", file$name), type = "error")
      return(NULL)
    }, warning = function(w) {
      message("Warning in file: ", file$name, " - ", w$message)
      NULL
    })
  }
  # function to specifically read tree file.
  read_tree_file <- function(file) {
    if (is.null(file)) return(NULL)
    tryCatch({
      ape::read.tree(file$datapath)
    }, error = function(e) {
      message("Error reading tree file: ", e$message)
      showNotification(paste("Error reading tree file:", file$name), type = "error")
      NULL
    })
  }
  # dynamic UI for file selection here.
  output$preview_file_selector <- renderUI({
    available_files <- c()
    file_labels <- c()
    file_mapping <- list(
      "tree_metadata" = "Tree Metadata (Contextual)",
      "df_metadata" = "Isolate Metadata",
      "amr_genes" = "AMR Genes",
      "amr" = "AMR Profile (Antibiotics)",
      "snp_data" = "AMR Variants",
      "df_stats" = "Assembly Stats",
      "df_typing" = "Isolate Typing",
      "df_inctyper" = "PlasmidFinder",
      "df_mlst" = "MLST",
      "vir" = "Virulence",
      "snp_matrix" = "Difference Matrix",
      "score_matrix" = "Score Matrix"
    )
    for (file_name in names(file_mapping)) {
      if (!is.null(values[[file_name]])) {
        available_files <- c(available_files, file_name)
        file_labels <- c(file_labels, file_mapping[[file_name]])
      }
    }
    if (length(available_files) == 0) {
      return(HTML("<div class='alert alert-warning'>No files uploaded yet. Please upload files in the Upload tab.</div>"))
    }
    selectInput("preview_file", "Choose File:",
                choices = setNames(available_files, file_labels),
                selected = available_files[1])
  })
  # date range UI created dynamically based on the metadata.
  output$date_range_ui <- renderUI({
    req(values$df_metadata)
    create_date_range_ui(values$df_metadata)
  })
  # filtered data reactive.
  filtered_data <- reactive({
    req(values$df_metadata)
    if (is.null(input$date_range)) {
      return(values$df_metadata)
    }
    filter_data_by_date(values$df_metadata, input$date_range)
  })
  # HANDLE FILE UPLOAD - this fires off every time the Smart Upload box is used, whether the user drops everything at once or one file at a time. Shiny replaces input$multi_file_uploads contents on
  # every interaction (it doesnt accumulate...), so each firing only sees the file(s) just dropped - everything already uploaded lives on in values$ from previous firings.
  observeEvent(input$multi_file_upload, {
    req(input$multi_file_upload)
    showNotification("Processing uploaded files...",
                     id = "processing",
                     duration = NULL,
                     type = "message")
    # classify uploaded files using utility function.
    tryCatch({
      classified <- classify_uploaded_files(input$multi_file_upload)
      values$multi_upload_classified <- classified
      metadata_arrived_this_batch <- FALSE
      for (file_type in names(classified$matched)) {
        file_info <- classified$matched[[file_type]]
        # create mock file input object that matches what the existing code expects.
        mock_file <- list(
          name = file_info$filename,
          size = file_info$size,
          type = ifelse(grepl("\\.nwk$", file_info$filename), "text/plain", "text/csv"),
          datapath = file_info$datapath
        )
        # process the files.
        if (file_type == "tree") {
          values$tree <- read_tree_file(mock_file)
        } else if (file_type == "df_metadata") {
        # store a durable raw copy - this is NOT cleared after use, so metadata uploaded before or after the analysis files makes no difference: the block below always reprocesses
        # AMR status + the QC filter fresh from this raw copy against whatever analysis files currently exist in values$, every single time any file arrives.
          values$raw_df_metadata <- standardise_date_column(normalise_metadata(read_csv_file(mock_file)))
          metadata_arrived_this_batch <- TRUE
        } else if (file_type == "amr") {
          values$amr <- normalise_antibiotics(read_csv_file(mock_file))
        } else if (file_type == "amr_genes") {
          values$amr_genes <- normalise_amr_genes(read_csv_file(mock_file))
        } else if (file_type == "snp_data") {
          values$snp_data <- normalise_amr_variants(read_csv_file(mock_file))
        } else if (file_type == "df_stats") {
          values$df_stats <- normalise_assembly_stats(read_csv_file(mock_file))
        } else if (file_type == "df_typing") {
          values$df_typing <- normalise_typing(read_csv_file(mock_file))
        } else if (file_type == "vir") {
          values$vir <- normalise_virulence(read_csv_file(mock_file))
        } else if (file_type == "df_inctyper") {
        # Pathogenwatch sometimes exports a near-empty PlasmidFinder file when nothing was detected - use an empty placeholder rather than NULL.
          new_inctyper <- read_csv_file(mock_file)
          if (is.null(new_inctyper) || nrow(new_inctyper) == 0) {
            values$df_inctyper <- data.frame(NAME = character(0), MATCH_ID = character(0), stringsAsFactors = FALSE)
            message("No PlasmidFinder data available - using empty placeholder")
          } else {
            values$df_inctyper <- new_inctyper
          }
        } else {
          values[[file_type]] <- read_csv_file(mock_file)
        }
      }
      # reprocess metadata (AMR status + QC filter) unconditionally, whether or not this batch contained metadata - keeps upload order irrelevant.
      if (!is.null(values$raw_df_metadata)) {
        df_meta <- values$raw_df_metadata
        if (metadata_arrived_this_batch) {
          isolate_count <- nrow(df_meta)
          showNotification(
            paste0("Isolate metadata uploaded successfully! ", isolate_count, " isolates detected from metadata."),
            type = "message",
            duration = 10
          )
        }
        # the reverse of the QC filter below: add a row for any analysed isolate the metadata file has no row for, so every part of a report counts the same
        # isolates. Done before the AMR calculation so those isolates get a resistance score like any other.
        added_result <- add_missing_analysed_isolates(
          df_meta,
          analysis_files = list(
            values$df_typing,
            values$df_stats,
            values$amr,
            values$vir,
            values$amr_genes,
            values$snp_data
          )
        )
        df_meta <- added_result$metadata
        # only notify when the added set actually changes (same reasoning as the QC filter notification).
        previously_added <- values$metadata_missing_isolates
        if (is.null(previously_added)) previously_added <- character(0)
        if (!setequal(added_result$added, previously_added)) {
          if (added_result$n_added > 0) {
            showNotification(
              paste0(
                added_result$n_added,
                " isolate(s) in your Pathogenwatch analysis files have no row in your metadata file. ",
                "They are still included in the report, but with no collection date or location. ",
                "Missing: ", paste(added_result$added, collapse = ", ")
              ),
              type  = "warning",
              duration = 15
            )
          }
          values$metadata_missing_isolates <- added_result$added
        }
        # calculate AMR resistance from genotype data only. Any phenotype column stays untouched in df_meta for the concordance check in the reports.
        if (!is.null(values$amr)) {
          message("Calculating predicted AMR resistance from genotype data")
          df_meta <- calculate_amr_risk_from_profile(values$amr, df_meta)
          df_meta <- standardise_amr_risk_column(df_meta)
          if (!is.null(df_meta)) {
            df_meta$AMR_RESISTANCE_SOURCE <- "PREDICTED"
          }
        } else {
          message("No AMR genotype data (Antibiotics.csv) uploaded yet - marking AMR resistance as not available")
          df_meta$AMR_RESISTANCE_SCORE <- NA_real_
          df_meta$AMR_RESISTANCE_LABEL <- "No Frontline AMR Score available (no AMR genotype data)"
          df_meta$AMR_RESISTANCE_SOURCE <- "NOT_AVAILABLE"
        }
      # QC filter: drop isolates absent from every analysis file uploaded so far. Recomputed fresh from the raw metadata each time (not re-filtered on top of a previous result), so an
       # incomplete analysis-file set at an earlier step never permanently drops an isolate.
        filter_result <- filter_metadata_to_analysed_isolates(
          df_meta,
          analysis_files = list(
            values$df_typing,
            values$df_stats,
            values$amr,
            values$vir,
            values$amr_genes,
            values$snp_data
          )
        )
        df_meta <- filter_result$metadata
        # only notify when the excluded set actually changes, so re-uploading unrelated files later doesnt keep reshowing the same warning.
        previously_excluded <- values$qc_excluded_isolates
        if (is.null(previously_excluded)) previously_excluded <- character(0)
        if (!setequal(filter_result$removed, previously_excluded)) {
          if (filter_result$n_removed > 0) {
            showNotification(
              paste0(
                filter_result$n_removed,
                " isolate(s) in your metadata file were not found in any Pathogenwatch ",
                "analysis output and have been excluded from the report. This is usually ",
                "because Pathogenwatch excluded them during QC (e.g. >1500 contigs). ",
                "Excluded: ", paste(filter_result$removed, collapse = ", ")
              ),
              type  = "warning",
              duration = 15
            )
          }
          values$qc_excluded_isolates <- filter_result$removed
        }
        values$df_metadata <- df_meta
      }
      # show success notification w/ summary.
      matched_count <- length(classified$matched)
      unmatched_count <- length(classified$unmatched)
      success_msg <- paste0(
        "Successfully processed ", matched_count, " file", if (matched_count != 1) "s" else "", "! ",
        if (unmatched_count > 0) {
          unmatched_names <- sapply(classified$unmatched, function(u) u$filename)
          paste0(
            unmatched_count, " file", if (unmatched_count != 1) "s" else "",
            " couldn't be automatically classified (", paste(unmatched_names, collapse = ", "),
            ") - try dropping ", if (unmatched_count == 1) "it" else "them",
            " into the box above on ", if (unmatched_count == 1) "its own." else "their own, one at a time."
          )
        } else {
          "All files were successfully classified!"
        }
      )
      removeNotification("processing")
      showNotification(success_msg, type = "message", duration = 8)
    }, error = function(e) {
      removeNotification("processing")
      showNotification("Error processing multi-file upload. Please check your files and try again.", type = "error")
      message("Multi-file upload error: ", e$message)
    })
  })
  # live checklist of which expected files have been picked up so far.
  output$dropzone_status <- renderUI({
    file_slots <- list(
      "df_metadata"   = "Private Isolate Metadata",
      "tree_metadata" = "Contextual Metadata (Metadata.csv)",
      "df_stats"      = "Assembly Stats",
      "df_typing"     = "Isolate Typing",
      "df_mlst"       = "MLST",
      "vir"           = "Virulence",
      "amr"           = "AMR Profile (Antibiotics)",
      "amr_genes"     = "AMR Genes",
      "snp_data"      = "AMR Variants",
      "df_inctyper"   = "PlasmidFinder",
      "score_matrix"  = "Score Matrix",
      "snp_matrix"    = "Difference Matrix",
      "tree"          = "Phylogenetic Tree"
    )
    items <- lapply(names(file_slots), function(slot) {
      got <- !is.null(values[[slot]])
      tags$li(
        style = paste0("color: ", if (got) "#155724" else "#721c24", ";"),
        if (got) "✅ " else "⬜ ",
        file_slots[[slot]]
      )
    })
    unmatched <- values$multi_upload_classified$unmatched
    unmatched_note <- if (!is.null(unmatched) && length(unmatched) > 0) {
      unmatched_names <- sapply(unmatched, function(u) u$filename)
      div(class = "file-unmatched",
          strong("Needs attention: "), paste(unmatched_names, collapse = ", "),
          " - try dropping ", if (length(unmatched_names) == 1) "this file" else "these files",
          " into the box above on ", if (length(unmatched_names) == 1) "its own." else "their own, one at a time."
      )
    } else {
      NULL
    }
    tagList(
      tags$ul(style = "list-style: none; padding-left: 0; margin-top: 10px;", items),
      unmatched_note
    )
  })
  # file preview table.
  output$file_preview_table <- renderDT({
    req(input$preview_file)
    preview_data <- values[[input$preview_file]]
    req(preview_data)
    datatable(preview_data,
              options = list(
                pageLength = 10,
                scrollX = TRUE,
                scrollY = "400px",
                dom = 'ftip'
              ),
              rownames = FALSE)
  })
    # isolate table.
  output$isolateTable <- renderDT({
    req(filtered_data())
    datatable(filtered_data(), options = list(
      pageLength = 10,
      scrollX = TRUE,
      autoWidth = TRUE
    ))
  })
  # report preview.
  output$report_preview <- renderUI({
    req(input$report_type)
    HTML(getReportPreviewHTML(input$report_type))
  })
  # helper function for preview function.
  getReportPreviewHTML <- function(report_type) {
    if(report_type == "level3") {
      return("<div style='border-left: 4px solid #036A99; padding: 15px; background-color: #f8f9fa;'>
         <h4 style='color: #036A99; margin-top: 0;'>🏛️ LEVEL 3 REPORT</h4>
         <h5 style='color: #036A99; margin-top: 15px;'>📋 Report Sections:</h5>
         <ul style='margin-bottom: 15px;'>
           <li><strong>Key Findings:</strong> Isolate counts, locations, and analysis methodology overview</li>
           <li><strong>Confidence Assessment:</strong> Reliability of genomic data (Low/Medium/High)</li>
           <li><strong>Virulence Profile:</strong> Cholera toxin (ctxA/ctxB) gene presence and completeness</li>
           <li><strong>Typing:</strong> Sequence type (ST) and serogroup breakdown</li>
           <li><strong>Drug Resistance Assessment:</strong> Treatment implications based on genomic data</li>
           <li><strong>Plasmid Detection:</strong> Mobile genetic element type and co-occurrence</li>
           <li><strong>Genetic Diversity Analysis:</strong> SNP-based distance and clustering assessment</li>
           <li><strong>Optional Background:</strong> Provides the user with an opportunity to personalise their introduction</li>
           <li><strong>Geographic Distribution:</strong> Maps showing sample locations</li>
           <li><strong>Public Health Implications:</strong> What the genomic findings may be suggestive of based on the GTFCC definition for cholera</li>
           <li><strong>Optional Interpretations & Conclusions:</strong> Provides the user with an opportunity to add their own conclusions</li>
           <li><strong>Supplementary Details:</strong> Drug resistance status criteria, data quality assessment, methodology, and references</li>
         </ul>
         </div>")
    } else if(report_type == "executive") {
      return("<div style='border-left: 4px solid #036A99; padding: 15px; background-color: #f8f9fa;'>
         <h4 style='color: #036A99; margin-top: 0;'>🏛 EXECUTIVE SUMMARY REPORT</h4>
         <h5 style='color: #036A99; margin-top: 15px;'>📋 Report Features:</h5>
         <ul style='margin-bottom: 15px;'>
           <li><strong>One-Page Format:</strong> Ultra-concise PDF designed for rapid review</li>
           <li><strong>GTFCC Alert Banner:</strong> Colour-coded verdict flagging whether isolates of epidemic/pandemic potential were detected</li>
           <li><strong>Sample & Quality Overview:</strong> Total isolates, locations, collection dates, and a data quality pass/fail assessment</li>
           <li><strong>GTFCC Case Definition:</strong> Whether isolates meet the cholera case definition (toxigenic O1/O139, ctxAB genes, 7PET lineage)</li>
           <li><strong>AMR & Plasmid Summary:</strong> Frontline drug resistance findings, including mobile genetic elements capable of transmitting resistance</li>
           <li><strong>Genetic Relationships:</strong> SNP-based genetic diversity summary among isolates meeting quality thresholds</li>
           <li><strong>Optional Additional Observations:</strong> Space for a brief closest-relative or follow-up note (about 250 characters, to keep the report to one page)</li>
         </ul>
         <p style='color: #666; font-style: italic;'>Perfect for briefing senior officials or rapid response situations.</p>
         </div>")
    } else if(report_type == "level2") {
      return("<div style='border-left: 4px solid #036A99; padding: 15px; background-color: #f8f9fa;'>
         <h4 style='color: #036A99; margin-top: 0;'>🔬 LEVEL 2 REPORT</h4>
         <h5 style='color: #036A99; margin-top: 15px;'>📋 Report Sections:</h5>
         <ul style='margin-bottom: 15px;'>
           <li><strong>Executive Summary:</strong> Introduction and the GTFCC cholera case definition</li>
           <li><strong>Summary of Key Genomic Findings:</strong> Auto-generated narrative on lineage, AMR, and virulence, plus a downloadable Integrated Genomic Summary Table</li>
           <li><strong>Sample Metadata:</strong> Collapsible table of isolate-level metadata</li>
           <li><strong>Data Quality Summary:</strong> Assembly QC plots against colour-coded quality thresholds</li>
           <li><strong>Isolate Characterisation:</strong> MLST, serogroup, plasmid (Inc types), and 7PET lineage/GTFCC assessment</li>
           <li><strong>Virulence & AMR Overview:</strong> Virulence gene heatmap and predicted AMR profile heatmap with phenotype/genotype concordance</li>
           <li><strong>Contextual Phylogenetic Tree:</strong> Tree of closest relatives with a 7PET-specific SNP distance matrix</li>
           <li><strong>Geographic Distribution & Genetic Relatedness:</strong> Interactive map showing isolate locations and pairwise SNP relatedness</li>
           <li><strong>GTFCC Assessment:</strong> Public health implications based on the GTFCC cholera case definition</li>
           <li><strong>Appendix:</strong> Methodological references and citations</li>
         </ul>
         </div>")
    } else {
      return("<div style='border-left: 4px solid #036A99; padding: 15px; background-color: #f8f9fa;'>
         <h4 style='color: #036A99; margin-top: 0;'>🔬 LEVEL 1 REPORT</h4>
         <h5 style='color: #036A99; margin-top: 15px;'>📋 Report Sections:</h5>
         <ul style='margin-bottom: 15px;'>
           <li><strong>Executive Summary:</strong> High-level overview of key genomic findings</li>
           <li><strong>Interactive Sample Timeline:</strong> Collection dates plotted with AMR status colouring</li>
           <li><strong>Comprehensive Genomic Summary:</strong> Integrated data table combining metadata, typing, AMR, virulence, and assembly statistics for every isolate</li>
           <li><strong>Complete Sample Metadata:</strong> Full isolate-level metadata table</li>
           <li><strong>Assembly Statistics:</strong> Genome quality metrics for every isolate</li>
           <li><strong>Typing & Plasmid Detection:</strong> Lineage, serogroup, MLST profile, and PlasmidFinder Inc type results</li>
           <li><strong>Virulence Factor Analysis:</strong> Complete virulence gene presence/absence heatmap</li>
           <li><strong>AMR Profile, Concordance & Genes:</strong> Predicted resistance heatmap, AMR SNPs, AMR genes, and phenotype-genotype concordance (when phenotype data is available)</li>
           <li><strong>Contextual Phylogenetic Tree:</strong> Closest relatives and evolutionary placement</li>
           <li><strong>Geographic Distribution & Genetic Relatedness:</strong> Interactive maps and SNP-based relationships</li>
           <li><strong>Appendix:</strong> Methods and reference list</li>
         </ul>
         </div>")
    }
  }
  # dynamic header for PDF report config.
  output$pdf_report_config_header <- renderUI({
    if (input$report_type == "level3") {
      h4("Level 3 Report Configuration")
    } else if (input$report_type == "executive") {
      h4("Executive Summary Report Configuration")
    } else {
      h4("PDF Report Configuration")
    }
  })
  # handle image upload.
  observeEvent(input$report_header_image, {
    req(input$report_header_image)
    tryCatch({
      filename <- input$report_header_image$name
      if (is.null(filename) || filename == "" || is.na(filename)) {
        return()
      }
      file_ext <- tolower(tools::file_ext(filename))
      if (!file_ext %in% c("png", "jpg", "jpeg")) {
        showNotification("Please upload a PNG or JPEG image file.", 
                         type = "error", duration = 5)
        return()
      }
      magic <- readBin(input$report_header_image$datapath, "raw", 4)
      is_png <- identical(magic, as.raw(c(0x89, 0x50, 0x4e, 0x47)))
      is_jpeg <- identical(magic[1:3], as.raw(c(0xff, 0xd8, 0xff)))
      if (!(if (file_ext == "png") is_png else is_jpeg)) {
        showNotification("Please upload a PNG or JPEG image file.", 
                         type = "error", duration = 5)
        return()
      }
      # validate file size (limit to 5MB!!).
      if (input$report_header_image$size > 5 * 1024 * 1024) {
        showNotification("Image file too large. Please upload an image smaller than 5MB.", 
                         type = "error", duration = 5)
        return()
      }
      values$uploaded_image_path <- input$report_header_image$datapath
      values$uploaded_image_name <- input$report_header_image$name
      showNotification("Image uploaded successfully!", type = "message", duration = 3)
    }, error = function(e) {
      message("Error in image upload: ", e$message)
    })
  })
  # handle image removal.
  observeEvent(input$remove_image, {
    values$uploaded_image_path <- NULL
    values$uploaded_image_name <- NULL
    shinyjs::reset("report_header_image")
    showNotification("Image removed.", type = "message", duration = 2)
  })
  # output for conditional image preview display.
  output$image_uploaded <- reactive({
    !is.null(values$uploaded_image_path)
  })
  outputOptions(output, "image_uploaded", suspendWhenHidden = FALSE)
    output$image_preview <- renderImage({
    req(values$uploaded_image_path)
    list(
      src = values$uploaded_image_path,
      alt = "Uploaded header image",
      style = "max-width: 200px; max-height: 150px; border: 1px solid #ddd; border-radius: 4px;"
    )
  }, deleteFile = FALSE)
  # selected report display.
  output$selected_report_display <- renderUI({
    if (is.null(input$report_type) || input$report_type == "") {
      div(class = "audience-info",
          p("⚠️ No report type selected. Please go to the 'Report Type' tab first.")
      )
    } else {
      report_name <- switch(input$report_type,
                            "level3" = "🏛 Level 3 Report",
                            "level2" = "🔬 Level 2 Report", 
                            "level1" = "🔬 Level 1 Report",
                            "executive" = "🏛 Executive Summary Report")
      div(style = "background-color: #e7f3ff; border: 1px solid #b3d9ff; border-radius: 5px; padding: 15px; margin-bottom: 15px;",
          h4(report_name, style = "margin-top: 0; color: #036A99;"),
          if(input$report_type == "level3" || input$report_type == "executive") "Professional PDF Document" else "Interactive HTML Document")
    }
  })
  # continue button on the upload tab - moves the user on to select their report type.
  observeEvent(input$continue_to_report, {
    updateTabItems(session, "tabs", "report")
  })
  # CONFIRM REPORT TYPE.
  observeEvent(input$confirm_report, {
    req(input$report_type)
    # check if all required files for the selected report type are present:
    required_files_check <- check_required_files(values, input$report_type)
    if (required_files_check$complete) {
      values$report_type <- input$report_type
      updateTabItems(session, "tabs", "generate")
      showNotification(paste("Report type set to", input$report_type), type = "message")
    } else {
      showNotification(paste(
        "Missing files required for", input$report_type, "report:",
        paste(gsub("_", " ", required_files_check$missing), collapse = ", ")
      ), type = "error", duration = 10)
    }
  })
  # store report details.
  observeEvent(input$generate_report, {
    values$report_title <- input$report_title
    values$report_date <- input$report_date
  })
  # observe when report type is changed & set format accordingly.
  observeEvent(input$report_type, {
    values$report_generated <- FALSE
    values$report_file <- NULL
    if(input$report_type == "level3" || input$report_type == "executive") {
      report_name <- if(input$report_type == "level3") "Level 3" else "Executive summary"
      showNotification(paste(report_name, "reports are generated as PDF documents"), 
                       type = "message", duration = 3)
    }
  })
  # show missing dependencies.
  output$missing_dependencies <- renderUI({
    req(input$report_type)
    file_check <- check_required_files(values, input$report_type)
    if (!file_check$complete) {
      div(
        class = "alert alert-warning",
        tags$b("Missing required data:"),
        tags$ul(
          lapply(gsub("_", " ", file_check$missing), function(x) tags$li(x))
        ),
        "Please ensure all required files are uploaded and validated."
      )
    }
  })
  # copy resources/images to output function:
  copy_resources_to_output <- function(output_file) {
    output_dir <- dirname(output_file)
    # create Images subdirectory.
    images_dir <- file.path(output_dir, "Images")
    if (!dir.exists(images_dir)) {
      dir.create(images_dir, recursive = TRUE)
    }
    # create www subdirectory in output directory.
    www_dir <- file.path(output_dir, "www")
    if (!dir.exists(www_dir)) {
      dir.create(www_dir, recursive = TRUE)
    }
    # copy CSS (needed for HTML reports).
    if (file.exists("style.css")) {
      file.copy("style.css", file.path(output_dir, "style.css"), overwrite = TRUE)
    }
    # copy all images from www directory (including logos for HTML reports).
    if (dir.exists("www")) {
      img_files <- list.files("www", pattern = "\\.(png|jpg|jpeg|gif)$", 
                              full.names = TRUE, ignore.case = TRUE)
      for (img in img_files) {
        # copy all images to both directories.
        file.copy(img, file.path(images_dir, basename(img)), overwrite = TRUE)
        file.copy(img, file.path(www_dir, basename(img)), overwrite = TRUE)
      }
    }
    # copy directly from Images directory if it exists (including all logos).
    if (dir.exists("Images")) {
      existing_img_files <- list.files("Images", pattern = "\\.(png|jpg|jpeg|gif)$", 
                                       full.names = TRUE, ignore.case = TRUE)
      for (img in existing_img_files) {
        # copy all images.
        file.copy(img, file.path(images_dir, basename(img)), overwrite = TRUE)
        file.copy(img, file.path(www_dir, basename(img)), overwrite = TRUE)
      }
    }
    # copy header.tex (NB for LaTeX/PDF reports!). 
    if (file.exists(HEADER_TEX)) {
      file.copy(HEADER_TEX, file.path(output_dir, "header.tex"), overwrite = TRUE)
    } else {
      minimal_header <- c("% Minimal header.tex for reports", "\\usepackage{graphicx}", "\\usepackage{textpos}", "\\usepackage{xcolor}", "\\definecolor{cholerablue}{HTML}{036A99}", "\\definecolor{cholerapurple}{HTML}{71319D}"
      )
      writeLines(minimal_header, file.path(output_dir, "header.tex"))
    }
    return(output_dir)
  }
  # generate report.
  observeEvent(input$generate_report, {
    req(input$report_type)
    values$error_message <- NULL
    progress_id <- showNotification("Preparing report...", duration = NULL, type = "message")
    on.exit(removeNotification(progress_id), add = TRUE)
    file_check <- check_required_files(values, input$report_type)
    if (!file_check$complete) {
      values$error_message <- paste(
        "Missing required files for", input$report_type, "report:",
        paste(gsub("_", " ", file_check$missing), collapse = ", ")
      )
      output$generate_status <- renderText(values$error_message)
      showNotification(values$error_message, type = "error", duration = 10)
      shinyjs::enable("generate_report")
      updateActionButton(session, "generate_report", label = "Generate Report")
      return()
    }
    # get template file path.
    template_name <- switch(input$report_type, 
                            "level3" = "level_3_report.Rmd",
                            "level2" = "level_2_report.Rmd", 
                            "level1" = "level_1_report.Rmd",
                            "executive" = "executive_summary_report.Rmd")
    template_file <- get_template_path(template_name)
    if (is.null(template_file) || !file.exists(template_file)) {
      message("Template file not found. Searched in multiple locations including: ",
              file.path(getwd(), "report_templates", template_name))
      error_msg <- paste("Report template not found:", template_name)
      values$error_message <- error_msg
      output$generate_status <- renderText(error_msg)
      showNotification(error_msg, type = "error", duration = 10)
      shinyjs::enable("generate_report")
      updateActionButton(session, "generate_report", label = "Generate Report")
      return()
    }
    # create output file.
    output_format <- if(input$report_type == "level3" || input$report_type == "executive") {
      "pdf"
    } else {
      if (!is.null(input$download_format) && input$download_format %in% c("html", "pdf")) {
        input$download_format
      } else {
        "html" 
      }
    }
    # clear out this session's previous report (and its copied resources) before rendering the next one.
    unlink(list.files(session_dir, full.names = TRUE, all.files = TRUE, no.. = TRUE), recursive = TRUE)
    output_file <- tempfile("report_", tmpdir = session_dir, fileext = paste0(".", output_format))
    # define report params:
    params <- list(
      report_title = input$report_title,
      report_date = input$report_date,
      metadata = values$df_metadata,
      tree_data = values$tree,
      tree_metadata = values$tree_metadata,
      sample_data = list(
        value = list(
          typing = values$df_typing,
          amr = values$amr,
          vir = values$vir,
          snp_matrix = values$snp_matrix,
          df_stats = values$df_stats,
          df_mlst = values$df_mlst,
          score_matrix = values$score_matrix,
          amr_genes = values$amr_genes,
          snp_data = values$snp_data,
          df_inctyper = values$df_inctyper
        )
      )
    )
    # add level 3 and executive report specific parameters.
    if (input$report_type == "level3" || input$report_type == "executive") {
      params$country_name <- input$country_name
      params$organisation_name <- input$organisation_name
      params$advisor_name <- input$advisor_name
      # executive summary specific parameters.
      if (input$report_type == "executive") {
        params$include_genomic_epi_background <- input$include_genomic_epi_background
        params$additional_observations <- input$exec_additional_observations
      }
      # level 3 report custom sections parameters.
      if (input$report_type == "level3") {
        params$add_background_section <- input$add_background_section
        params$background_title <- input$background_title
        params$background_content <- input$background_content
        params$add_conclusions_section <- input$add_conclusions_section
        params$conclusions_title <- input$conclusions_title
        params$conclusions_content <- input$conclusions_content
      }
    }
    # TRYCATCH.
    tryCatch({
      showNotification("Copying resources for report generation...", duration = NULL, type = "message", id = "copy_resources")
      output_dir <- dirname(output_file)
      # copy utils.R for report rendering.
      if (file.exists("utils.R")) {
        file.copy("utils.R", file.path(output_dir, "utils.R"), overwrite = TRUE)
      }
      if (input$report_type == "level3" || input$report_type == "executive") {
        # copy LaTeX header file (master copy is in report_templates/ - see HEADER_TEX).
        if (file.exists(HEADER_TEX)) {
          file.copy(HEADER_TEX, file.path(output_dir, "header.tex"), overwrite = TRUE)
        } else {
          showNotification("Warning: header.tex file not found. 
                     This may affect report formatting.", 
                           type = "warning", duration = 5)
        }
        # create images directory for logo (if it doesn't already exist).
        images_dir <- file.path(output_dir, "Images")
        if (!dir.exists(images_dir)) {
          dir.create(images_dir, recursive = TRUE)
        }
        # copy ONLY the vibriowatch logo.
        vibriowatch_logo_path <- file.path("www", "vibriowatch_logo.png")
        if (file.exists(vibriowatch_logo_path)) {
          file.copy(vibriowatch_logo_path, file.path(images_dir, "vibriowatch_logo.png"), overwrite = TRUE)
          message("Copied vibriowatch logo to Images directory")
        } else {
          showNotification("Warning: vibriowatch_logo.png not found in www directory. 
                     The report may have a missing logo.",
                           type = "warning", duration = 5)
        }
        # handle custom header image upload.
        if (!is.null(values$uploaded_image_path) && file.exists(values$uploaded_image_path)) {
          custom_image_name <- paste0("custom_header_image.", tools::file_ext(values$uploaded_image_name))
          custom_image_dest <- file.path(output_dir, custom_image_name)
          file.copy(values$uploaded_image_path, custom_image_dest, overwrite = TRUE)
          file.copy(values$uploaded_image_path, 
                    file.path(images_dir, custom_image_name), 
                    overwrite = TRUE)
          message("Copied custom header image to: ", custom_image_dest)
          # NB!!!: Store the ABSOLUTE PATH for the R Markdown template.
          params$custom_header_image <- custom_image_dest
          params$custom_header_image_name <- custom_image_name
        } else {
          params$custom_header_image <- NULL
          params$custom_header_image_name <- NULL
        }
      }
      removeNotification("copy_resources")
      showNotification("Rendering report...", duration = NULL, type = "message", id = "rendering")
      # create a new env for rendering.
      render_env <- new.env(parent = globalenv())
      # lets a template put its own scratch files (e.g. Level 3 map tiles) in this session's folder rather than the shared tempdir().
      render_env$vibreport_scratch_dir <- session_dir
      # determine output format based on report type only.
      if(input$report_type == "level3") {
        # level 3 report ALWAYS uses PDF with lualatex.
        output_format <- "pdf_document"
        latex_engine <- "lualatex"
      } else {
        # level 1 and level 2 reports ALWAYS use HTML.
        output_format <- "html_document"
        latex_engine <- NULL  # LaTeX not needed for HTML.
      }
      # SMART LATEX CHECK: for PDF reports, verify LaTeX is actually available before attempting to render. TinyTeX should have been installed at Docker build time - we deliberately dont try to install anything here because that would need outbound internet access, which wont be available in a container at runtime.
      if (input$report_type == "level3" || input$report_type == "executive") {
        showNotification("Checking LaTeX setup...", duration = NULL, type = "message", id = "check_latex")
        lualatex_on_path <- nchar(Sys.which("lualatex")) > 0
        tinytex_present  <- tinytex::is_tinytex()
        if (!lualatex_on_path && !tinytex_present) {
          removeNotification("check_latex")
          showNotification(
            "LaTeX (lualatex) not found. PDF reports require LaTeX to be present in the Docker image. Please rebuild the image.",
            type = "error",
            duration = 15
          )
          stop("LaTeX not available - cannot render PDF report.")
        }
        # Log which LaTeX installation were using so its visible in the server logs.
        if (tinytex_present) {
          message("Using TinyTeX installation at: ", tinytex::tinytex_root())
        } else {
          message("TinyTeX not detected - using system lualatex at: ", Sys.which("lualatex"))
        }
        showNotification("LaTeX ready.", type = "message", duration = 2)
        removeNotification("check_latex")
      }
      # make sure all resources are properly copied to the output dir.
      output_dir <- copy_resources_to_output(output_file)
      # render a copy of the template from this session's folder, where its resources (utils.R, header.tex, style.css, Images/, www/) have just been copied. render() works - and LuaLaTeX writes its .log/.aux - in the input file's own folder, and the app directory is read-only to the run user in the Docker image.
      render_input <- file.path(output_dir, basename(template_file))
      if (!file.copy(template_file, render_input, overwrite = TRUE)) {
        stop("Could not copy report template to the session folder: ", render_input)
      }
      showNotification("Resources copied successfully", type = "message")
      loose_before <- list.files(tempdir(), pattern = "^file[0-9a-f]+$")
      # every session shares this R process's global environment, so anything a template leaves there could be seen by the next user's report - remove it.
      globals_before <- ls(globalenv(), all.names = TRUE)
      remove_loose_render_files <- function() {
        loose_new <- file.path(tempdir(), setdiff(list.files(tempdir(), pattern = "^file[0-9a-f]+$"), loose_before))
        unlink(loose_new[!dir.exists(loose_new)])
        rm(list = setdiff(ls(globalenv(), all.names = TRUE), globals_before), envir = globalenv())
        # empty render_env too --> then gc() so R frees memory.
        rm(list = ls(render_env, all.names = TRUE), envir = render_env)
        gc()
      }
      # render call based on the report type.
      tryCatch({
      if(input$report_type == "level3" || input$report_type == "executive") {
        # for level 3 and executive reports with LuaLaTeX:
        rmarkdown::render(
          input = render_input,
          output_file = output_file,
          output_format = "pdf_document",
          params = params,
          envir = render_env,
          intermediates_dir = session_dir,
          quiet = FALSE
        )
      } else {
        # for level 2 and level 1 reports - ALWAYS use HTML:
        rmarkdown::render(
          input = render_input,
          output_file = output_file,
          output_format = "html_document", 
          params = params,
          envir = render_env,
          intermediates_dir = session_dir,
          quiet = FALSE
        )
      }
      }, finally = remove_loose_render_files())
      removeNotification("rendering")
      values$report_file <- output_file
      # for level 3 and executive reports, confirm the PDF is where render() was told to put it. (This used to fall back to the newest PDF anywhere in
      # tempdir(), which is shared by every session in this R process - i.e. potentially another user's report.)
      if(input$report_type == "level3" || input$report_type == "executive") {
        if(file.exists(values$report_file) && tools::file_ext(values$report_file) == "pdf") {
          message("PDF report file confirmed at: ", values$report_file)
        } else {
          warning("Could not confirm PDF report file at: ", values$report_file)
        }
      }
      values$report_generated <- TRUE
      values$error_message <- NULL
      output$generate_status <- renderText({
        if(file.exists(values$report_file)) {
          "Report generated successfully! You can now download it below."
        } else {
          "Report generation appears to have completed, but the output file cannot be located."
        }
      })
      showNotification("Report generated successfully!", type = "message")
      # update the final_preview output.
      output$final_preview <- renderUI({
        req(values$report_generated)
        req(values$report_file)
        if (input$report_type == "level3") {
          tags$div(
            class = "alert alert-success",
            tags$h4("PDF Report Generated Successfully!"),
            tags$p("Your level 3 report is ready. You can download it here:"),
            tags$div(
              style = "margin: 15px 0;",
              fluidRow(
                column(6, downloadButton("download_pdf_report", "Download PDF Report", class = "btn-primary"))
              )
            ),
            tags$p("Note: The PDF version is formatted for printing and sharing with public health decision makers.")
          )
        } else if (input$report_type == "executive") {
          tags$div(
            class = "alert alert-success",
            tags$h4("PDF Report Generated Successfully!"),
            tags$p("Your executive summary report is ready. You can download it here:"),
            tags$div(
              style = "margin: 15px 0;",
              fluidRow(
                column(6, downloadButton("download_pdf_report", "Download PDF Report", class = "btn-primary"))
              )
            ),
            tags$p("Note: This one-page PDF is designed for rapid briefing of senior officials.")
          )
        } else if (file.exists(values$report_file)) {
          # for level 1 & level 2 reports (HTML!!!).
          tags$div(
            class = "alert alert-success",
            tags$h4("HTML Report Generated Successfully!"),
            tags$p("Your HTML report is ready. You can download it here:"),
            tags$div(
              style = "margin: 15px 0;",
              downloadButton("download_report", "Download Report", class = "btn-primary")
            )
          )
        } else {
          tags$div(
            class = "alert alert-warning",
            tags$h4("Report Not Found"),
            tags$p("The report file was not found or has not been generated yet."),
            tags$p("Please click 'Generate Report' to create your report.")
          )
        }
      })
    }, error = function(e) {
      message("Error generating report: ", e$message, "\n",
              "Template file: ", template_file, "\n",
              "Parameters provided: ", paste(names(params), collapse = ", "))
      error_msg <- paste("Error generating report:", gsub("(?<![\\w:/.])(/[^/\\s'\"]+)+/", "", e$message, perl = TRUE))
      values$error_message <- error_msg
      output$generate_status <- renderText(error_msg)
      showNotification(error_msg, type = "error", duration = 10)
      if (input$report_type == "level3" && grepl("LaTeX|xelatex|tinytex", e$message, ignore.case = TRUE)) {
        showNotification(
          "LaTeX compilation error. Make sure tinytex is installed: install.packages('tinytex'); tinytex::install_tinytex()",
          type = "warning",
          duration = 15
        )
      }
    })
  # reenable generate button:
    shinyjs::enable("generate_report")
    updateActionButton(session, "generate_report", label = "Generate Report")
  })
  # download handler for the report.
  output$download_report <- downloadHandler(
    filename = function() {
      "cholera_genomic_report.html"
    },
    content = function(file) {
      id <- showNotification("Preparing download...", duration = NULL, type = "message")
      on.exit(removeNotification(id), add = TRUE)
      if (!is.null(values$report_file) && file.exists(values$report_file)) {
        file.copy(values$report_file, file, overwrite = TRUE)
        showNotification("Report ready for download!", type = "message", duration = 3)
      } else {
        showNotification("Error: Report file not found. Please generate the report first.", 
                         type = "error", duration = 5)
      }
    },
    contentType = "text/html"
  )
  # download handler for PDF.
  output$download_pdf_report <- downloadHandler(
    filename = function() {
      "cholera_genomic_report.pdf"
    },
    content = function(file) {
      id <- showNotification("Preparing PDF report...", duration = NULL, type = "message")
      on.exit(removeNotification(id), add = TRUE)
      # serve this session's own report only - never search tempdir(), which every session in this R process shares.
      if (!is.null(values$report_file) && file.exists(values$report_file) && tools::file_ext(values$report_file) == "pdf") {
        file.copy(values$report_file, file, overwrite = TRUE)
        showNotification("PDF report ready!", type = "message", duration = 3)
      } else {
        tempReport <- file.path(session_dir, "pdf_not_found.Rmd")
        writeLines(
          c("---",
            "title: \"PDF Report Not Found\"",
            "output: pdf_document",
            "---",
            "",
            "## PDF Report Not Found",
            "",
            "Please generate the level 3 report again. The PDF file could not be located."),
          tempReport
        )
        # render to PDF.
        rmarkdown::render(
          tempReport,
          output_file = file,
          quiet = TRUE
        )
        showNotification("Error: Could not find PDF report", type = "error", duration = 5)
      }
    },
    contentType = "application/pdf"
  )
}


#########################
#### END OF SERVER.R ####
#########################
