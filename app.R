#######################################################################
###                                                                 ###
### VibReport - Genomic Report Card Generator - R Shiny Application ###
###                                                                 ###
#######################################################################
#
# this application is hosted on Wellcome Sanger Institute servers and can be run by copying and pasting this link into your browser: LINK.
#
# the other way in which this application can be run is via Docker. Users can pull the Docker image and run VibReport on a local host. Instructions on how to do this are in the GitHub README.
# 
# Lastly, if you would prefer to run this app in the RStudio IDE, you will need to install all of the packages listed below and in each of the other files in the app directory. 
# you could do this manually, however this takes quite a lot of time and patience - system-level dependencies also need to be installed which can make this process taxing.
# the easiest way to do this is to run the two install scripts in the VibReport GitHub repository - install_system_dependencies.sh and then install_R_dependencies.R.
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


# defining my theme for dashboard colour system.
my_theme <- create_theme(
  adminlte_color(
    light_blue = "#036A99"
  )
)

##############################
###       DEFINE UI        ###
##############################
ui <- dashboardPage(
  dashboardHeader(
    title = "VibReport",
    tags$li(
      class = "dropdown",
      tags$a(
        href = NULL,
        tags$img(
          src = "vibriowatch_logo.png", 
          height = "51px",
          style = "margin: -17px -15px -15px 0;"
        )  
      ),
      class = "pull-right"
    )
  ),
  dashboardSidebar(
    sidebarMenu(
      id = "tabs", 
      menuItem(div(tags$img(src = "VibReport_logo.png", width="200px"),""), tabName = "dashboard"),
      menuItem(" Upload & Preview Files", tabName = "upload", icon = icon("upload")),
      menuItem(" Tabular Summary", tabName = "tabular_summary", icon = icon("table")),
      menuItem(" Report Type", tabName = "report", icon = icon("file-alt")),
      menuItem(" Generate Report", tabName = "generate", icon = icon("chart-bar")),
      selected = "upload" 
    )
  ),
  dashboardBody(
    useShinyjs(),
    use_theme(my_theme),
    tags$head(
      tags$style(HTML("
        .welcome-banner {
          background: linear-gradient(135deg, #036A99 0%, #71319D 100%);
          color: white;
          padding: 20px;
          margin: -15px -15px 15px -15px;
          border-radius: 0 0 8px 8px;
        }
        .welcome-banner h3 {
          margin-top: 0;
          font-weight: bold;
        }
        .audience-info {
          background-color: #e7f3ff;
          border: 1px solid #b3d9ff;
          border-radius: 5px;
          padding: 15px;
          margin: 10px 0;
        }
        .report-audience {
          background-color: #f8f9fa;
          border-left: 4px solid #036A99;
          padding: 15px;
          margin: 10px 0;
        }
        .upload-box {
          background-color: #F3E8FF !important; /* light purple */
          border-left: 5px solid #71319D;       /* dark purple accent border */
          box-shadow: 0 2px 6px rgba(90, 42, 131, 0.2);
        }
        .upload-box > .box-header {
          background-color: #036A99 !important; /* dark purple header */
          color: white !important;
          font-weight: bold;
          border-bottom: 1px solid #71319D;
        }
        .upload-box input[type='file'] {
          background-color: #16a085;
          border-color: #036A99;
          color: #71319D; 
        }
        div.upload-box .box-header {
          background-color: #16a085 !important;
          color: white !important;
        }
        .progress-bar {
          background-color: #71319D !important;  /* primary purple */
        }
        .preview-box, .preview-box-2 {
          background-color: #F3E8FF !important; /* light purple background */
          border-left: 5px solid #71319D;       /* dark purple accent border */
          box-shadow: 0 2px 6px rgba(90, 42, 131, 0.2);
        }
        .preview-box > .box-header, .preview-box-2 > .box-header {
          background-color: #71319D !important; /* dark purple header */
          color: white !important;
          font-weight: bold;
          border-bottom: 1px solid #4B176A;
        }
        .preview-box.box.box-primary > .box-header,
        .preview-box-2.box.box-primary > .box-header {
          background-color: #71319D !important; /* dark purple. */
          color: white !important;
          font-weight: bold;
          border-bottom: 1px solid #4B176A;
        }
        .filter-box, .map-box {
          background-color: #F3E8FF !important; /* light purple background */
          border-left: 5px solid #71319D;       /* dark purple accent border */
          box-shadow: 0 2px 6px rgba(90, 42, 131, 0.2);
        }
        .content-wrapper, .right-side {
          background-color: #f8f9fa;
        }
        .box {
          box-shadow: 0 1px 3px rgba(0,0,0,0.12), 0 1px 2px rgba(0,0,0,0.24);
        }
        .btn-primary {
          background-color: #71319D;
          border-color: #4B176A;
          color: white !important;
        }
        .btn-primary:hover,
        .btn-primary:focus,
        .btn-primary:active,
        .btn-primary.active,
        .open > .dropdown-toggle.btn-primary {
          background-color: #71319D !important;
          border-color: #4B176A !important;
          color: white !important;
        }
        .btn-success {
          background-color: #71319D;
          border-color: #71319D;
          color: white !important;
        }
        .alert-info {
          background-color: #036A99 !important; 
          border-color: #4B176A !important;     
          color: white !important;             
        }
        .shiny-notification {
          position: fixed;
          top: 70px;
          right: 15px;
        }
        #upload_status {
          max-height: 200px;
          overflow-y: auto;
        }
        .required-file {
          color: #e74c3c;
          font-weight: bold;
        }
        .optional-file {
          color: #7f8c8d;
        }
        .multi-dropzone {
          border: 3px dashed #71319D;
          border-radius: 10px;
          background: linear-gradient(135deg, #F3E8FF 0%, #E7F3FF 100%);
          padding: 40px 20px;
          text-align: center;
          margin: 20px auto;
          min-height: 150px;
          max-width: 800px;
          display: flex;
          flex-direction: column;
          justify-content: center;
          align-items: center;
          transition: all 0.3s ease;
          cursor: pointer;
          position: relative;
        }
        .multi-dropzone:hover {
          border-color: #036A99;
          background: linear-gradient(135deg, #E7F3FF 0%, #F3E8FF 100%);
          transform: translateY(-2px);
          box-shadow: 0 4px 15px rgba(113, 49, 157, 0.2);
        }
        /* file input styling within dropzone */
        .multi-dropzone .form-group {
          margin: 0 !important;
          width: 100%;
        }
        .multi-dropzone .form-control-file {
          position: absolute;
          top: 0;
          left: 0;
          width: 100%;
          height: 100%;
          opacity: 0;
          cursor: pointer;
        }
        .dropzone-content {
          pointer-events: none;
          z-index: 1;
        }
        .dropzone-content h4 {
          color: #71319D;
          margin-bottom: 15px;
          font-weight: bold;
          font-size: 1.5em;
        }
        .dropzone-content p {
          color: #036A99;
          margin-bottom: 10px;
          font-size: 1.1em;
        }
        .dropzone-content small {
          color: #666;
          font-size: 0.9em;
        }
        /* status display. */
        .file-matched {
          background-color: #d4edda;
          border: 1px solid #c3e6cb;
          color: #155724;
          margin-top: 15px;
          padding: 15px;
          border-radius: 5px;
        }
        .file-unmatched {
          background-color: #f8d7da;
          border: 1px solid #f5c6cb;
          color: #721c24;
          margin-top: 15px;
          padding: 15px;
          border-radius: 5px;
        }
      "))
    ),
    tabItems(
      tabItem(
        tabName = "upload",
        div(class = "welcome-banner",
            h3("🧬 Welcome to VibReport"),
            p("Transform your Vibriowatch genomic analysis into clear, actionable reports for public health decision-making."),
            p(HTML("<strong>For public health scientists: </strong>Upload your Pathogenwatch-v82/Vibriowatch genomic analysis files to create professional reports tailored for different audiences. Note that the data you upload is only held within the application while launched (i.e. no data is stored). If there is a bug, feature request, or documentation needed, please file an issue <a href='https://github.com/evannaughton/VibReport/issues' target='_blank' style='color: #F3E8FF;'>here.</a>"))
        ),
        h3(strong("📤 Upload Your Genomic Analysis Files")),
        fluidRow(
          column(12,
                 div(class = "upload-status-summary",
                     h4("Smart File Upload"),
                     p(HTML("Drag and drop all your Pathogenwatch-v82/Vibriowatch analysis files at once — the app will automatically sort them into the correct categories. <strong>For the isolate metadata file, use your private metadata CSV file</strong> (typically named <code>private_metadata.csv</code>) rather than the <code>Metadata.csv</code> downloaded directly from Pathogenwatch. Your private metadata file should contain the latitude and longitude columns needed for mapping. The contextual collection metadata will be automatically recognised by its <code>Metadata.csv</code> filename format and does not need renaming."))                 )
          )
        ),
        fluidRow(
          column(12,
                 div(style = "max-width: 900px; margin: 0 auto;",
                     div(class = "multi-dropzone",
                         fileInput("multi_file_upload", 
                                   label = div(class = "dropzone-content",
                                               h4("📁 Drop All Files Here"),
                                               p("Drop all of your Vibriowatch analysis files together in the box below"),
                                               tags$small("Supports .csv and .nwk files")),
                                   multiple = TRUE,
                                   accept = c(".csv", ".nwk"),
                                   buttonLabel = "Browse Files...",
                                   placeholder = "No files selected"
                         ),
                         uiOutput("dropzone_status")
                     )
                 )
          )
        ),
        fluidRow(
          column(12,
                 div(class = "individual-uploads",
                     h4("Individual File Uploads"),
                     p(HTML("Use these if you need to upload files one by one - please use either the smart file upload or individual file upload."))
                 )
          )
        ),
        fluidRow(
          column(
            width = 6,
            box(
              width = NULL,
              solidHeader = TRUE,
              collapsible = FALSE,
              status = NULL,
              class = "upload-box",
              title = "Upload Files",
              fileInput("df_metadata", "1) Upload Private Isolate Metadata (CSV, any filename except Metadata.csv)", 
                        accept = c("text/csv", ".csv")),
              fileInput("df_stats", "2) Upload Assembly Stats (Assembly stats.csv)", 
                        accept = ".csv"),
              fileInput("df_typing", "3) Upload Isolate Typing (Typing.csv)", 
                        accept = ".csv"),
              fileInput("df_mlst", "4) Upload MLST (pathogenwatch-...-mlst.csv)", 
                        accept = ".csv"),
              fileInput("vir", "5) Upload Virulence (Virulence.csv)", 
                        accept = ".csv"),
              fileInput("amr", "6) Upload AMR Profile (Antibiotics.csv)", 
                        accept = ".csv"),
              fileInput("amr_genes", "7) Upload AMR Genes (Genes.csv)", 
                        accept = ".csv"),
              fileInput("snp_data", "8) Upload AMR Variants (AMR Variants.csv)", 
                        accept = ".csv"),
              fileInput("df_inctyper", "9) Upload PlasmidFinder (pathogenwatch-...-plasmidfinder.csv)", 
                        accept = ".csv"),
              fileInput("score_matrix", "10) Upload Score Matrix (score-matrix-....csv)", 
                        accept = ".csv"),
              fileInput("snp_matrix", "11) Upload Difference Matrix (difference-matrix-....csv)", 
                        accept = ".csv"),
              fileInput("tree", "12) Upload Phylogenetic Tree (pathogenwatch-....nwk)", 
                        accept = c(".nwk")),
              fileInput("tree_metadata", "13) Upload Contextual Metadata (Metadata.csv)", 
                        accept = c("text/csv", ".csv")),
              hr(),
              h5("Upload Status:"),
              uiOutput("upload_progress_summary")
            )
          ),
          column(
            width = 6,
            box(
              width = NULL,
              solidHeader = TRUE,
              collapsible = FALSE,
              class = "preview-box",
              title = "File Preview",
              uiOutput("preview_file_selector"),
              DTOutput("file_preview_table") %>% withSpinner(color="#71319D")
            )
          )
        )
      ),
      tabItem(
        tabName = "tabular_summary",
        h3(strong("📊 Integrated Genomic Summary Table")),
        div(class = "audience-info",
            h4("What is the purpose of this table?", style = "font-weight: bold;"),
            p("This data table combines all your key genomic analysis results into a single, downloadable CSV file that can be easily shared, analysed further, or integrated with epidemiological data."),
            hr(),
            h4("What data is included in the summary table?", style = "font-weight: bold;"),
            p("The integrated summary table contains ", strong("over 20 key columns"), " combining information from all your uploaded analysis files:"),
            fluidRow(
              column(4,
                     h5("🔬 Sample Information"),
                     tags$ul(
                       tags$li(strong("Isolate_ID: "), "Unique sample identifier"),
                       tags$li(strong("Collection_Date: "), "Date sample was collected"),
                       tags$li(strong("Isolation_Source: "), "Where the sample came from (if available)"),
                       tags$li(strong("Country: "), "If available"),
                       tags$li(strong("Longitude/Latitude: "), "Geographic coordinates for mapping")
                     )
              ),
              column(4,
                     h5("🧬 Genetic Classification"),
                     tags$ul(
                       tags$li(strong("Lineage: "), "Lineage assignment via PopPUNK (e.g., 1 = 7PET lineage)"),
                       tags$li(strong("Serogroup: "), "Predicted serogroup (e.g., O1, O139)"),
                       tags$li(strong("MLST_Sequence_Type: "), "Multi-locus sequence typing number")
                     )
              ),
              column(4,
                     h5("🦠 Virulence Factors"),
                     tags$ul(
                       tags$li(strong("ctxA: "), "Cholera toxin subunit A detection"),
                       tags$li(strong("ctxB: "), "Cholera toxin subunit B detection"),
                       tags$li(strong("TCP_cluster: "), "Toxin co-regulated pilus genes detection")
                     )
              )
            ),
            fluidRow(
              column(4,
                     h5("💊 Drug Resistance"),
                     tags$ul(
                       tags$li(strong("Doxycycline: "), "Resistance status for key cholera treatment"),
                       tags$li(strong("Azithromycin: "), "Resistance status for key cholera treatment"),
                       tags$li(strong("Ciprofloxacin: "), "Resistance status for key cholera treatment"),
                       tags$li(strong("Tetracycline: "), "Resistance status for tetracycline class")
                     )
              ),
              column(4,
                     h5("🌍 Mobile Elements"),
                     tags$ul(
                       tags$li(strong("Inc_Types: "), "Plasmid types detected"),
                       tags$li("(Shows mobile genetic elements that can spread AMR/virulence genes)")
                     )
              ),
              column(4,
                     h5("📊 Genome Quality"),
                     tags$ul(
                       tags$li(strong("Genome_Size: "), "Total genome length in base pairs"),
                       tags$li(strong("Contig_Count: "), "Number of assembled pieces"),
                       tags$li(strong("N50: "), "Assembly contiguity metric"),
                       tags$li(strong("GC_Content: "), "Percentage of G+C nucleotides")
                     )
              )
            )
        ),
        fluidRow(
          box(
            width = 12,
            title = "Generate Your Summary Table",
            solidHeader = TRUE,
            collapsible = FALSE,
            class = "filter-box", 
            div(class = "audience-info",
                p(strong("Instructions: "), "Click 'Generate Summary Table' to create your integrated data file. Once generated, you can preview the data below and download it as a CSV file.")
            ),
            fluidRow(
              column(4,
                     actionButton("generate_summary_table", 
                                  "Generate Summary Table", 
                                  class = "btn-primary",
                                  style = "width: 100%; height: 50px; font-size: 16px;")
              ),
              column(4,
                     conditionalPanel(
                       condition = "output.summary_table_preview",
                       downloadButton("download_summary_csv", 
                                      "Download as CSV", 
                                      class = "btn-success",
                                      style = "width: 100%; height: 50px; font-size: 16px;")
                     )
              ),
              column(4,
                     conditionalPanel(
                       condition = "output.summary_table_preview",
                       div(style = "padding: 15px; background-color: #d4edda; border: 1px solid #c3e6cb; border-radius: 5px;",
                           h5("✅ Table Ready!", style = "margin: 0; color: #155724;"),
                           p("Your summary table is ready to download.", style = "margin: 5px 0 0 0; color: #155724;")
                       )
                     )
              )
            )
          )
        ),
        fluidRow(
          box(
            width = 12,
            title = "Data Preview",
            solidHeader = TRUE,
            collapsible = FALSE,
            class = "preview-box-2",
            conditionalPanel(
              condition = "!output.summary_table_preview",
              div(class = "audience-info",
                  p("Generate the summary table above to see a preview of your integrated genomic data here.")
              )
            ),
            DTOutput("summary_table_preview") %>% withSpinner(color="#71319D")
          )
        )
      ),  
      tabItem(
        tabName = "report",
        h3(strong("📋 Select Report Type")),
        div(class = "audience-info",
            h4(strong("Who will use your reports?")),
            p("Choose the report type that matches your intended audience:"),
            fluidRow(
              column(3,  
                     div(class = "report-audience",
                         h4("🏛️ Public Health Decision Makers - Executive Summary Report"),
                         p(strong("They may be: "), "Ministers, policy officials, national/international outbreak coordinators"),
                         p(strong("They may need: "), "Concise one-page summary, key findings only"),
                         p(strong("👉 Choose: "), span("PDF Executive Summary Report", style = "color: #036A99; font-weight: bold;"))
                     )
              ),
              column(3,
                     div(class = "report-audience",
                         h4("🏛️ Public Health Decision Makers - Detailed High-Level Report"),
                         p(strong("They may be: "), "Ministers, policy officials, national/international outbreak coordinators"),
                         p(strong("They may need: "), "Executive summaries, actionable language, confidence system, clear implications based on data, supplementary information"),
                         p(strong("👉 Choose: "), span("PDF High-Level Report", style = "color: #036A99; font-weight: bold;"))
                     )
              ),
              column(3,
                     div(class = "report-audience",
                         h4("🔬 Laboratory Directors"),
                         p(strong("They may be: "), "Lab managers, senior scientists, local/regional surveillance coordinators"),
                         p(strong("They need: "), "Analysis summary, some technical details, clear implications based on data"),
                         p(strong("👉 Choose: "), span("HTML Mid-Level Report", style = "color: #036A99; font-weight: bold;"))
                     )
              ),
              column(3,
                     div(class = "report-audience",
                         h4("🔬 Laboratory Analysts"),
                         p(strong("They may be: "), "Bioinformaticians, laboratory technicians, research scientists, public health scientists"),
                         p(strong("They need: "), "Complete technical analysis and methods"),
                         p(strong("👉 Choose: "), span("HTML Technical Report", style = "color: #036A99; font-weight: bold;"))
                     )
              )
            )
        ), 
        fluidRow(
          column(6,
                 box(
                   width = NULL,
                   solidHeader = TRUE,
                   collapsible = FALSE,
                   class = "filter-box", 
                   title = "Select Your Report Type",
                   radioButtons("report_type", "Report Detail Level:",
                                choices = list(
                                  "HTML Technical Report" = "technical",
                                  "HTML Mid-Level Report" = "mid",
                                  "PDF High-Level Report" = "high",
                                  "PDF Executive Summary Report" = "executive"
                                ),
                                selected = "technical"
                   ),
                   conditionalPanel(
                     condition = "input.report_type == 'high' || input.report_type == 'executive'",
                     div(
                       class = "well",
                       uiOutput("pdf_report_config_header"),
                       textInput("country_name", "Country/Region Name", "Country/Region"),
                       textInput("organisation_name", "Organisation Name", "Ministry of Public Health and Population"),
                       textInput("advisor_name", "Responsible Team/Department", "Genomic Surveillance Team"),
                       hr(),
                       h5("📷 Report Header Image (Optional)", style = "color: #036A99; font-weight: bold;"),
                       div(class = "audience-info",
                           p("Upload a custom image (PNG or JPEG) to appear at the top of your report, just above the report title.")
                       ),
                       fileInput("report_header_image", 
                                 "Choose Image File:",
                                 accept = c(".png", ".jpg", ".jpeg", "image/png", "image/jpeg"),
                                 placeholder = "No image selected"),
                       conditionalPanel(
                         condition = "output.image_uploaded",
                         div(style = "text-align: center; margin: 10px 0; padding: 10px; background-color: #f8f9fa; border-radius: 5px;",
                             h6("Preview:", style = "margin-bottom: 10px;"),
                             imageOutput("image_preview", height = "150px"),
                             br(),
                             actionButton("remove_image", "Remove Image", 
                                          class = "btn-warning btn-sm",
                                          style = "margin-top: 5px;")
                         )
                       ),
                       # optional custom sections:ONLY for High-Level Reports.
                       conditionalPanel(
                         condition = "input.report_type == 'high'",
                         div(
                           hr(),
                           h5("Optional Custom Sections", style = "color: #036A99; font-weight: bold;"),
                           p(style = "color: #666;", 
                             "Add custom background or conclusions sections to provide context specific to your investigation."),
                           # custom background section.
                           checkboxInput("add_background_section", 
                                         "Add custom background section", 
                                         FALSE),
                           conditionalPanel(
                             condition = "input.add_background_section == true",
                             div(style = "padding-left: 20px; margin-top: 10px;",
                                 textInput("background_title", 
                                           "Background Section Title:", 
                                           "BACKGROUND AND CONTEXT"),
                                 tags$textarea(
                                   id = "background_content",
                                   placeholder = "Enter background information specific to your investigation (e.g., outbreak context, epidemiological background, study objectives)...",
                                   rows = 6,
                                   style = "width: 100%; resize: vertical;"
                                 ),
                                 helpText("This section will appear after the Key Genomic Findings section and before the map.")
                             )
                           ),
                           # custom conclusions section.  
                           checkboxInput("add_conclusions_section", 
                                         "Add custom conclusions section", 
                                         FALSE),
                           conditionalPanel(
                             condition = "input.add_conclusions_section == true",
                             div(style = "padding-left: 20px; margin-top: 10px;",
                                 textInput("conclusions_title", 
                                           "Conclusions Section Title:", 
                                           "INTERPRETATION AND CONCLUSIONS"),
                                 tags$textarea(
                                   id = "conclusions_content", 
                                   placeholder = "Provide your interpretation of the genomic findings and public health implications based on your local context.",
                                   rows = 6,
                                   style = "width: 100%; resize: vertical;"
                                 ),
                                 helpText("This section will appear at the end of the report, after the Implications of Findings section.")
                             )
                           ),
                           
                           helpText("These details will be used to personalise the high-level report.")
                         )
                       ),
                       # executive summary specific options. 
                       conditionalPanel(
                         condition = "input.report_type == 'executive'",
                         div(
                           hr(),
                           h5("Executive Summary Content Options", style = "color: #036A99; font-weight: bold;"),
                           # optional genomic epidemiology background bullet.
                           checkboxInput("include_genomic_epi_background", 
                                         "Include genomic epidemiology background statement", 
                                         value = TRUE),
                           helpText("Includes a brief introductory statement about the value of genomic epidemiology for cholera surveillance."),
                           hr(),
                           # additional observations text area.
                           h5("Additional Observations & Recommendations (Optional)", style = "color: #036A99; font-weight: bold;"),
                           helpText("Add your own observations such as closest relatives from phylogenetic analysis, sublineage information, or public health recommendations. If there are samples that do not meet the GTFCC definition for cholera (non-7PET or lacking cholera toxin genes), you may wish to note them here along with any recommended follow-up actions."),
                           tags$textarea(
                             id = "exec_additional_observations",
                             placeholder = "e.g., 'Closest relatives: Bangladesh 2022 outbreak strains (3-5 SNPs). Sublineage detected: T15. Note: 11 samples did not meet the GTFCC definition for cholera - 10 are non-7PET environmental isolates and 1 is 7PET but lacks complete cholera toxin genes. These require further investigation.'",
                             rows = 6,
                             style = "width: 100%; resize: vertical;"
                           ),
                           helpText("This free text will appear as the final bullet point in the executive summary. The AMR, plasmid, and genetic relationship analyses in the report focus only on samples meeting the GTFCC definition for cholera.")
                         )
                       ),
                       # note for exec reports.
                       conditionalPanel(
                         condition = "input.report_type == 'executive'",
                         div(
                           hr(),
                           p(style = "color: #666; font-style: italic;", 
                             "Executive summary reports are designed as concise one-page documents and do not include optional background, conclusions or supplementary information sections.")
                         )
                       ),
                       br(),
                       actionButton("confirm_report", "Confirm Report Type", class = "btn-primary", style = "width: 100%;")
                     )
                   )
                 )
          ),
          column(6,
                 box(
                   width = NULL, 
                   solidHeader = TRUE,
                   collapsible = FALSE,
                   class = "filter-box", 
                   title = "Report Preview",
                   htmlOutput("report_preview")
                 )
          )
        )
      ),
      tabItem(
        tabName = "generate",
        h3("🚀 Generate Your Report", style = "font-weight: bold;"),
        div(class = "audience-info",
            h3("Report Generation Status", style = "font-weight: bold;"),
            uiOutput("generation_status_banner")
        ),
        fluidRow(
          # report config & generation.
          column(6,
                 box(
                   width = NULL,
                   title = "Report Configuration",
                   solidHeader = TRUE,
                   collapsible = FALSE,
                   class = "filter-box",
                   uiOutput("selected_report_display"),
                   hr(),
                   # report customisation.
                   h4("📝 Customise Your Report", style = "font-weight: bold;"),
                   textInput("report_title", 
                             "✒️ Report Title:", 
                             value = "Cholera Genomic Analysis Report",
                             placeholder = "Enter a descriptive title for your report"),
                   helpText("This title will appear on the cover page and throughout your report."),
                   dateInput("report_date", 
                             "📆️ Report Date:", 
                             value = Sys.Date()),
                   helpText("The date that will appear on your report."),
                   conditionalPanel(
                     condition = "input.report_type != 'high' && input.report_type != 'executive'",
                     div(class = "audience-info",
                         p(strong("📄 Format: "), "Technical and Mid-Level reports are generated as interactive HTML documents."),
                         p("HTML format provides an explorative experience with interactive charts, tables, and detailed analysis.")
                     )
                   ),
                   conditionalPanel(
                     condition = "input.report_type == 'high'",
                     div(class = "audience-info",
                         p(strong("📄 Format: "), "High-level reports are generated as professional PDF documents.")
                     )
                   ),
                   conditionalPanel(
                     condition = "input.report_type == 'executive'",
                     div(class = "audience-info",
                         p(strong("📄 Format: "), "Executive summary reports are generated as professional one-page PDF documents.")
                     )
                   ),
                   hr(),
                   # report generation button & status.
                   h4("Ready to Generate your Report?", style = "font-weight: bold;"),
                   conditionalPanel(
                     condition = "!output.missing_dependencies",
                     div(class = "success-box", style = "background-color: #d4edda; border: 1px solid #c3e6cb; border-radius: 5px; padding: 15px; margin: 10px 0;",
                         p(strong("✅ All required data uploaded! "), "Your report is ready to generate.")
                     )
                   ),
                   actionButton("generate_report", 
                                "Generate Report", 
                                class = "btn-success",
                                style = "width: 100%; height: 50px; font-size: 16px; font-weight: bold; margin: 10px 0;",
                                onclick = "this.disabled = true; this.innerText = 'Generating...'; Shiny.setInputValue('generating', true, {priority: 'event'})"),
                   uiOutput("missing_dependencies"),
                   conditionalPanel(
                     condition = "output.generate_status",
                     div(style = "margin-top: 15px;",
                         h5("⏳ Generation Status:", style = "font-weight: bold;"),
                         verbatimTextOutput("generate_status")
                     )
                   )
                 ),
          ),
          column(6,
                 box(
                   width = NULL,
                   title = "Download Your Report",
                   solidHeader = TRUE,
                   collapsible = FALSE,
                   class = "preview-box-2",
                   conditionalPanel(
                     condition = "!output.final_preview",
                     div(class = "audience-info",
                         h4("⏳ Waiting for Report Generation"),
                         p("Generate your report using the controls on the left to download it here.")
                     )
                   ),
                   htmlOutput("final_preview") %>% withSpinner(color="#71319D")
                 )
          )
        )
      )
    )
  )
)


##############################      
###      SERVER LOGIC      ###
##############################
server <- function(input, output, session) {
  updateTabItems(session, "tabs", "upload")
  # function to calculate AMR status from AMR profile data.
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
    # DF for storing AMR profiles.
    amr_risk_df <- amr_data %>%
      select(all_of(c(amr_name_colname, doxy_colname, azi_colname, cipro_colname))) %>%
      mutate(
        AMR_STATUS = case_when(
          toupper(.data[[doxy_colname]]) == "RESISTANT" &
            toupper(.data[[azi_colname]]) == "RESISTANT" &
            toupper(.data[[cipro_colname]]) == "RESISTANT" ~ "CRITICAL-STATUS",
          (toupper(.data[[doxy_colname]]) == "RESISTANT" & 
             (toupper(.data[[azi_colname]]) == "RESISTANT" | toupper(.data[[cipro_colname]]) == "RESISTANT")) |
            (toupper(.data[[azi_colname]]) == "RESISTANT" & toupper(.data[[cipro_colname]]) == "RESISTANT") |
            (toupper(.data[[doxy_colname]]) == "INTERMEDIATE" & 
               toupper(.data[[azi_colname]]) == "INTERMEDIATE" & 
               toupper(.data[[cipro_colname]]) == "INTERMEDIATE") ~ "HIGH-STATUS",
          toupper(.data[[doxy_colname]]) == "RESISTANT" |
            toupper(.data[[azi_colname]]) == "RESISTANT" |
            toupper(.data[[cipro_colname]]) == "RESISTANT" |
            toupper(.data[[doxy_colname]]) == "INTERMEDIATE" |
            toupper(.data[[azi_colname]]) == "INTERMEDIATE" |
            toupper(.data[[cipro_colname]]) == "INTERMEDIATE" ~ "LOW-STATUS",
          ## default = Unknown.
          TRUE ~ "UNKNOWN"
        )
      ) %>%
      select(all_of(c(amr_name_colname, "AMR_STATUS")))
    message("AMR_STATUS values calculated: ", paste(unique(amr_risk_df$AMR_STATUS), collapse=", "))
    message("First few AMR_STATUS values: ", paste(head(amr_risk_df$AMR_STATUS), collapse=", "))
    message("Joining by setting '", amr_name_colname, "' = '", meta_name_colname, "'")
    # match the genome names with metadata and add the AMR_STATUS column.
    joined <- left_join(
      metadata, 
      amr_risk_df, 
      by = setNames(amr_name_colname, meta_name_colname)
    )
    # check if join worked.
    if ("AMR_STATUS" %in% names(joined)) {
      message("Join successful! AMR_STATUS column created with values: ", 
              paste(unique(joined$AMR_STATUS), collapse=", "))
    } else {
      message("Join failed! AMR_STATUS column not created.")
    }
    # if the join failed or all values are UNKNOWN, this is a fallback.
    if (!"AMR_STATUS" %in% names(joined) || all(is.na(joined$AMR_STATUS)) || all(joined$AMR_STATUS == "UNKNOWN")) {
      message("Standard join didn't produce usable results, trying fallback method...")
      joined$AMR_STATUS <- "UNKNOWN"
      amr_risk_df$clean_name <- trimws(tolower(amr_risk_df[[amr_name_colname]]))
      joined$clean_name <- trimws(tolower(joined[[meta_name_colname]]))
      for (i in 1:nrow(joined)) {
        meta_name <- joined$clean_name[i]
        # find the matching row in AMR status data.
        match_idx <- which(amr_risk_df$clean_name == meta_name)
        if (length(match_idx) > 0) {
          joined$AMR_STATUS[i] <- amr_risk_df$AMR_STATUS[match_idx[1]]
          message("Matched '", joined[[meta_name_colname]][i], "' to '", 
                  amr_risk_df[[amr_name_colname]][match_idx[1]], "' with status ",
                  amr_risk_df$AMR_STATUS[match_idx[1]])
        }
      }
      joined$clean_name <- NULL
    }
    message("Final AMR_STATUS values: ", paste(unique(joined$AMR_STATUS), collapse=", "))
    message("AMR status calculation completed")
    return(joined)
  }
  # function for consistent AMR_STATUS naming across the app.
  standardise_amr_risk_column <- function(metadata) {
    possible_names <- c("AMR_STATUS", "amr_status", "AMR.STATUS", "amr.status")
    existing_col <- possible_names[possible_names %in% names(metadata)]
    if (length(existing_col) > 0) {
      result <- metadata
      if (existing_col[1] != "AMR_STATUS") {
        result <- metadata %>%
          rename(AMR_STATUS = existing_col[1])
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
    mid_template <- get_template_path("mid_level_report.Rmd")
    tech_template <- get_template_path("technical_report.Rmd")
    cat("Mid-level template:\n")
    cat("Path:", mid_template, "\n")
    cat("Exists:", file.exists(mid_template), "\n\n")
    cat("Technical template:\n")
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
        # This is a clean, expected empty - not a read failure. Return NULL quietly.
        message("File appears empty after BOM/whitespace removal: ", file$name, " - treating as no data")
        return(NULL)
      }
      
      writeLines(c(raw_text, ""), file.path(tempdir(), "fixed.csv"))
      fixed_file_path <- file.path(tempdir(), "fixed.csv")
      
      # read the CSV file.
      data <- read.csv(fixed_file_path, 
                       stringsAsFactors = FALSE, 
                       check.names = FALSE, 
                       na.strings = c("", "NA", "<NA>"),
                       blank.lines.skip = TRUE,
                       fill = TRUE)  
      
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
      # something genuinely went wrong - try second approach before giving up.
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
            writeLines(c(lines, ""), file.path(tempdir(), "fixed_final.csv"))
            data <- utils::read.csv(file.path(tempdir(), "fixed_final.csv"), 
                                    stringsAsFactors = FALSE,
                                    check.names = FALSE,
                                    na.strings = c("", "NA", "<NA>"),
                                    blank.lines.skip = TRUE,
                                    fill = TRUE)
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
        showNotification(paste("Error reading file - both methods failed:", e$message, e2$message), type = "error")
        return(NULL)
      })
      message("Error in file: ", file$name, " - ", e$message)
      showNotification(paste("Error reading file:", e$message), type = "error")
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
      showNotification(paste("Error reading tree file:", e$message), type = "error")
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
  observe({
    values$tree <- read_tree_file(input$tree)
    values$tree_metadata <- read_csv_file(input$tree_metadata)
    df_meta <- normalise_metadata(read_csv_file(input$df_metadata))
    values$amr <- normalise_antibiotics(read_csv_file(input$amr))
    # process date column straight after reading metadata:
    if (!is.null(df_meta)) {
      message("Processing date column...")
      df_meta <- standardise_date_column(df_meta)
      total_rows <- nrow(df_meta)
      valid_dates <- sum(!is.na(df_meta$DATE))
      message(paste("Date processing complete:", valid_dates, "valid dates out of", total_rows, "total rows"))
      if (valid_dates > 0) {
        min_year <- min(df_meta$DATE, na.rm = TRUE)
        max_year <- max(df_meta$DATE, na.rm = TRUE)
        message(paste("Date range:", min_year, "to", max_year))
      }
      # count analysis isolates & show notification to the user.
      isolate_count <- nrow(df_meta)
      notification_msg <- paste0(
        "Isolate metadata uploaded successfully! ", 
        isolate_count, 
        " isolates will be included in your VibReport analysis. ", 
        "If you expected more isolates, please check your Vibriowatch collection ",
        "and Pathogenwatch upload steps to ensure all samples were processed correctly."
      )
      showNotification(
        notification_msg,
        type = "message",
        duration = 10  
      )
      message(paste("Sample count notification:", isolate_count, "isolates uploaded"))
    }
    # calculate AMR status - prioritise using AMR profile data if its avail.
    if (!is.null(df_meta) && !is.null(values$amr)) {
      # use AMR profile data to calculate AMR status:ONLY calculate from genotype if we dont already have phenotype-based AMR_STATUS.
      if (!("AMR_STATUS_SOURCE" %in% names(df_meta)) || 
          any(is.na(df_meta$AMR_STATUS_SOURCE)) ||
          any(df_meta$AMR_STATUS_SOURCE == "NEEDS_GENOTYPE")) {
        message("Calculating AMR_STATUS from genotype data")
        df_meta <- calculate_amr_risk_from_profile(values$amr, df_meta)
        df_meta <- standardise_amr_risk_column(df_meta)
        # note that we used genotype calculation.
        if (!is.null(df_meta)) {
          df_meta$AMR_STATUS_SOURCE <- "GENOTYPE"
        }
      } else {
        message("Preserving AMR_STATUS from phenotype data - skipping genotype calculation")
      }
    } else if (!is.null(df_meta)) {
      if (any(duplicated(names(df_meta)))) {
        message("WARNING: Found duplicate column names in metadata, fixing...")
        dup_cols <- which(duplicated(names(df_meta)))
        for (i in dup_cols) {
          old_name <- names(df_meta)[i]
          new_name <- paste0(old_name, "_", i)
          names(df_meta)[i] <- new_name
          message("Renamed duplicate column '", old_name, "' to '", new_name, "'")
        }
      }
      # search for AMR phenotype column with name variations (AMR Phenotype column should be 'AMR_PHENOTYPE' but here we prepare for all possibilities).
      possible_phenotype_names <- c(
        "amr_phenotype", "AMR_PHENOTYPE", "AMR.PHENOTYPE", "amr.phenotype",
        "AMR PHENOTYPE", "AMR Phenotype", "amr phenotype", "Amr Phenotype",
        "AMR_STATUS_PHENOTYPE", "amr_status_phenotype", "AMR.STATUS.PHENOTYPE",
        "PHENOTYPE", "phenotype", "Phenotype", "AMR_PROFILE", "amr_profile",
        "resistance_profile", "RESISTANCE_PROFILE", "resistance.profile",
        "antimicrobial_phenotype", "ANTIMICROBIAL_PHENOTYPE"
      )
      # find which phenotype column exists (if any - a user may not have uploaded it).
      found_phenotype_col <- NULL
      for (col_name in possible_phenotype_names) {
        if (col_name %in% names(df_meta)) {
          found_phenotype_col <- col_name
          message("Found AMR phenotype column in metadata: ", col_name)
          break
        }
      }
      # if phenotype column found, calculate AMR_STATUS from it.
      if (!is.null(found_phenotype_col)) {
        tryCatch({
          if (all(is.na(df_meta[[found_phenotype_col]]))) {
            message("AMR phenotype column is all NA, skipping phenotype calculation")
            df_meta$AMR_STATUS_SOURCE <- "NEEDS_GENOTYPE"
          } else {
            df_meta <- df_meta %>%
              mutate(
                AMR_STATUS = case_when(
                  grepl("DOX", .data[[found_phenotype_col]], ignore.case = TRUE) &
                    grepl("AZM", .data[[found_phenotype_col]], ignore.case = TRUE) &
                    grepl("CIP", .data[[found_phenotype_col]], ignore.case = TRUE) ~ "CRITICAL-STATUS",
                  (grepl("DOX", .data[[found_phenotype_col]], ignore.case = TRUE) &
                     (grepl("AZM", .data[[found_phenotype_col]], ignore.case = TRUE) | 
                        grepl("CIP", .data[[found_phenotype_col]], ignore.case = TRUE))) |
                    (grepl("AZM", .data[[found_phenotype_col]], ignore.case = TRUE) &
                       grepl("CIP", .data[[found_phenotype_col]], ignore.case = TRUE)) ~ "HIGH-STATUS",
                  grepl("DOX", .data[[found_phenotype_col]], ignore.case = TRUE) |
                    grepl("AZM", .data[[found_phenotype_col]], ignore.case = TRUE) |
                    grepl("CIP", .data[[found_phenotype_col]], ignore.case = TRUE) ~ "LOW-STATUS",
                  TRUE ~ "UNKNOWN"
                )
              )
            message("Successfully calculated AMR_STATUS from phenotype column: ", found_phenotype_col)
            df_meta$AMR_STATUS_SOURCE <- "PHENOTYPE"
          }
        }, error = function(e) {
          message("Error calculating AMR_STATUS from phenotype: ", e$message)
          message("Proceeding without phenotype-based AMR calculation")
          df_meta$AMR_STATUS_SOURCE <- "NEEDS_GENOTYPE"
        })
      } else {
        message("No AMR phenotype column found in metadata")
        df_meta$AMR_STATUS_SOURCE <- "NEEDS_GENOTYPE"
      }
    }   
    # store the updated metadata with AMR status.
    # analysis files loaded below, so we do QC filter after them.
    values$amr_genes <- normalise_amr_genes(read_csv_file(input$amr_genes))
    values$snp_data <- normalise_amr_variants(read_csv_file(input$snp_data))
    values$df_stats <- normalise_assembly_stats(read_csv_file(input$df_stats))
    values$df_typing <- normalise_typing(read_csv_file(input$df_typing))
    values$df_inctyper <- read_csv_file(input$df_inctyper)
    temp_inctyper <- read_csv_file(input$df_inctyper)
    if (is.null(temp_inctyper) || nrow(temp_inctyper) == 0) {
      if (isolate(is.null(values$df_inctyper))) {
        values$df_inctyper <- isolate(data.frame(
          NAME = character(0),
          MATCH_ID = character(0),
          stringsAsFactors = FALSE
        ))
      }
      message("No PlasmidFinder data available - using empty placeholder")
    } else {
      values$df_inctyper <- temp_inctyper
    }
    values$df_mlst <- read_csv_file(input$df_mlst)
    values$snp_matrix <- read_csv_file(input$snp_matrix)
    values$score_matrix <- read_csv_file(input$score_matrix)
    values$vir <- normalise_virulence(read_csv_file(input$vir))
    # Filter private metadata to only isolates that Pathogenwatch actually analysed >>>
    # Pathogenwatch silently excludes assemblies that fail its internal QC (>1000 contigs) (recoded as of 06/05/2026), so those isolates appear in the metadata file but are absent
    # from every analysis export. We detect this by comparing metadata names against the union of names present in the uploaded analysis files and drop any that
    # dont appear in the analysis outputs. A notification tells the user exactly which isolates were removed so theres no surprises.
    if (!is.null(df_meta)) {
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
      if (filter_result$n_removed > 0) {
        showNotification(
          paste0(
            filter_result$n_removed,
            " isolate(s) in your metadata file were not found in any Pathogenwatch ",
            "analysis output and have been excluded from the report. This is usually ",
            "because Pathogenwatch excluded them during QC (e.g. >1000 contigs). ",
            "Excluded: ", paste(filter_result$removed, collapse = ", ")
          ),
          type  = "warning",
          duration = 15
        )
      }
    }
    values$df_metadata <- df_meta
  })
  # handle multi-file upload.
  observeEvent(input$multi_file_upload, {
    req(input$multi_file_upload)
    showNotification("Processing uploaded files...", 
                     id = "processing", 
                     duration = NULL, 
                     type = "message")
    # classify the uploaded files using our utility function.
    tryCatch({
      classified <- classify_uploaded_files(input$multi_file_upload)
      values$multi_upload_classified <- classified
      for (file_type in names(classified$matched)) {
        file_info <- classified$matched[[file_type]]
        # create mock file input object that matches what the existing code expects.
        mock_file <- list(
          name = file_info$filename,
          size = file_info$size,
          type = ifelse(grepl("\\.nwk$", file_info$filename), "text/plain", "text/csv"),
          datapath = file_info$datapath
        )
        # process the files using already existing functions.
        if (file_type == "tree") {
          values$tree <- read_tree_file(mock_file)
        } else if (file_type == "df_metadata") {
            # Dont write to values$df_metadata yet - hold in a temp variable so the post-processing block below (AMR calculation + QC filter) can handle it once all analysis files are also loaded. Writing it here
           # ...directly would bypass the QC filter that removes isolates Pathogenwatch excluded from its analysis outputs.
          values$raw_df_metadata_pending <- normalise_metadata(read_csv_file(mock_file))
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
        } else {
          values[[file_type]] <- read_csv_file(mock_file)
        }
      }
      # POST-PROCESS METADATA using SAME logic as the individual file upload.
      if (!is.null(values$raw_df_metadata_pending)) {
        df_meta <- values$raw_df_metadata_pending
        values$raw_df_metadata_pending <- NULL  # clear the temp variable
        # apply the existing date standardisation.
        message("Processing date column...")
        df_meta <- standardise_date_column(df_meta)
        # ...and log the results:
        total_rows <- nrow(df_meta)
        valid_dates <- sum(!is.na(df_meta$DATE))
        message(paste("Date processing complete:", valid_dates, "valid dates out of", total_rows, "total rows"))
        if (valid_dates > 0) {
          min_year <- min(df_meta$DATE, na.rm = TRUE)
          max_year <- max(df_meta$DATE, na.rm = TRUE)
          message(paste("Date range:", min_year, "to", max_year))
        }
        # count and notify about isolates. 
        isolate_count <- nrow(df_meta)
        notification_msg <- paste0(
          "Multi-file upload complete! ", 
          isolate_count, 
          " isolates detected from metadata."
        )
        # calculate AMR status - prioritise using AMR profile data if available (THIS IS SAME AS INDIVIDUAL FILE UPLOAD).
        if (!is.null(df_meta) && !is.null(values$amr)) {
          # use AMR profile data to calculate AMR status:only calculate from genotype if we don't already have phenotype-based AMR_STATUS.
          if (!("AMR_STATUS_SOURCE" %in% names(df_meta)) || 
              any(is.na(df_meta$AMR_STATUS_SOURCE)) ||
              any(df_meta$AMR_STATUS_SOURCE == "NEEDS_GENOTYPE")) {
            message("Calculating AMR_STATUS from genotype data")
            df_meta <- calculate_amr_risk_from_profile(values$amr, df_meta)
            df_meta <- standardise_amr_risk_column(df_meta)
            # note that we used genotype calculation.
            if (!is.null(df_meta)) {
              df_meta$AMR_STATUS_SOURCE <- "GENOTYPE"
            }
          } else {
            message("Preserving AMR_STATUS from phenotype data - skipping genotype calculation")
          }
        } else if (!is.null(df_meta)) {
          if (any(duplicated(names(df_meta)))) {
            message("WARNING: Found duplicate column names in metadata, fixing...")
            dup_cols <- which(duplicated(names(df_meta)))
            for (i in dup_cols) {
              old_name <- names(df_meta)[i]
              new_name <- paste0(old_name, "_", i)
              names(df_meta)[i] <- new_name
              message("Renamed duplicate column '", old_name, "' to '", new_name, "'")
            }
          }
          # search for AMR phenotype column:
          possible_phenotype_names <- c(
            "amr_phenotype", "AMR_PHENOTYPE", "AMR.PHENOTYPE", "amr.phenotype",
            "AMR PHENOTYPE", "AMR Phenotype", "amr phenotype", "Amr Phenotype",
            "AMR_STATUS_PHENOTYPE", "amr_status_phenotype", "AMR.STATUS.PHENOTYPE",
            "PHENOTYPE", "phenotype", "Phenotype", "AMR_PROFILE", "amr_profile",
            "resistance_profile", "RESISTANCE_PROFILE", "resistance.profile",
            "antimicrobial_phenotype", "ANTIMICROBIAL_PHENOTYPE"
          )
          found_phenotype_col <- NULL
          for (col_name in possible_phenotype_names) {
            if (col_name %in% names(df_meta)) {
              found_phenotype_col <- col_name
              message("Found AMR phenotype column in metadata: ", col_name)
              break
            }
          }
          # if phenotype column found, calculate AMR_STATUS from it.
          if (!is.null(found_phenotype_col)) {
            tryCatch({
              if (all(is.na(df_meta[[found_phenotype_col]]))) {
                message("AMR phenotype column is all NA, skipping phenotype calculation")
                df_meta$AMR_STATUS_SOURCE <- "NEEDS_GENOTYPE"
              } else {
                df_meta <- df_meta %>%
                  mutate(
                    AMR_STATUS = case_when(
                      grepl("DOX", .data[[found_phenotype_col]], ignore.case = TRUE) &
                        grepl("AZM", .data[[found_phenotype_col]], ignore.case = TRUE) &
                        grepl("CIP", .data[[found_phenotype_col]], ignore.case = TRUE) ~ "CRITICAL-STATUS",
                      (grepl("DOX", .data[[found_phenotype_col]], ignore.case = TRUE) &
                         (grepl("AZM", .data[[found_phenotype_col]], ignore.case = TRUE) | 
                            grepl("CIP", .data[[found_phenotype_col]], ignore.case = TRUE))) |
                        (grepl("AZM", .data[[found_phenotype_col]], ignore.case = TRUE) &
                           grepl("CIP", .data[[found_phenotype_col]], ignore.case = TRUE)) ~ "HIGH-STATUS",
                      grepl("DOX", .data[[found_phenotype_col]], ignore.case = TRUE) |
                        grepl("AZM", .data[[found_phenotype_col]], ignore.case = TRUE) |
                        grepl("CIP", .data[[found_phenotype_col]], ignore.case = TRUE) ~ "LOW-STATUS",
                      TRUE ~ "UNKNOWN"
                    )
                  )
                message("Successfully calculated AMR_STATUS from phenotype column: ", found_phenotype_col)
                df_meta$AMR_STATUS_SOURCE <- "PHENOTYPE"
              }
            }, error = function(e) {
              message("Error calculating AMR_STATUS from phenotype: ", e$message)
              message("Proceeding without phenotype-based AMR calculation")
              df_meta$AMR_STATUS_SOURCE <- "NEEDS_GENOTYPE"
            })
          } else {
            message("No AMR phenotype column found in metadata")
            df_meta$AMR_STATUS_SOURCE <- "NEEDS_GENOTYPE"
          }
        }   
        # Filter private metadata to only isolates that Pathogenwatch actually analysed: Same logic as the individual upload path - see that block for the full explanation.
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
        if (filter_result$n_removed > 0) {
          showNotification(
            paste0(
              filter_result$n_removed,
              " isolate(s) in your metadata file were not found in any Pathogenwatch ",
              "analysis output and have been excluded from the report. This is usually ",
              "because Pathogenwatch excluded them during QC (e.g. >1000 contigs). ",
              "Excluded: ", paste(filter_result$removed, collapse = ", ")
            ),
            type  = "warning",
            duration = 15
          )
        }
        # store updated metadata with AMR status.
        values$df_metadata <- df_meta
        showNotification(
          notification_msg,
          type = "message",
          duration = 10  
        )
      }
      # show success notification w/ summary.
      matched_count <- length(classified$matched)
      unmatched_count <- length(classified$unmatched)
      success_msg <- paste0(
        "Successfully processed ", matched_count, " files! ",
        if (unmatched_count > 0) {
          paste0(unmatched_count, " files couldn't be automatically classified and will need manual upload.")
        } else {
          "All files were successfully classified!"
        }
      )
      removeNotification("processing")
      showNotification(success_msg, type = "message", duration = 8)
    }, error = function(e) {
      removeNotification("processing")
      showNotification(paste("Error processing multi-file upload:", e$message), type = "error")
      message("Multi-file upload error: ", e$message)
    })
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
  # summary table functions.  ### FIXED - THE PROBLEM HERE IS THAT THE PRIVATE METADATA FILE CONTAINS SAMPLES WHICH MAY NOT HAVE PASSED QC INTERNALLY TO PATHOGENWATCH ###
  summary_table <- reactiveVal(NULL)
    observeEvent(input$generate_summary_table, {
    # basic metadata present?
    if (is.null(values$df_metadata)) {
      showNotification("Please upload and validate files first", type = "error")
      return()
    }
    id <- showNotification("Generating summary table...", duration = NULL, type = "message")
    on.exit(removeNotification(id), add = TRUE)
    # generate summary table.
    tryCatch({
      result_table <- generate_tabular_summary(values)
      summary_table(result_table)
      showNotification("Summary table generated successfully!", type = "message")
    }, error = function(e) {
      showNotification(paste("Error generating table:", e$message), type = "error")
    })
  })
  # render preview.
  output$summary_table_preview <- renderDT({
    req(summary_table())
    datatable(summary_table(),
              options = list(
                pageLength = 10,
                scrollX = TRUE,
                dom = 'ftlip'
              ),
              rownames = FALSE)
  })
  # download handler for CSV export.
  output$download_summary_csv <- downloadHandler(
    filename = function() {
      paste0("genomic_summary_", format(Sys.Date(), "%Y%m%d"), ".csv")
    },
    content = function(file) {
      req(summary_table())
      write.csv(summary_table(), file, row.names = FALSE)
    },
    contentType = "text/csv"
  )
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
    if(report_type == "high") {
      return("<div style='border-left: 4px solid #036A99; padding: 15px; background-color: #f8f9fa;'>
         <h4 style='color: #036A99; margin-top: 0;'>🏛️ HIGH-LEVEL REPORT</h4>
         <h5 style='color: #036A99; margin-top: 15px;'>📋 Report Sections:</h5>
         <ul style='margin-bottom: 15px;'>
           <li><strong>Optional Background:</strong> Provides the user with an opportunity to personalise their introduction</li>
           <li><strong>Executive Summary:</strong> Key genomic findings</li>
           <li><strong>Confidence Assessment:</strong> Reliability of genomic data (Low/Medium/High)</li>
           <li><strong>Geographic Distribution:</strong> Maps showing sample locations</li>
           <li><strong>Drug Resistance Assessment:</strong> Treatment implications based on genomic data</li>
           <li><strong>Public Health Implications:</strong> What the genomic findings may be suggestive of based on the GTFCC definition for cholera</li>
           <li><strong>Optional Interpretations & Conclusions:</strong> Provides the user with an opportunity to add their own conclusions</li>
           <li><strong>Supplementary Details:</strong> Drug resistance status criteria, data quality assessment, and confidence assessment calculation</li>
         </ul>
         </div>")
    } else if(report_type == "executive") {
      return("<div style='border-left: 4px solid #036A99; padding: 15px; background-color: #f8f9fa;'>
         <h4 style='color: #036A99; margin-top: 0;'>🏛 EXECUTIVE SUMMARY REPORT</h4>
         <h5 style='color: #036A99; margin-top: 15px;'>📋 Report Features:</h5>
         <ul style='margin-bottom: 15px;'>
           <li><strong>One-Page Format:</strong> Ultra-concise PDF designed for rapid review</li>
           <li><strong>Key Findings Only:</strong> Essential genomic findings at a glance</li>
           <li><strong>Rooted in GTFCC Definition for Cholera:</strong> Identifies isolates of public health concern</li>
           <li><strong>Professional Layout:</strong> Similar customisation options as high-level report (logo, organisation details)</li>
         </ul>
         <p style='color: #666; font-style: italic;'>Perfect for briefing senior officials or rapid response situations.</p>
         </div>")
    } else if(report_type == "mid") {
      return("<div style='border-left: 4px solid #036A99; padding: 15px; background-color: #f8f9fa;'>
         <h4 style='color: #036A99; margin-top: 0;'>🔬 MID-LEVEL REPORT</h4>
         <h5 style='color: #036A99; margin-top: 15px;'>📋 Report Sections:</h5>
         <ul style='margin-bottom: 15px;'>
           <li><strong>Executive Summary:</strong> Key genomic findings overview</li>
           <li><strong>Integrated Summary Table:</strong> Downloadable data combining all analyses</li>
           <li><strong>Lineage Analysis:</strong> Bacterial identification and classification</li>
           <li><strong>Drug Resistance Profiles:</strong> Interactive heatmaps and detailed AMR analysis</li>
           <li><strong>Virulence Assessment:</strong> Disease-causing factor detection</li>
           <li><strong>Evolutionary Context:</strong> Phylogenetic relationships and transmission patterns</li>
           <li><strong>Geographic Distribution:</strong> Interactive maps with filtering options</li>
           <li><strong>Implications of Findings:</strong> Program and surveillance considerations based on the data</li>
         </ul>
         </div>")
    } else {
      return("<div style='border-left: 4px solid #036A99; padding: 15px; background-color: #f8f9fa;'>
         <h4 style='color: #036A99; margin-top: 0;'>🔬 TECHNICAL REPORT</h4>
         <h5 style='color: #036A99; margin-top: 15px;'>📋 Report Sections:</h5>
         <ul style='margin-bottom: 15px;'>
           <li><strong>Comprehensive Genomic Summary:</strong> Integrated data table with all analysis results</li>
           <li><strong>Quality Control Metrics:</strong> Assembly statistics with color-coded quality indicators</li>
           <li><strong>Complete Typing Analysis:</strong> MLST, serogroup, and lineage determination</li>
           <li><strong>Full AMR Profiles:</strong> Detailed resistance patterns with gene-level information</li>
           <li><strong>Virulence Factor Analysis:</strong> Complete pathogenicity assessment</li>
           <li><strong>Genetic Distance Matrices:</strong> SNP-based clustering and outbreak detection</li>
           <li><strong>Plasmid Detection:</strong> Mobile genetic element identification</li>
           <li><strong>Phylogenetic Analysis:</strong> Evolutionary relationships and contextual placement</li>
           <li><strong>Geographic Distribution:</strong> Comprehensive mapping with metadata</li>
           <li><strong>Methodological References:</strong> Analysis methods and scientific citations</li>
         </ul>
         </div>")
    }
  }
  # dynamic header for PDF report config.
  output$pdf_report_config_header <- renderUI({
    if (input$report_type == "high") {
      h4("High-Level Report Configuration")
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
      # validate file size (limit to 10MB!!).
      if (input$report_header_image$size > 10 * 1024 * 1024) {
        showNotification("Image file too large. Please upload an image smaller than 10MB.", 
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
  # generation status banner.
  output$generation_status_banner <- renderUI({
    if (is.null(input$report_type) || input$report_type == "") {
      div(style = "background-color: #fff3cd; border: 1px solid #ffeaa7; border-radius: 5px; padding: 15px;",
          h4("⚠️ No Report Type Selected"),
          p("Please go back to the 'Report Type' tab and select the type of report you want to generate.")
      )
    } else {
      file_check <- check_required_files(values, input$report_type)
      if (file_check$complete) {
        div(style = "background-color: #d4edda; border: 1px solid #c3e6cb; border-radius: 5px; padding: 15px;",
            h4("✅ Ready to Generate"),
            p("All required files are uploaded and your ", 
              strong(switch(input$report_type,
                            "high" = "High-Level Report",
                            "mid" = "Mid-Level Report", 
                            "technical" = "Technical Report",
                            "executive" = "Executive Report")),
              " is ready to generate.")
        )
      } else {
        div(style = "background-color: #f8d7da; border: 1px solid #f5c6cb; border-radius: 5px; padding: 15px;",
            h4("❌ Missing Required Data"),
            p("Some files are missing for your selected report type. Please check the 'Upload & Preview Files' tab."),
            p(strong("Missing: "), paste(gsub("_", " ", file_check$missing), collapse = ", "))
        )
      }
    }
  })
  # selected report display.
  output$selected_report_display <- renderUI({
    if (is.null(input$report_type) || input$report_type == "") {
      div(class = "audience-info",
          p("⚠️ No report type selected. Please go to the 'Report Type' tab first.")
      )
    } else {
      report_name <- switch(input$report_type,
                            "high" = "🏛 High-Level Report",
                            "mid" = "🔬 Mid-Level Report", 
                            "technical" = "🔬 Technical Report",
                            "executive" = "🏛 Executive Summary Report")
      
      target_audience <- switch(input$report_type,
                                "high" = "Public Health Decision Makers",
                                "mid" = "Laboratory Directors", 
                                "technical" = "Laboratory Analysts",
                                "executive" = "Public Health Decision Makers")
      
      div(style = "background-color: #e7f3ff; border: 1px solid #b3d9ff; border-radius: 5px; padding: 15px; margin-bottom: 15px;",
          h4(report_name, style = "margin-top: 0; color: #036A99;"),
          if(input$report_type == "high" || input$report_type == "executive") "Professional PDF Document" else "Interactive HTML Document")
    }
  })
  # CONFIRM REPORT TYPE.
  observeEvent(input$confirm_report, {
    req(input$report_type)
    # check if all required files for the selected report type are present:
    required_files_check <- check_required_files(values, input$report_type)
    if (required_files_check$complete) {
      values$report_type <- input$report_type
      updateTabItems(session, "sidebarMenu", "generate")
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
    if(input$report_type == "high" || input$report_type == "executive") {
      report_name <- if(input$report_type == "high") "High-level" else "Executive summary"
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
    # copy directly from Images directory if  exists (inclusing all logos).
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
    if (file.exists("header.tex")) {
      file.copy("header.tex", file.path(output_dir, "header.tex"), overwrite = TRUE)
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
                            "high" = "high_level_report.Rmd",
                            "mid" = "mid_level_report.Rmd", 
                            "technical" = "technical_report.Rmd",
                            "executive" = "executive_summary_report.Rmd")
    template_file <- get_template_path(template_name)
    if (is.null(template_file) || !file.exists(template_file)) {
      error_msg <- paste("Template file not found. Searched in multiple locations including:", 
                         file.path(getwd(), "report_templates", template_name))
      values$error_message <- error_msg
      output$generate_status <- renderText(error_msg)
      showNotification(error_msg, type = "error", duration = 10)
      shinyjs::enable("generate_report")
      updateActionButton(session, "generate_report", label = "Generate Report")
      return()
    }
    # create output file.
    output_format <- if(input$report_type == "high" || input$report_type == "executive") {
      "pdf"
    } else {
      if (!is.null(input$download_format) && input$download_format %in% c("html", "pdf")) {
        input$download_format
      } else {
        "html" 
      }
    }
    output_file <- tempfile(fileext = paste0(".", output_format))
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
    # add high-level and executive report specific parameters.
    if (input$report_type == "high" || input$report_type == "executive") {
      params$country_name <- input$country_name
      params$organisation_name <- input$organisation_name
      params$advisor_name <- input$advisor_name
      # executive summary specific parameters.
      if (input$report_type == "executive") {
        params$include_genomic_epi_background <- input$include_genomic_epi_background
        params$additional_observations <- input$exec_additional_observations
      }
      # high-level report custom sections parameters.
      if (input$report_type == "high") {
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
      if (input$report_type == "high" || input$report_type == "executive") {
        # copy  LaTeX header file.
        if (file.exists("header.tex")) {
          file.copy("header.tex", file.path(output_dir, "header.tex"), overwrite = TRUE)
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
      # determine output format based on report type only.
      if(input$report_type == "high") {
        # high-level report ALWAYS uses PDF with lualatex.
        output_format <- "pdf_document"
        latex_engine <- "lualatex"
      } else {
        # technical and mid-level reports ALWAYS use HTML.
        output_format <- "html_document"
        latex_engine <- NULL  # LaTeX Not needed for HTML.
      }
      # SMART LATEX For PDF reports, verify that LaTeX is actually available before attempting to render . TinyTeX should have been installed at Docker build time - we deliberately do not try to install anything here because that requires outbound internet access which wont be available in a container at runtime.
      if (input$report_type == "high" || input$report_type == "executive") {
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
      # for HTML reports, ALSO copy www directory to the template's directory so R Markdown can find images during rendering with self_contained: true.
      if(input$report_type != "high" && input$report_type != "executive") {
        template_dir <- dirname(template_file)
        template_www_dir <- file.path(template_dir, "www")
        if (!dir.exists(template_www_dir)) {
          dir.create(template_www_dir, recursive = TRUE)
        }
        if (dir.exists("www")) {
          img_files <- list.files("www", pattern = "\\.(png|jpg|jpeg|gif|svg)$", 
                                  full.names = TRUE, ignore.case = TRUE)
          for (img in img_files) {
            file.copy(img, file.path(template_www_dir, basename(img)), overwrite = TRUE)
          }
        }
        message("Copied images to template directory for HTML rendering: ", template_www_dir)
      }
      showNotification("Resources copied successfully", type = "message")
      # render call based on the report type.
      if(input$report_type == "high" || input$report_type == "executive") {
        # for high-level and executive reports with LuaLaTeX:
        rmarkdown::render(
          input = template_file,
          output_file = output_file,
          output_format = "pdf_document",
          params = params,
          envir = render_env,
          quiet = FALSE
        )
      } else {
        # for mid and technical reports - ALWAYS use HTML:
        rmarkdown::render(
          input = template_file,
          output_file = output_file,
          output_format = "html_document", 
          params = params,
          envir = render_env,
          quiet = FALSE
        )
      }
      removeNotification("rendering")
      values$report_file <- output_file
      # for high-level and executive reports, we gotta capture the actual PDF output path.
      if(input$report_type == "high" || input$report_type == "executive") {
        # check console output for the actual file path / search for recently created PDFs & try to find the actual PDF in case the reported path is incorrect.
        actual_pdf_path <- values$report_file
        if(!file.exists(actual_pdf_path) || tools::file_ext(actual_pdf_path) != "pdf") {
          message("Searching for actual PDF output file...")
          if(exists("find_latest_pdf")) {
            actual_pdf_path <- find_latest_pdf(tempdir())
            message("Found PDF at: ", actual_pdf_path)
          } else {
            # fallback: try to find PDFs in the temp directory.
            pdf_files <- list.files(path = tempdir(), 
                                    pattern = "\\.pdf$", 
                                    full.names = TRUE,
                                    recursive = FALSE)
            if(length(pdf_files) > 0) {
              # get most recently modified PDF.
              file_info <- file.info(pdf_files)
              most_recent <- rownames(file_info)[which.max(file_info$mtime)]
              actual_pdf_path <- most_recent
              message("Found most recent PDF: ", actual_pdf_path)
            }
          }
        }
        # make sure its accessible.
        if(exists("ensure_accessible_file")) {
          accessible_path <- ensure_accessible_file(actual_pdf_path)
          if(!is.null(accessible_path)) {
            values$report_file <- accessible_path
            message("Using accessible PDF path: ", accessible_path)
          }
        } else {
          values$report_file <- actual_pdf_path
        }
        # verify valid PDF path.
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
          paste0("Report generated successfully! You can now download it from: ", values$report_file)
        } else {
          "Report generation appears to have completed, but the output file cannot be located."
        }
      })
      showNotification("Report generated successfully!", type = "message")
      # update the final_preview output.
      output$final_preview <- renderUI({
        req(values$report_generated)
        req(values$report_file)
        if (input$report_type == "high") {
          tags$div(
            class = "alert alert-success",
            tags$h4("PDF Report Generated Successfully!"),
            tags$p("Your high-level report is ready. You can download it here:"),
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
          # for technical & mid-level reports (HTML!!!).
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
      error_msg <- paste("Error generating report:", e$message, "\n",
                         "Template file:", template_file, "\n",
                         "Parameters provided:", paste(names(params), collapse = ", "))
      values$error_message <- error_msg
      output$generate_status <- renderText(error_msg)
      showNotification(paste("Error generating report:", e$message), type = "error", duration = 10)
      if (input$report_type == "high" && grepl("LaTeX|xelatex|tinytex", e$message, ignore.case = TRUE)) {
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
      pdf_files <- list.files(path = tempdir(), 
                              pattern = "\\.pdf$", 
                              full.names = TRUE,
                              recursive = FALSE)
      if(length(pdf_files) > 0) {
        file_info <- file.info(pdf_files)
        most_recent <- pdf_files[which.max(file_info$mtime)]
        message("Using most recent PDF file: ", most_recent)
        file.copy(most_recent, file)
        showNotification("PDF report ready!", type = "message", duration = 3)
      } else {
        tempReport <- file.path(tempdir(), "pdf_not_found.Rmd")
        writeLines(
          c("---",
            "title: \"PDF Report Not Found\"",
            "output: pdf_document",
            "---",
            "",
            "## PDF Report Not Found",
            "",
            "Please generate the high-level report again. The PDF file could not be located."),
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


# RUN APPLICATION
shinyApp(ui = ui, server = server)


# END OF APP.R #

#######################################################################
