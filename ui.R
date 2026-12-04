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
      menuItem(" 1. Upload & Preview Files", tabName = "upload", icon = icon("upload")),
      menuItem(" 2. Select Report Type", tabName = "report", icon = icon("file-alt")),
      menuItem(" 3. Generate Report", tabName = "generate", icon = icon("chart-bar")),
      menuItem(" User Handbook", tabName = "instructions", icon = icon("book")),
      selected = "upload"
    )
  ),
  dashboardBody(
    useShinyjs(),
    use_theme(my_theme),
    tags$head(
      tags$meta(name = "simplecookie_policy", content = "https://www.sanger.ac.uk/policies/cookies/"),
      tags$link(rel = "stylesheet", href = "zxtm/cookies-min.css", type = "text/css"),
      tags$script(async = NA, src = "/zxtm/piwik2.js"),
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
        /* site footer */
        .vib-footer {
          display: flex;
          flex-wrap: wrap;
          justify-content: space-between;
          align-items: center;
          gap: 15px;
          margin: 30px -15px -15px -15px;
          padding: 15px 25px 45px 25px;
          background-color: #ffffff;
          border-top: 4px solid #036A99;
          color: #555;
          font-size: 0.95em;
        }
        /* extra room for the full cookie banner */
        body:has(#cookie-policy.full) .vib-footer {
          padding-bottom: 80px;
        }
        .vib-footer-logos {
          display: flex;
          flex-wrap: wrap;
          align-items: center;
          gap: 30px;
        }
        .vib-footer img {
          height: 55px;
          width: auto;
        }
        .vib-footer-note {
          display: flex;
          flex-wrap: wrap;
          justify-content: space-between;
          gap: 10px;
          flex-basis: 100%;
          padding-top: 10px;
          border-top: 1px solid #e5e5e5;
          color: #777;
          font-size: 0.9em;
        }
        .vib-footer-contacts {
          text-align: right;
          line-height: 1.6;
        }
        .vib-footer-contacts a,
        .vib-footer-note a {
          color: #71319D;
        }
        /* important information, terms of use and privacy notice links - one per line */
        .vib-footer-legal {
          display: flex;
          flex-direction: column;
          align-items: flex-end;
          gap: 2px;
        }
        /* Sanger cookie banner */
        #cookie-policy.full {
          background-color: #F3E8FF;
          border-top: 3px solid #71319D;
          color: #333;
          text-align: center;
          font-size: 14px;
        }
        #cookie-policy.full p {
          margin: 8px 0;
        }
        #cookie-options {
          background-color: #F3E8FF;
          border-left: 3px solid #71319D;
        }
        #cookie-options a {
          color: #71319D;
        }
        #cookie-options th {
          background-color: #036A99;
        }
        #cookie-options button,
        #cookie-policy button {
          background-color: #71319D;
        }
        #cookie-options button:hover,
        #cookie-policy button:hover {
          background-color: #4B176A;
        }
        button#cookie-close {
          background-color: #666;
        }
        /* important information box shown on startup */
        .modal-content {
          border-radius: 6px;
          overflow: hidden;
        }
        .modal-header {
          background-color: #036A99;
          color: white;
        }
        .modal-title {
          font-weight: bold;
        }
        .modal-footer .terms-confirm {
          text-align: left;
          margin-bottom: 10px;
        }
        .modal-footer .btn-default {
          background-color: #71319D;
          border-color: #4B176A;
          color: white;
          min-width: 80px;
        }
        .modal-footer .btn-default:hover,
        .modal-footer .btn-default:focus {
          background-color: #4B176A;
          color: white;
        }
        /* shown when a session is closed for inactivity */
        #idle-timeout-message {
          position: fixed;
          top: 30%;
          left: 50%;
          transform: translateX(-50%);
          z-index: 100000;
          max-width: 500px;
          padding: 20px 25px;
          background-color: #ffffff;
          border-top: 4px solid #036A99;
          border-radius: 5px;
          box-shadow: 0 4px 20px rgba(0,0,0,0.3);
          text-align: center;
        }
      "))
    ),
    tabItems(
      tabItem(
        tabName = "upload",
        div(class = "welcome-banner",
            h3("🧬 Welcome to VibReport"),
            p("Transform your Pathogenwatch genomic analysis into clear, actionable reports for public health decision-making."),
            p(HTML("<strong>For public health scientists: </strong>Upload your Pathogenwatch (last tested on v96) genomic analysis files to create professional reports tailored for different audiences. If there is a bug, feature request, or documentation needed, please file an issue <a href='https://github.com/evannaughton/VibReport/issues' target='_blank' style='color: #F3E8FF;'>here.</a>"))
        ),
        div(style = "background-color: #036A99; color: white; display: inline-block; padding: 10px 24px; border-radius: 24px; font-weight: bold; font-size: 1.4em; margin-bottom: 15px;", "STEP 1 OF 3 · UPLOAD YOUR DATA"),
        div(class = "alert alert-warning", style = "margin-bottom: 15px;",
            p(HTML("<strong>&#9888;&#65039; Data Privacy Notice:</strong> The data you upload is only held within the application while launched (i.e. no data is stored in the application). However, please do not upload any patient-identifiable information to VibReport &mdash; this includes patient names, home addresses, dates of birth, medical information, or any other identifiable information or direct identifiers. Only upload de-identified/anonymised isolate and epidemiological data. Ensuring uploaded data is properly de-identified before upload is the uploader's responsibility."))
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
              title = "File Upload",
              p(HTML("Drag and drop your Pathogenwatch (last tested on v96) analysis files — all at once, or <strong>one at a time</strong>, in any order. Every drop (or use of the <strong>Browse Files...</strong> button below) is automatically sorted into the correct category, and your files build up here as you go. <strong>For the isolate metadata file, use your private metadata CSV file</strong> (typically named <code>private_metadata.csv</code>) rather than the <code>Metadata.csv</code> downloaded directly from Pathogenwatch. Your private metadata file should contain the latitude and longitude columns needed for mapping. The contextual collection metadata will be automatically recognised by its <code>Metadata.csv</code> filename format and does not need renaming.")),
              div(class = "multi-dropzone",
                  fileInput("multi_file_upload",
                            label = div(class = "dropzone-content",
                                        h4("📁 Drop Files Here"),
                                        p("Drop all of your files together, or just one at a time - whatever suits you"),
                                        tags$small("Supports .csv and .nwk files")),
                            multiple = TRUE,
                            accept = c(".csv", ".nwk"),
                            buttonLabel = "Browse Files...",
                            placeholder = "No files selected"
                  )
              ),
              uiOutput("dropzone_status")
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
        ),
        fluidRow(
          column(12,
                 div(style = "text-align: right; margin-top: 10px;",
                     actionButton("continue_to_report", "Continue to Select Report Type →",
                                  class = "btn-primary", style = "padding: 10px 20px; font-size: 15px;")
                 )
          )
        )
      ),
      tabItem(
        tabName = "report",
        div(style = "background-color: #036A99; color: white; display: inline-block; padding: 10px 24px; border-radius: 24px; font-weight: bold; font-size: 1.4em; margin-bottom: 15px;", "STEP 2 OF 3 · SELECT REPORT TYPE"),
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
                         h4("🏛️ Public Health Decision Makers - Detailed Level 3 Report"),
                         p(strong("They may be: "), "Ministers, policy officials, national/international outbreak coordinators"),
                         p(strong("They may need: "), "Executive summaries, actionable language, confidence system, clear implications based on data, supplementary information"),
                         p(strong("👉 Choose: "), span("PDF Level 3 Report", style = "color: #036A99; font-weight: bold;"))
                     )
              ),
              column(3,
                     div(class = "report-audience",
                         h4("🔬 Laboratory Directors"),
                         p(strong("They may be: "), "Lab managers, senior scientists, local/regional surveillance coordinators"),
                         p(strong("They need: "), "Analysis summary, some technical details, clear implications based on data"),
                         p(strong("👉 Choose: "), span("HTML Level 2 Report", style = "color: #036A99; font-weight: bold;"))
                     )
              ),
              column(3,
                     div(class = "report-audience",
                         h4("🔬 Laboratory Analysts"),
                         p(strong("They may be: "), "Bioinformaticians, laboratory technicians, research scientists, public health scientists"),
                         p(strong("They need: "), "Complete technical analysis and methods"),
                         p(strong("👉 Choose: "), span("HTML Level 1 Report", style = "color: #036A99; font-weight: bold;"))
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
                                  "HTML Level 1 Report" = "level1",
                                  "HTML Level 2 Report" = "level2",
                                  "PDF Level 3 Report" = "level3",
                                  "PDF Executive Summary Report" = "executive"
                                ),
                                selected = "level1"
                   ),
                   conditionalPanel(
                     condition = "input.report_type == 'level3' || input.report_type == 'executive'",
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
                       # optional custom sections:ONLY for Level 3 Reports.
                       conditionalPanel(
                         condition = "input.report_type == 'level3'",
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
                           helpText("These details will be used to personalise the level 3 report.")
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
                           helpText("Add your own observations such as closest relatives from phylogenetic analysis or public health recommendations. If there are samples that do not meet the GTFCC definition for cholera (non-7PET or lacking cholera toxin genes), you may wish to note them here along with any recommended follow-up actions."),
                           # length warning - this free text is the only thing that can push the one-page executive summary onto a second page.
                           div(style = "background-color: #fff8e1; border-left: 4px solid #ffc107; padding: 8px 12px; margin-bottom: 8px; font-size: 0.9em;",
                               tags$strong("Keep this to about 250 characters (2-3 short sentences)."), " This report is designed to fit on a single A4 page, and longer notes will push it onto a second page. For anything more detailed, use the Level 1-3 reports."),
                           tags$textarea(
                             id = "exec_additional_observations",
                             placeholder = "e.g., 'Closest relatives: Bangladesh 2022 outbreak strains (3-5 SNPs). Follow-up sampling requested from the affected districts.'",
                             rows = 3,
                             style = "width: 100%; resize: vertical;"
                           ),
                           # live character count for the guidance above. Turns red past 300, where the second page starts.
                           div(style = "font-size: 0.85em; color: #666; margin-top: 4px;",
                               tags$span(id = "exec_obs_count", "0"),
                               " characters used (about 250 keeps the report to one page)"),
                           tags$script(HTML("
                             (function() {
                               var box = document.getElementById('exec_additional_observations');
                               var out = document.getElementById('exec_obs_count');
                               if (!box || !out) return;
                               var update = function() {
                                 var n = box.value.length;
                                 out.textContent = n;
                                 out.style.color = (n > 300) ? '#c0392b' : '#666';
                                 out.style.fontWeight = (n > 300) ? 'bold' : 'normal';
                               };
                               box.addEventListener('input', update);
                               update();
                             })();
                           ")),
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
                       )
                     )
                   ),
                   br(),
                   actionButton("confirm_report", "Confirm Report Type & Continue →", class = "btn-primary", style = "width: 100%;")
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
        div(style = "background-color: #036A99; color: white; display: inline-block; padding: 10px 24px; border-radius: 24px; font-weight: bold; font-size: 1.4em; margin-bottom: 15px;", "STEP 3 OF 3 · GENERATE REPORT"),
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
                             value = "Cholera Genomic Report",
                             placeholder = "Enter a descriptive title for your report"),
                   helpText("This title will appear on the cover page and throughout your report."),
                   dateInput("report_date", 
                             "📆️ Report Date:", 
                             value = Sys.Date()),
                   helpText("The date that will appear on your report."),
                   conditionalPanel(
                     condition = "input.report_type != 'level3' && input.report_type != 'executive'",
                     div(class = "audience-info",
                         p(strong("📄 Format: "), "Level 1 and Level 2 reports are generated as interactive HTML documents."),
                         p("HTML format provides an explorative experience with interactive charts, tables, and detailed analysis.")
                     )
                   ),
                   conditionalPanel(
                     condition = "input.report_type == 'level3'",
                     div(class = "audience-info",
                         p(strong("📄 Format: "), "Level 3 reports are generated as professional PDF documents.")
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
                                onclick = "this.disabled = true; var lbl = this.querySelector('.action-label'); if (lbl) { lbl.textContent = 'Generating...'; } else { this.innerText = 'Generating...'; } Shiny.setInputValue('generating', true, {priority: 'event'})"),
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
      ),
      # the handbook is generated from docs/*.docx by tools/build_manual.sh - edit the Word file & rerun that script to update this tab. 
      tabItem(
        tabName = "instructions",
        div(class = "welcome-banner",
            h3("📖 User Handbook"),
            p("A step-by-step guide to generating your input files in Pathogenwatch and producing reports in VibReport.")
        ),
        # PDF download, copied into www/ by tools/build_manual.sh. 
        if (file.exists(file.path("www", "VibReport_User_Handbook.pdf"))) {
          div(style = "margin: 0 0 12px 0;",
              tags$a(
                href = "VibReport_User_Handbook.pdf",
                download = "VibReport_User_Handbook.pdf",
                target = "_blank",
                class = "btn btn-primary",
                icon("file-pdf"),
                " Download the handbook as a PDF"
              ),
              tags$span(
                style = "margin-left: 10px; color: #666; font-size: 0.9em;",
                sprintf("(%.1f MB)",
                        file.size(file.path("www", "VibReport_User_Handbook.pdf")) / 1048576)
              )
          )
        },
        if (file.exists(file.path("www", "manual.html"))) {
          tags$iframe(
            src = paste0("manual.html?v=",
                         as.integer(file.mtime(file.path("www", "manual.html")))),
            loading = "lazy",
            title = "VibReport User Handbook",
            style = "width:100%; height:85vh; border:1px solid #ddd; border-radius:5px; background:#fff;"
          )
        } else {
          # only reachable if the app is deployed without running tools/build_manual.sh first.
          div(class = "audience-info",
              h4(strong("Handbook not available")),
              p("www/manual.html has not been generated. Run ./tools/build_manual.sh from the app root to build it from the Word handbook in docs/."),
              p("The handbook is also available in:"),
              tags$ul(
                tags$li(HTML("The VibReport GitHub repository - <a href='https://github.com/evannaughton/VibReport' target='_blank'>github.com/evannaughton/VibReport</a>")),
                tags$li("The Supplementary Materials accompanying the VibReport manuscript")
              )
          )
        }
      )
    ),
    # site footer.
    tags$footer(
      class = "vib-footer",
      div(class = "vib-footer-logos",
          tags$a(
            href = "https://www.sanger.ac.uk/",
            target = "_blank",
            tags$img(
              alt = "Wellcome Sanger Institute",
              src = "sanger/wellcome_sanger_institute_logo.svg",
              title = "Wellcome Sanger Institute"
            )
          ),
          tags$a(
            href = "https://www.tcd.ie/",
            target = "_blank",
            tags$img(
              alt = "Trinity College Dublin",
              src = "trinity/trinity_college_dublin_logo.png",
              title = "Trinity College Dublin"
            )
          )
      ),
      div(class = "vib-footer-contacts",
          strong("Contact"), br(),
          "Evan P. Naughton - ", tags$a(href = "mailto:evnaught@tcd.ie", "evnaught@tcd.ie"), br(),
          "Matthew J. Dorman - ", tags$a(href = "mailto:dormanmj@tcd.ie", "dormanmj@tcd.ie")
      ),
      div(class = "vib-footer-note",
          div(
            span("VibReport was partially developed at the University of Galway, Ireland"), br(),
            span("VibReport was funded, in whole or in part, by the Gates Foundation [INV-064423] and core Wellcome funding to the Wellcome Sanger Institute [220540/Z/20/A].")
          ),
          div(class = "vib-footer-legal",
              actionLink("show_terms", "Important information"),
              tags$a(href = "https://www.sanger.ac.uk/terms-of-use/", target = "_blank", "Terms of use"),
              tags$a(href = "https://www.sanger.ac.uk/privacynotices/privacy/", target = "_blank", "Privacy notice")))
    ),
    # SANGER COOKIE CONSENT.
    tags$script(HTML(sprintf(
      "(function () {
        var id = '%s';
        if (document.cookie.indexOf('VibReportStart=' + id) === -1) {
          document.cookie = 'CookiePolicy=; expires=Thu, 01 Jan 1970 00:00:00 GMT; path=/';
          document.cookie = 'VibReportStart=' + id + '; path=/; SameSite=Lax';
        }
      })();",
      APP_START_ID
    ))),
    tags$script(type = "text/javascript", src = "zxtm/cookies-gcc.js"),
    #IDLE TIMEOUT: this tells the server -at most once a minute- that the user is active, so it can close forgotten sessions (see the server.R).
    tags$script(HTML(
      "(function () {
        var lastSent = 0;
        function activity() {
          var now = Date.now();
          if (now - lastSent < 60000 || !window.Shiny || !Shiny.setInputValue) return;
          lastSent = now;
          Shiny.setInputValue('user_activity', now, {priority: 'event'});
        }
        var events = ['mousemove', 'mousedown', 'keydown', 'wheel', 'scroll', 'touchstart'];
        function listen(doc) {
          events.forEach(function (e) { doc.addEventListener(e, activity, {passive: true, capture: true}); });
        }
        listen(document);
        document.addEventListener('load', function (e) {
          if (e.target.tagName !== 'IFRAME') return;
          try { listen(e.target.contentDocument); } catch (err) {}
        }, true);
        Shiny.addCustomMessageHandler('vibreport_idle_timeout', function (msg) {
          var box = document.createElement('div');
          box.id = 'idle-timeout-message';
          box.innerHTML = '<h4><strong>Session closed</strong></h4>' +
            '<p>This session was closed after ' + msg.minutes + ' minutes of inactivity, and any uploaded files and generated reports have been cleared.</p>' +
            '<button class=\"btn btn-primary\" onclick=\"location.reload()\">Start a new session</button>';
          document.body.appendChild(box);
        });
      })();"
    ))
  )
)


#####################
#### END OF UI.R ####
#####################
