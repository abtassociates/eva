
function(input, output, session) {
  # record_heatmap(target = ".wrapper")
  # track_usage(storage_mode = store_json(path = "logs/"))
  set.seed(12345)
  
  upcoming_maintenance_notification <- HTML("")
  if(nchar(upcoming_maintenance_notification) > 1) {
    showModal(
      modalDialog(
        upcoming_maintenance_notification,
        title = "Upcoming Maintenance",
        easyClose = TRUE
      )
    )
  }
  
  windowSize <- reactiveVal(NULL)
  triggerPlot <- reactiveVal(NULL)
  
  global_mod_vars <- reactiveValues(
    windowSize = NULL,   # updated by windowSize(),
    triggerPlot = NULL,  # updated by triggerPlot(),
    in_demo_mode = NULL, # updated by input$in_demo_mode,
    imported_name = NULL # updated by input$imported$name
  )
  observeEvent(windowSize(),{
    global_mod_vars$windowSize <- windowSize()
  })
  
  observeEvent(input$in_demo_mode, {
    global_mod_vars$in_demo_mode <- input$in_demo_mode
  })
  
  observeEvent(input$imported, {
    if(!is.null(input$imported$name))
      global_mod_vars$imported_name <- input$imported$name
  })
  
  reset_app(session)
  
  # Handle if user arrives from external site
  observe({
    req(session$clientData$url_search != "")
   
    nav_select(id = 'pageid', selected = 'tabGlossary', session = session)
    #parseQueryString(session$clientData$url_search))
  })
  
  # while these seem like they could be "globalized" they have output UI elements
  # and are therefore session based

  source(here("rcode", "server_00_glossary.R"), local = TRUE)
  source(here("rcode", "server_00_changelog.R"), local = TRUE)
  source(here("rcode", "server_00_demo_management.R"), local = TRUE)

  logMetadata(session, "Session started")
  
  # set during initially valid processing stop. Rest of processing stops if invalid
  # FSA is hidden unless initially_valid_import() == 1
  # initially_valid_import <- reactiveVal() 
  
  # in_demo_mode <- reactiveVal(value=FALSE)
  # log when user navigate to a tab
  observe({
    logMetadata(session, paste0("User on ",input$pageid,
                       if_else(isTruthy(input$in_demo_mode), " - DEMO MODE", "")))
  })
  
  
  # Headers -----------------------------------------------------------------
  
  output$headerUpload <-
    headerGeneric(session, "Upload HMIS CSV Export",
                  h4(
                    strong("Export Date: "),
                    format(session$userData$meta_HUDCSV_Export_Date, "%m-%d-%Y at %I:%M %p")
                  ))


  output$headerLocalSettings <- headerGeneric(session, "Edit Local Settings")

  # the reason we split the Project Performance header into two is for shinytest reasons
  # this _supp renderUI needed to be associated with an output in order to make 
  # the HTML <div> id the same each time. Without associating with an output, 
  # the id changed each time and the shinytest would catch the difference and fail
  output$headerProjectDashboard_supp <- renderUI({ 
    req(session$userData$valid_file() == 1)
    organization <- session$userData$Project0 %>%
      fsubset(ProjectID == input$currentProviderList) %>%
      pull(OrganizationName)
    
    project_name <- session$userData$Project0 %>%
      fsubset(ProjectID == input$currentProviderList) %>%
      pull(ProjectName)
    
    h4(organization, "|", project_name)
  })
  
  output$headerProjectDashboard <- headerGeneric(session, "Project Dashboard Report",
                                             htmlOutput("headerProjectDashboard_supp"))
  
  output$headerPDDE <- headerGeneric(session, "Project Descriptor Data Elements Checker")
  
  output$headerSystemDQ <- headerGeneric(session, "System-level Data Quality")
  
  output$headerDQOrg_supp <- renderUI({ 
    req(session$userData$valid_file() == 1)
    
    h4(input$orgList)
  })
  output$headerDataQuality <- headerGeneric(session, "Organization-level Data Quality",
                                            htmlOutput("headerDQOrg_supp"))
  
  output$headerDQExport <- headerGeneric(session, "Data Quality Export Interface")
  
  output$headerSystemOverview <- headerGeneric(session, "System Overview")

  output$headerSystemExit <- headerGeneric(session, "System Exits")
  
  output$headerUnsheltered <- headerGeneric(session, "Unsheltered Homelessness")
  
  # output$headerUtilization <- renderUI({
  #   list(h2("Bed and Unit Utilization"),
  #        h4(input$providerListUtilization),
  #        h4(format(ymd(
  #          input$utilizationDate
  #        ), "%B %Y"))
  #        )
  # })
  
  # output$headerExitsToPH <- renderUI({
  #   req(session$userData$valid_file() == 1)
  #   ReportStart <- format.Date(input$ExitsToPHDateRange[1], "%B %d, %Y")
  #   ReportEnd <- format.Date(input$ExitsToPHDateRange[2], "%B %d, %Y")
  #   
  #   list(h2("Successful Placement Detail"),
  #        h4(input$ExitsToPHProjectList),
  #        h4(paste(
  #          ReportStart,
  #          "to",
  #          ReportEnd
  #        )))
  # })
  
  # Detect user clicking to go to upload page -------------------------------
  observeEvent(input$Go_to_upload, {
    nav_select(id = "pageid", selected = "tabUpload", session = session)
  }) 
  
  # Timeout detection ---------------------
  observeEvent(input$timeOut, {
    logMetadata(session, "Timed out")
    session$reload()
  })
  
  source(here("rcode", "server_01_upload.R"), local=TRUE)
  
  source(here("rcode", "server_03_file_structure_analysis.R"), local = TRUE)
  
  source(here("rcode", "server_05_data_quality.R"), local = TRUE)
  
  source(here("rcode", "server_06_project_dashboard.R"), local = TRUE)
  source(here("rcode", "server_06_project_dashboard_metrics.R"), local = TRUE)
  
  source(here("rcode", "server_07.0_system_performance.R"), local = TRUE)
  source(here("rcode", "server_07.0_system_performance_export.R"), local=TRUE)
  source(here("rcode", "server_07.0_system_performance_validations.R"), local=TRUE)
  source(here("rcode", "server_07.0.1_system_performance_demographics.R"), local=TRUE)
  source(here("rcode", "server_07.1_system_overview.R"), local = TRUE)
  source(here("rcode", "server_07.1.1_syso_status.R"), local = TRUE)
  source(here("rcode", "server_07.1.2_syso_inflow_outflow.R"), local = TRUE)
  source(here("rcode", "server_07.1.3_syso_composition.R"), local = TRUE)
  source(here("rcode", "server_07.2_system_exits.R"), local = TRUE)
  source(here("rcode", "server_07.2.1_syse_types.R"), local = TRUE)
  source(here("rcode", "server_07.2.2_syse_time.R"), local = TRUE)
  source(here("rcode", "server_07.2.3_syse_subpop.R"), local = TRUE)
  source(here("rcode", "server_07.2.4_syse_phd.R"), local = TRUE)
  
  
  unsh_mod_outputs <- mod_unsheltered_server(id='unsh', global_mod_vars)
  
  # Handle session end --------------------------------------------------------
  session$onSessionEnded(function(){
    gc()
    cat(paste0("Session ", session$token, " ended at ", Sys.time()))
    logMetadata(session, "Session Ended")
  })
}
