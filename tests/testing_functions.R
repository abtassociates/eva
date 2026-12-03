library(glue)
customDownload <- function(app, downloadHandler, fname) {
  print(paste("downloading", downloadHandler))
  app$get_download(downloadHandler, fname)
  file.remove(fname)
}

generate_shinytest2_app <- function(test_script_name) {
  app <- AppDriver$new(
    variant = platform_variant(), 
    name = test_script_name, 
    seed = 12345,
    screenshot_args = FALSE,
    expect_values_screenshot_args = FALSE,
    load_timeout = 5e+05,
    width = 1920,
    height = 1080,
    options = list(
      shiny.testmode = TRUE
    ))
  
  return(app)
}

teardown_shinytest2_app <- function(app) {
  try(app$get_chromote_session()$close(), silent = TRUE)
  try(app$stop(), silent = TRUE)
  gc(full = TRUE)
}

initially_invalid_test_script <- function(test_script_name, test_dataset) {
  test_that(paste0("{shinytest2} recording: ",test_script_name), {
    print(paste0("Running ",test_script_name))
    
    app <- generate_shinytest2_app(test_script_name)
    on.exit(teardown_shinytest2_app(app), add = TRUE)
    
    app$set_window_size(width = 1920, height = 1080)
    app$set_inputs(Go_to_upload = "click")
    app$wait_for_idle(timeout = 2e+05)
    app$upload_file(imported = here(test_dataset))
    app$wait_for_idle(timeout = 1e+06)
    customDownload(app, "downloadFileStructureAnalysis","File-Structure-Analysis-Download")
    app$expect_values()
    
    app$set_inputs(pageid = "tabProjectDashboard")
    app$wait_for_idle(timeout = 1e+06)
    app$set_inputs(project_dashboard_cc_subtabs = '<h5>Detail</h5>')
    app$wait_for_idle(timeout = 1e+06)
    app$expect_values()
    
    #app$set_inputs(sidebarItemExpanded = "AssessDataQuality")
    app$set_inputs(pageid = "tabPDDE")
    app$wait_for_idle(timeout = 1e+06)
    app$set_inputs(pdde_subtabs = "<h4>Guidance</h4>")
    app$wait_for_idle(timeout = 1e+06)
    app$expect_values()
    
    app$set_inputs(pageid = "tabDQSystem")
    app$wait_for_idle(timeout = 1e+06)
    app$set_inputs(tabDQSystem_subtabs = "<h4>High Priority Errors</h4>")
    app$wait_for_idle(timeout = 1e+06)
    app$set_inputs(hp_errors_dqsystem_subtabs = "<h5>Top Organizations</h5>")
    app$wait_for_idle(timeout = 1e+06)
    app$set_inputs(tabDQSystem_subtabs = "<h4>General Errors</h4>")
    app$wait_for_idle(timeout = 1e+06)
    app$set_inputs(g_errors_dqsystem_subtabs = "<h5>Top Organizations</h5>")
    app$wait_for_idle(timeout = 1e+06)
    app$set_inputs(tabDQSystem_subtabs = "<h4>Warnings</h4>")
    app$wait_for_idle(timeout = 1e+06)
    app$set_inputs(warnings_dqsystem_subtabs = "<h5>Top Organizations</h5>")
    app$expect_values()
    
    app$set_inputs(pageid = "tabDQOrg")
    app$wait_for_idle(timeout = 1e+06)
    app$set_inputs(tabDQOrg_subtabs = "<h4>High Priority Errors</h4>")
    app$wait_for_idle(timeout = 1e+06)
    app$set_inputs(hp_errors_dqorg_subtabs = "<h5>Top Projects</h5>")
    app$wait_for_idle(timeout = 1e+06)
    app$set_inputs(tabDQOrg_subtabs = "<h4>General Errors</h4>")
    app$wait_for_idle(timeout = 1e+06)
    app$set_inputs(g_errors_dqorg_subtabs = "<h5>Top Projects</h5>")
    app$wait_for_idle(timeout = 1e+06)
    app$set_inputs(tabDQOrg_subtabs = "<h4>Warnings</h4>")
    app$wait_for_idle(timeout = 1e+06)
    app$set_inputs(warnings_dqorg_subtabs = "<h5>Top Projects</h5>")
    app$wait_for_idle(timeout = 1e+06)
    app$set_inputs(dq_summary_subtabs = "<h4>Data Quality Guidance</h4>")
    app$wait_for_idle(timeout = 1e+06)
    app$expect_values()
  })
}

handle_helper_data <- function(app, test_script_name, datasetname) {
  helper_data_dir <- here(glue("tests/helper_data/{gsub('test-','',test_script_name)}"))
  # print(paste0("helper data folder = ", helper_data_dir))
  if(!dir.exists(helper_data_dir)) {
    print("creating helper data folder")
    dir.create(helper_data_dir)
  }
  
  old_path <- glue("{helper_data_dir}/{datasetname}.csv")
  new_path <- gsub(".csv", ".new.csv", old_path)
  
  new_df <- app$get_value(export=datasetname)
  
  if(is.null(new_df)) return(NULL)
  
  new_df <- as.data.table(new_df)
  fwrite(new_df, file = new_path)
  
  # if no csv yet, create one at the original filepath
  if(!file.exists(old_path)) {
    message(glue("A csv for {datasetname} does not yet exist. Creating one now!"))
    fwrite(new_df, file = old_path)
    file.remove(new_path)
  } 
  else {
    # otherwise, if new and old are different warn user
    if(!identical(fread(old_path), fread(new_path))) {
      warning(
        paste0(
          "Difference detected in ",
          datasetname,
          ". Use snapshot_review to visualize diff."
        )
      )
      fwrite(new_df, file = new_path)
    } 
    # otherwise, remove the new one
    else {
      file.remove(new_path)
    }
  }
}

inputs_no_bindings <- function(DTs=NULL, plotlys=NULL, htmlWidgets=NULL) {
  DT_suffixes <- c(
    "_cell_clicked",
    "_cells_selected",
    "_columns_selected",
    "_rows_current",
    "_rows_all",
    "_rows_selected",
    "_search",
    "_search_columns",
    "_state"
  )
  
  plotly_suffixes <- NULL
  htmlWidget_suffixes <- NULL
  
  combine_with_suffixes <- function(strings, suffixes) {
    if (is.null(strings) || is.null(suffixes)) return(character(0)) 
    c(outer(strings, suffixes, paste0))
  }
  
  c(
    combine_with_suffixes(DTs, DT_suffixes),
    combine_with_suffixes(plotlys, plotly_suffixes),
    combine_with_suffixes(htmlWidgets, htmlWidget_suffixes)
  )
}


main_test_script <- function(test_script_name = "main-valid", test_dataset = "tests/temp/FY26-test-main-valid.zip",
                             run_system_exits = FALSE) {
  non_download_exports <- c()
  
  helper_datasets <- c(
    "non_ascii_files_detail", 
    "client_count_download_detail", 
    "dq_main",
    "pdde_main",
    "period_data",
    "sys_comp_df",
    "dq_overlaps"
  )
  # if(Sys.info()["sysname"] != "ubuntu")
  #   helper_datasets <- c(helper_datasets, "client_level_export_details")
  # 
  is_gha <- Sys.info()["user"] == "runner"
  if(!is_gha)
    helper_datasets <- c(helper_datasets, "client_level_export_details")
  
  
  test_that(paste0("{shinytest2} recording: ",test_script_name), {
    print(paste0("Running ",test_script_name))
    testthat::local_edition(3)
    
    app <- generate_shinytest2_app(test_script_name)
    on.exit(teardown_shinytest2_app(app), add = TRUE)
    
    print(paste0("About to click in ",test_script_name))
    
    app$set_inputs(Go_to_upload = "click")
    app$wait_for_idle(timeout = 2e+05)
    app$upload_file(imported = here(test_dataset))
    
    print(paste0("Just uploaded in ", test_script_name))
    app$wait_for_idle(timeout = 1e+06)
    app$click(selector="#shiny-modal .btn-default")
    app$expect_values(name="just-uploaded", input=TRUE, output=TRUE)
    
    app$wait_for_idle(timeout = 1e+06)
    
    app$run_js("$('#downloadImpermissibleCharacterDetail').css('visibility', 'visible');")
    customDownload(app, "downloadImpermissibleCharacterDetail", "Impermissible-Character-Detail.xlsx")
    
    app$set_inputs(pageid = "tabProjectDashboard")
    app$wait_for_idle(timeout = 1e+06)
    #app$set_inputs(client_count_subtabs = "<h4>Client Counts</h4>")
    #app$wait_for_idle(timeout = 1e+06)
    app$set_inputs(project_dashboard_cc_subtabs = '<h5>Detail</h5>')
    app$wait_for_idle(timeout = 1e+06)
    app$set_inputs(project_dashboard_subtabs = "<h4>Timeliness</h4>")
    app$wait_for_idle(timeout = 1e+06)
    app$expect_values(
      name = "client-count",
      input = c(
        "currentProviderList",
        "dateRangeCount",
        inputs_no_bindings(DTs = c("clientCountData", "clientCountSummary"))
      ),
      output = c(
        "headerProjectDashboard",
        "headerProjectDashboard_supp",
        "clientCountData",
        "clientCountSummary",
        "timelinessTable",
        "downloadProjectDashboardReportButton"
      )
    )
    
    
    #app$set_inputs(sidebarItemExpanded = "AssessDataQuality")
    app$set_inputs(pageid = "tabPDDE")
    app$wait_for_idle(timeout = 1e+06)
    app$set_inputs(pdde_subtabs = "<h4>Guidance</h4>")
    app$wait_for_idle(timeout = 1e+06)
    app$expect_values(
      name = "pdde",
      input = c(
        "pageid",
        inputs_no_bindings(DTs = c("pdde_guidance_summary", "pdde_summary_table"))
      ),
      output = c(
        "headerPDDE",
        "pdde_guidance_summary",
        "pdde_summary_table",
        "downloadPDDEReportButton"
      )
    )
    
    app$set_inputs(pageid = "tabDQSystem")
    app$wait_for_idle(timeout = 1e+06)
    # not needed right now as this is the default subtab
    #app$set_inputs(tabDQSystem_subtabs = "High Priority Errors")
    app$wait_for_idle(timeout = 1e+06)
    app$set_inputs(hp_errors_dqsystem_subtabs = "<h5>Top Organizations</h5>")
    app$wait_for_idle(timeout = 1e+06)
    app$set_inputs(tabDQSystem_subtabs = "<h4>General Errors</h4>")
    app$wait_for_idle(timeout = 1e+06)
    app$set_inputs(g_errors_dqsystem_subtabs = "<h5>Top Organizations</h5>")
    app$wait_for_idle(timeout = 1e+06)
    app$set_inputs(tabDQSystem_subtabs = "<h4>Warnings</h4>")
    app$wait_for_idle(timeout = 1e+06)
    app$set_inputs(warnings_dqsystem_subtabs = "<h5>Top Organizations</h5>")
    app$expect_values(
      name = "dq-system",
      input = c(
        #"sidebarCollapsed",
        #"sidebarItemExpanded",
        "pageid"
      ),
      output = c(
        "headerSystemDQ",
        "sysDQErrorByIssue",
        "sysDQErrorByIssue_ui",
        "sysDQHighPriorityByIssue",
        "sysDQHighPriorityByIssue_ui",
        "sysDQWarningByIssue",
        "sysDQWarningByIssue_ui",
        "sysDQErrorByProject",
        "sysDQErrorByProject_ui",
        "sysDQHighPriorityByProject",
        "sysDQHighPriorityByProject_ui",
        "sysDQWarningByProject",
        "sysDQWarningByProject_ui",
        "downloadSystemDQReportButton"
      )
    )
    
    non_download_dq_org_exports <- c(
      "dq_org_guidance_summary",
      "dq_organization_summary_table"
    )
    
    app$set_inputs(pageid = "tabDQOrg")
    app$wait_for_idle(timeout = 1e+06)
    # not needed right now as this is the default subtab
    #app$set_inputs(tabDQOrg_subtabs = "High Priority Errors")
    app$wait_for_idle(timeout = 1e+06)
    app$set_inputs(hp_errors_dqorg_subtabs = "<h5>Top Projects</h5>")
    app$wait_for_idle(timeout = 1e+06)
    app$set_inputs(tabDQOrg_subtabs = "<h4>General Errors</h4>")
    app$wait_for_idle(timeout = 1e+06)
    app$set_inputs(g_errors_dqorg_subtabs = "<h5>Top Projects</h5>")
    app$wait_for_idle(timeout = 1e+06)
    app$set_inputs(tabDQOrg_subtabs = "<h4>Warnings</h4>")
    app$wait_for_idle(timeout = 1e+06)
    app$set_inputs(warnings_dqorg_subtabs = "<h5>Top Projects</h5>")
    app$wait_for_idle(timeout = 1e+06)
    app$set_inputs(dq_summary_subtabs = "<h4>Data Quality Guidance</h4>")
    app$wait_for_idle(timeout = 1e+06)
    
    app$expect_values(
      name = "dq-org",
      input = c(
        "pageid",
        "orgList",
        inputs_no_bindings(DTs = c("dq_org_guidance_summary", "dq_organization_summary_table"))
      ),
      output = c(
        "headerDataQuality",
        "dq_org_guidance_summary",
        "dq_organization_summary_table",
        "orgDQErrorByIssue",
        "orgDQErrorByIssue_ui",
        "orgDQHighPriorityByIssue",
        "orgDQHighPriorityByIssue_ui",
        "orgDQWarningByIssue",
        "orgDQWarningByIssue_ui",
        "orgDQErrorByProject",
        "orgDQErrorByProject_ui",
        "orgDQHighPriorityByProject",
        "orgDQHighPriorityByProject_ui",
        "orgDQWarningByProject",
        "orgDQWarningByProject_ui",
        "downloadOrgDQReportButton"
      ),
      export = non_download_dq_org_exports
    )
    non_download_exports <- c(
      non_download_exports,
      non_download_dq_org_exports
    )
    
    # DQ Export Interface
    app$set_inputs(pageid = 'tabDQExport')
    app$wait_for_idle(timeout = 1e+06)
    
    app$set_inputs(dq_export_export_types = 'Organization-level (multi-select)')
    app$wait_for_idle(timeout = 1e+05)
    app$set_inputs(dq_export_orgList = 'Organization B')
    app$wait_for_idle(timeout = 1e+05)
    app$set_inputs(dq_export_files = "Project Dashboard Report")
    app$wait_for_idle(timeout = 1e+05)
    customDownload(app, "dq_export_download_btn", date_stamped_filename("Org B Project Dashboard Export-"))
    
    # System Flow
    sys_universe_filters <- c(
      "syso_age",
      "syso_spec_pops",
      "syso_race_ethnicity"
    )
    
    sys_flow_filters <- c(
      "syso_hh_type",
      "syso_level_of_detail",
      "syso_methodology_type",
      "syso_project_type"
    )
    
    sys_other_inputs <- c(
      "syso_tabbox"
    )
    
    sys_inflow_outflow_inputs <- c(
      "pageid",
      "sys_inflow_outflow_subtabs",
      sys_universe_filters,
      sys_flow_filters,
      sys_other_inputs
    )
    sys_inflow_outflow_summary_outputs <- c(
      "headerSystemOverview",
      "sys_inflow_outflow_summary_filter_selections",
      "sys_inflow_outflow_summary_ui_chart"
    )
    
    app$set_inputs(pageid = "tabSystemOverview")
    app$wait_for_idle(timeout = 1e+06)
    app$expect_values(
      name = "sys-flow-summary",
      input = sys_inflow_outflow_inputs,
      output = sys_inflow_outflow_summary_outputs
    )
    
    sys_inflow_outflow_detail_outputs <- c(
      "headerSystemOverview",
      "sys_inflow_outflow_detail_filter_selections",
      "sys_inflow_outflow_detail_ui_chart"
    )
    app$set_inputs(sys_inflow_outflow_subtabs = "<h5>Detail Chart</h5>")
    app$wait_for_idle(timeout = 1e+06)
    app$expect_values(
      name = "sys-flow-detail",
      input = sys_inflow_outflow_inputs,
      output = sys_inflow_outflow_detail_outputs
    )

    
    # change universe filters
    app$set_inputs(syso_hh_type = "AO", syso_project_type = "LHRes")
    app$wait_for_idle(timeout = 2e+06)
    app$expect_values(
      name = "sys-flow-detail-w-AO-Residential",
      input = sys_inflow_outflow_inputs,
      output = sys_inflow_outflow_detail_outputs
    )
    
    # change universe filters
    app$set_inputs(syso_project_type = "PHRes")
    app$wait_for_idle(timeout = 2e+06)
    app$expect_values(
      name = "sys-flow-detail-w-AO-Residential-PH",
      input = sys_inflow_outflow_inputs,
      output = sys_inflow_outflow_detail_outputs
    )
    
    # change client filter to Hispanic/Latino. This should lead to < 11 people to check validation/redacting
    # AS TODO: Add Demographic output?
    app$set_inputs(syso_race_ethnicity = "LatinoAloneMethod1Detailed")
    app$wait_for_idle(timeout = 2e+06)
    app$expect_values(
      name = "sys-flow-detail-w-AO-Residential-PH-hisp",
      input = sys_inflow_outflow_inputs,
      output = sys_inflow_outflow_detail_outputs
    )
    
    app$set_inputs(syso_race_ethnicity = "All")
    app$wait_for_idle(timeout = 2e+06)
    
    # go back to summary tab
    app$set_inputs(sys_inflow_outflow_subtabs = "<h5>Summary Chart</h5>")
    app$wait_for_idle(timeout = 1e+06)
    app$expect_values(
      name = "sys-flow-summary-w-AO-Residential-PH",
      input = sys_inflow_outflow_inputs,
      output = sys_inflow_outflow_summary_outputs
    )
    
    # go Month-by-Month tab
    sys_inflow_outflow_mbm_outputs <- c(
      "headerSystemOverview",
      "sys_inflow_outflow_monthly_filter_selections"
    )
    app$set_inputs(sys_inflow_outflow_subtabs = "<h5>Month-by-Month Chart</h5>")
    app$wait_for_idle(timeout = 1e+06)
    app$expect_values(
      name = "sys-flow-mbm-w-AO-Residential-PH",
      input = sys_inflow_outflow_inputs,
      output = c(
        sys_inflow_outflow_mbm_outputs,
        "sys_inflow_outflow_monthly_ui_chart",
        "sys_inflow_outflow_monthly_table"
      )
    )
    
    # go to FTH chart
    app$set_inputs(mbm_status_filter = "First-Time Homeless")
    app$wait_for_idle(timeout = 1e+06)
    app$expect_values(
      name = "sys-flow-fth-w-AO-Residential-PH",
      input = sys_inflow_outflow_inputs,
      output = c(
        sys_inflow_outflow_mbm_outputs,
        "sys_fth_monthly_ui_chart"
      )
    )
    
    # go to Inactive chart
    app$set_inputs(mbm_status_filter = "Inactive")
    app$wait_for_idle(timeout = 1e+06)
    app$expect_values(
      name = "sys-flow-inactive-w-AO-Residential-PH",
      input = sys_inflow_outflow_inputs,
      output = c(
        sys_inflow_outflow_mbm_outputs,
        "sys_inactive_monthly_ui_chart"
      )
    )
    
    # go to information
    app$set_inputs(sys_inflow_outflow_subtabs = "<h5>Information</h5>")
    app$wait_for_idle(timeout = 1e+06)
    app$expect_values(
      name = "sys-flow-information",
      input = c(
        "pageid",
        "sys_inflow_outflow_subtabs"
      )
    )
    
    # System Status/Sankey
    sys_status_inputs <- c(
      "pageid",
      "sys_status_subtabs",
      sys_universe_filters,
      sys_flow_filters,
      sys_other_inputs
    )
    sys_status_outputs <- c(
      "headerSystemOverview",
      "sankey_filter_selections",
      "sankey_ui_chart"
    )
    app$set_inputs(syso_tabbox = "<h4>Client System Status</h4>")
    app$wait_for_idle(timeout = 1e+06)
    app$expect_values(
      name = "sys-status-chart",
      input = sys_status_inputs,
      output = sys_status_outputs
    )
    
    app$set_inputs(sys_status_subtabs = "<h5>Information</h5>")
    app$wait_for_idle(timeout = 1e+06)
    app$expect_values(
      name = "sys-status-information",
      input = sys_status_inputs,
      output = sys_status_outputs
    )
    
    # System Composition/Demographics
    sys_comp_inputs <- c(
      "pageid",
      "sys_comp_subtabs",
      sys_universe_filters,
      # even though sys_flow_filters are hidden for System Demographics, 
      # include to make sure they aren't changing
      sys_flow_filters, 
      sys_other_inputs,
      "system_composition_selections"
    )
    
    sys_comp_outputs <- c(
      "headerSystemOverview",
      "sys_comp_summary_selections",
      "sys_comp_summary_ui_chart"
    )
    
    app$set_inputs(syso_tabbox = "<h4>System Demographics</h4>")
    app$wait_for_idle(timeout = 1e+06)
    app$expect_values(
      name = "sys-comp-chart-default",
      input = sys_comp_inputs,
      output = sys_comp_outputs
    )
    
    app$set_inputs(system_composition_selections = c("All Races/Ethnicities"))
    app$wait_for_idle(timeout = 2e+05)
    app$expect_values(
      name = "sys-comp-all-re",
      input = sys_comp_inputs,
      output = sys_comp_outputs
    )
    
    app$set_inputs(system_composition_selections = c("Veteran Status (Adult Only)", "All Races/Ethnicities"))
    app$wait_for_idle(timeout = 2e+06)
    app$expect_values(
      name = "sys-comp-all-re-veteran",
      input = sys_comp_inputs,
      output = sys_comp_outputs
    )
    
    app$set_inputs(sys_comp_subtabs = "<h5>Information</h5>")
    app$wait_for_idle(timeout = 1e+06)
    app$expect_values(
      name = "sys-comp-information",
      input = sys_comp_inputs,
      output = sys_comp_outputs
    )

    ## optionally run system exits tests
    if(run_system_exits){
      app <- system_exits_tests(app, test_script_name = test_script_name,
                                      test_dataset = test_dataset)  
    }
    
    
    customDownload(app, "downloadFileStructureAnalysis", "File-Structure-Analysis-Download.xlsx")
    customDownload(app, "downloadProjectDashboardReport", "Project-Dashboard-Download.xlsx")
    customDownload(app, "downloadPDDEReport", "PDDE-Download.xlsx")
    customDownload(app, "downloadSystemDQReport", "System-DQ-Download.xlsx")
    customDownload(app, "downloadOrgDQReport", "Org-DQ-Download.xlsx")
    customDownload(app, "sys_inflow_outflow_download_btn", "System-Flow-Download.xlsx")
    customDownload(app, "sys_inflow_outflow_download_btn_ppt", "System-Flow-Download-PPT.pptx")
    customDownload(app, "sys_status_download_btn", "System-Status-Download.xlsx")
    customDownload(app, "sys_status_download_btn_ppt", "System-Status-Download-PPT.pptx")
    customDownload(app, "sys_comp_download_btn", "System-Composition-Download.xlsx")
    customDownload(app, "sys_comp_download_btn_ppt", "System-Composition-Download-PPT.pptx")
    if(!is_gha) {
      customDownload(app, "client_level_download_btn", "Client-Level-Download.xlsx")
    }
    
    if(run_system_exits){
      customDownload(app, "syse_types_download_btn", "System-Exit-Types-Download.xlsx")
      customDownload(app, "syse_types_download_btn_ppt", "System-Exit-Types-Download-PPT.pptx")
      customDownload(app, "syse_time_download_btn", "System-Exit-Time-Download.xlsx")
      customDownload(app, "syse_time_download_btn_ppt", "System-Exit-Time-Download-PPT.pptx")
      customDownload(app, "syse_subpop_download_btn", "System-Exit-Subpop-Download.xlsx")
      customDownload(app, "syse_subpop_download_btn_ppt", "System-Exit-Subpop-Download-PPT.pptx")
      customDownload(app, "syse_phd_download_btn", "System-Exit-Demographics-Download.xlsx")
      customDownload(app, "syse_phd_download_btn_ppt", "System-Exit-Demographics-Download-PPT.pptx")
      
      if(!is_gha) {
        customDownload(app, "syse_client_level_download_btn", "System-Exits-Client-Level-Download.xlsx")
      }
    }
   
    # export non-large/helper datasets
    all_export_names <- names(app$get_values(export=TRUE)$export)
    exports_to_keep <- setdiff(all_export_names, c(helper_datasets, non_download_exports))
    app$expect_values(export = exports_to_keep, name = "exportTestValues")
    
    print("handling helper datasets")
    # will handle period data AFTER undoing filters so we capture everyone
    # handle large/helper datasets
    lapply(setdiff(helper_datasets, "period_data"), function(df_name) {
      print(paste0("handling ", df_name))
      handle_helper_data(app, test_script_name, df_name)
    })
    
    app$set_inputs(syso_hh_type = "All", syso_project_type = "All")
    handle_helper_data(app, test_script_name, "period_data")
    
    print("saving shiny log")
    if(Sys.getenv('RSTUDIO') == "1")
      View(app$get_logs())
  })
}


# This is equivalent to snapshot_review(), but for the helper csv files
get_all_helper_filenames <- function(test_script_name) {
  helper_data_dir <- glue(here("tests/helper_data/{gsub('test-','', test_script_name)}"))
  all_files <- basename(list.files(helper_data_dir))
  new_files <- grep(pattern = "\\.new\\.", x = all_files, value = TRUE)
  return(gsub("\\..*$", "", new_files))
}
review_helpers <- function(datasetnames = NULL, test_script_name = "main-valid", comparison_type = 1) {
  library(here)
  library(data.table)
  if(is.null(datasetnames)) 
    datasetnames <- get_all_helper_filenames(test_script_name)

  for(datasetname in datasetnames) {
    review_helper(datasetname, test_script_name, comparison_type)
  }
}
review_helper <- function(datasetname, test_script_name = "main-valid", comparison_type = 1) {
  helper_data_dir <- glue(here("tests/helper_data/{test_script_name}"))
  
  old_path <- glue("{helper_data_dir}/{datasetname}.csv")
  new_path <- glue("{helper_data_dir}/{datasetname}.new.csv")
  old <- fread(old_path)
  new <- fread(new_path)
  
  if(comparison_type == 1) {
    # For simple differences, view more visually with one of these methods
    print(diffviewer::visual_diff(old_path, new_path))
  } else if(comparison_type == 2) {
    # Full records if at all different
    records_in_one_or_another(old, new, datasetname)
  } else if(comparison_type == 3) {
    # summary of differences
    print(waldo::compare(old, new))
  } else if(comparison_type == 4) {
    # Summary of differences
    print(diffobj::diffObj(old, new))
  }
}

records_in_one_or_another <- function(old, new, datasetname) {
  # Isolate the records that are different
  # (Requires identical columns - if not, use waldo)
  only_in_old <- fsetdiff(old, new)
  if(nrow(only_in_old) > 0) {
    print(glue("Viewing records only in the old dataset for ", datasetname))
    View(only_in_old)
  }

  only_in_new <- fsetdiff(new, old)
  if(nrow(only_in_new) > 0) {
    print(glue("Viewing records only in the new dataset for ", datasetname))
    View(only_in_new)
  }
}
# This is equivalent to snapshot_accept(), but for the helper csv files
accept_helpers <- function(datasetnames = NULL, test_script_name = "main-valid") {
  if(is.null(datasetnames)) 
    datasetnames <- get_all_helper_filenames(test_script_name)
  
  for(datasetname in datasetnames) {
    accept_helper(datasetname, test_script_name)
  }
}
accept_helper <- function(datasetname, test_script_name = "main-valid") {
  helper_data_dir <- glue(here("tests/helper_data/{test_script_name}"))
  
  old_path <- glue("{helper_data_dir}/{datasetname}.csv")
  new_path <- glue("{helper_data_dir}/{datasetname}.new.csv")
  
  # delete old
  file.remove(old_path)
  
  # rename new to old
  file.rename(new_path, old_path)
}

system_exits_tests <- function(app, test_script_name = "system-exits", test_dataset = "tests/temp/FY26-test-main-valid.zip"){
  # System Exits by Type
  syse_universe_filters <- c(
    "syse_age",
    "syse_spec_pops",
    "syse_race_ethnicity"
  )
  
  syse_project_filters <- c(
    "syse_hh_type",
    "syse_level_of_detail",
    "syse_methodology_type",
    "syse_project_type"
  )
  
  syse_other_inputs <- c(
    "syse_tabbox"
  )
  
  syse_types_inputs <- c(
    "pageid",
    "syse_types_subtabs",
    syse_universe_filters,
    syse_project_filters,
    syse_other_inputs
  )
  syse_types_outputs <- c(
    "headerSystemExit",
    "syse_types_filter_selections",
    "syse_types_ui_chart"
  )
  
  app$set_inputs(pageid = "tabSystemExits")
  app$wait_for_idle(timeout = 2e+06)
  app$expect_values(
    name = "syse-types-chart-default",
    input = syse_types_inputs,
    output = syse_types_outputs
  )
  
  # change universe filters
  app$set_inputs(syse_hh_type = "AO", syse_project_type = "LHRes")
  app$wait_for_idle(timeout = 2e+06)
  app$expect_values(
    name = "syse-types-w-AO-Residential",
    input = syse_types_inputs,
    output = syse_types_outputs
  )
  
  # change universe filters
  app$set_inputs(syse_project_type = "PHRes")
  app$wait_for_idle(timeout = 2e+06)
  app$expect_values(
    name = "syse-types-w-AO-Residential-PH",
    input = syse_types_inputs,
    output = syse_types_outputs
  )
  
  # change client filter to Hispanic/Latino. This should lead to < 11 people to check validation/redacting
  # AS TODO: Add Demographic output?
  app$set_inputs(syse_race_ethnicity = "LatinoAloneMethod1Detailed")
  app$wait_for_idle(timeout = 2e+06)
  app$expect_values(
    name = "syse-types-w-AO-Residential-PH-hisp",
    input = syse_types_inputs,
    output = syse_types_outputs
  )
  
  ## reset enrollment filters
  app$set_inputs(syse_hh_type = "All", syse_project_type = "LHRes", syse_race_ethnicity = "All")
  app$wait_for_idle(timeout = 2e+06)
  
  ## System Exits by Year
  syse_time_inputs <- c(
    "pageid",
    "syse_time_subtabs",
    syse_universe_filters,
    syse_project_filters,
    syse_other_inputs
  )
  syse_time_outputs <- c(
    "headerSystemExit",
    "syse_compare_time_filter_selections",
    "syse_compare_time_ui_chart"
  )
  app$set_inputs(syse_tabbox = '<h4>Exits by Year</h4>')
  app$wait_for_idle(timeout = 1e+06)
  app$expect_values(
    name = "syse-time-chart-default",
    input = syse_time_inputs,
    output = syse_time_outputs
  )
  
  ## System Exits by Subpopulation
  syse_subpop_universe_filters <- c('syse_subpop_hh_type', 'syse_subpop_age','syse_subpop_spec_pops',
                                    'syse_subpop_race_ethnicity1','syse_subpop_race_ethnicity2',
                                    'syse_subpop_age_selection','syse_subpop_vet_selection','syse_subpop_race_eth_selection')
  
  syse_subpop_inputs <- c(
    "pageid",
    "syse_subpop_subtabs",
    syse_subpop_universe_filters,
    setdiff(syse_project_filters, "syse_hh_type"),
    syse_other_inputs
  )
  syse_subpop_outputs <- c(
    "headerSystemExit",
    "syse_compare_subpop_filter_selections",
    "syse_compare_subpop_ui_chart"
  )
  
  app$set_inputs(syse_tabbox = '<h4>Exits by Subpopulation</h4>')
  app$wait_for_idle(timeout = 1e+06)
  app$set_inputs(syse_subpop_hh_type = "AO")
  app$expect_values(
    name = "syse-subpop-chart-AO",
    input = syse_subpop_inputs,
    output = syse_subpop_outputs
  )
  
  app$set_inputs(syse_subpop_vet_selection = TRUE)
  app$set_inputs(syse_subpop_spec_pops = "Veteran")
  app$wait_for_idle(timeout = 1e+06)
  app$expect_values(
    name = "syse-subpop-AO-veteran",
    input = syse_subpop_inputs,
    output = syse_subpop_outputs
  )
  
  ## reset enrollment filters
  app$set_inputs(syse_subpop_hh_type = "All", syse_spec_pops = "None")
  app$wait_for_idle(timeout = 2e+06)
  
  ## System Exit PH Demographics
  syse_phd_inputs <- c(
    "pageid",
    "syse_phd_subtabs",
    # even though syse_universe_filters are hidden for System Demographics, 
    # include to make sure they aren't changing
    syse_universe_filters,
    syse_project_filters,
    syse_other_inputs
  )
  syse_phd_outputs <- c(
    "headerSystemExit",
    "syse_phd_filter_selections",
    "syse_phd_ui_chart"
  )
  app$set_inputs(syse_tabbox = '<h4>Exits to PH Demographics</h4>')
  app$wait_for_idle(timeout = 1e+06)
  app$expect_values(
    name = "syse-phd-chart-default",
    input = syse_phd_inputs,
    output = syse_phd_outputs
  )
  app$set_inputs(syse_phd_selections = "Age")
  app$wait_for_idle(timeout = 1e+06)
  app$expect_values(
    name = "syse-phd-age",
    input = syse_phd_inputs,
    output = syse_phd_outputs
  )
  return(app)
  
}
library(here)
library(glue)
system_exits_test_script <- function(test_script_name = "system-exits", test_dataset = "tests/temp/FY26-test-main-valid.zip"){
  non_download_exports <- c()
  
  
  test_that(paste0("{shinytest2} recording: ",test_script_name), {
    print(paste0("Running ",test_script_name))
    testthat::local_edition(3)
    is_gha <- Sys.info()["user"] == "runner"
    
    app <- generate_shinytest2_app(test_script_name)
    on.exit(teardown_shinytest2_app(app), add = TRUE)
    
    print(paste0("About to click in ",test_script_name))
    
    app$set_inputs(Go_to_upload = "click")
    app$wait_for_idle(timeout = 2e+05)
    app$upload_file(imported = here(test_dataset))
    
    print(paste0("Just uploaded in ", test_script_name))
    app$wait_for_idle(timeout = 1e+06)
    app$click(selector="#shiny-modal .btn-default")
    app$expect_values(name="just-uploaded", input=TRUE, output=TRUE)
    
    app <- system_exits_tests(app, test_script_name = test_script_name,
                              test_dataset = test_dataset) 
    
    customDownload(app, "syse_types_download_btn", "System-Exit-Types-Download.xlsx")
    customDownload(app, "syse_types_download_btn_ppt", "System-Exit-Types-Download-PPT.pptx")
    customDownload(app, "syse_time_download_btn", "System-Exit-Time-Download.xlsx")
    customDownload(app, "syse_time_download_btn_ppt", "System-Exit-Time-Download-PPT.pptx")
    customDownload(app, "syse_subpop_download_btn", "System-Exit-Subpop-Download.xlsx")
    customDownload(app, "syse_subpop_download_btn_ppt", "System-Exit-Subpop-Download-PPT.pptx")
    customDownload(app, "syse_phd_download_btn", "System-Exit-Demographics-Download.xlsx")
    customDownload(app, "syse_phd_download_btn_ppt", "System-Exit-Demographics-Download-PPT.pptx")
    
    if(!is_gha) {
      customDownload(app, "syse_client_level_download_btn", "System-Exits-Client-Level-Download.xlsx")
    }
    #browser()
    # export non-large/helper datasets
    # all_export_names <- names(app$get_values(export=TRUE)$export)
    # exports_to_keep <- setdiff(all_export_names, c(helper_datasets, non_download_exports))
    # app$expect_values(export = exports_to_keep, name = "exportTestValues")
    # 
    # print("handling helper datasets")
    # # handle large/helper datasets
    # lapply(helper_datasets, function(df_name) {
    #   print(paste0("handling ", df_name))
    #   handle_helper_data(app, test_script_name = test_script_name, df_name)
    # })
    
    # print("saving shiny log")
    # view(app$get_logs())
  })
}
