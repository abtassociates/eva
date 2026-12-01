# when user changes chart tabs
# hide demographic filters for Composition chart
# hide other stuff if valid file is not uploaded
# move chart download button to be inline with subtabs
observeEvent(input$syso_tabbox, {
  req(session$userData$valid_file() == 1)
  logMetadata(session, paste0("Clicked on ", input$syso_tabbox,
                     if_else(isTruthy(input$in_demo_mode), " - DEMO MODE", "")))
  
  # Toggle Age, Vet Status, and Race filters based on System OVerview subtab (i.e. hide for System Demographics/Composition)
  shinyjs::runjs(str_glue("
    $('#syso_spec_pops, #syso_age, #syso_race_ethnicity')
      .closest('.bslib-grid-item')
      .toggle({ifelse(input$syso_tabbox != '<h4>System Demographics</h4>', 'true','false')});
  "))
}, ignoreNULL = TRUE, ignoreInit = TRUE) #confirm if need to have ignore init?


observeEvent(input$syso_inflow_outflow_subtabs, {
  req(session$userData$valid_file() == 1)
  logMetadata(session, paste0("Clicked on ", input$syso_tabbox, " - ", input$syso_inflow_outflow_subtabs,
                     if_else(isTruthy(input$in_demo_mode), " - DEMO MODE", "")))
}, ignoreNULL = TRUE, ignoreInit = TRUE)


observeEvent(input$syso_status_subtabs, {
  req(session$userData$valid_file() == 1)
  logMetadata(session, paste0("Clicked on ", input$syso_tabbox, " - ", input$syso_status_subtabs,
                     if_else(isTruthy(input$in_demo_mode), " - DEMO MODE", "")))
}, ignoreNULL = TRUE, ignoreInit = TRUE)


observeEvent(input$syso_comp_subtabs, {
  req(session$userData$valid_file() == 1)
  logMetadata(session, paste0("Clicked on ", input$syso_tabbox, " - ", input$syso_comp_subtabs,
                     if_else(isTruthy(input$in_demo_mode), " - DEMO MODE", "")))
}, ignoreNULL = TRUE, ignoreInit = TRUE)


observeEvent(input$syso_methodology_type, {
  
  updatePickerInput(
    session, 
    "syso_race_ethnicity", 
    choices = sys_race_ethnicity_cats(input$syso_methodology_type)
  )

  # update System Composition Grouped Races/Ethnicities label
  grouped_re_lbl_new <- ifelse(input$syso_methodology_type == 1, "Grouped", "Hispanic-Focused")
  shinyjs::runjs(
    glue("
      $('#syso_composition_selections input[value=\"Grouped Races/Ethnicities\"] + span').text('{grouped_re_lbl_new} Races/Ethnicities');
    ")
  )
}, ignoreInit = TRUE)

observeEvent(
  list(
    input$syso_age,
    input$syso_race_ethnicity,
    input$syso_spec_pops,
    
    # Enrollment-level filters
    input$syso_hh_type,
    input$syso_level_of_detail,
    input$syso_project_type
  ),
  {
    num_rows <- fnrow(period_specific_data()[["Full"]])
    
    num_people <- ifelse(
      num_rows > 0,
      fndistinct(period_specific_data()[["Full"]] %>% fselect(PersonalID)),
      0
    )

    shinyjs::toggle(
      "syso_inflow_outflow_download_btn", 
      condition = num_people > 10
    )
    shinyjs::toggle(
      "syso_inflow_outflow_download_btn_ppt", 
      condition = num_people > 10
    )
  }
)


# observeEvent(input$syso_level_of_detail, {
#   updatePickerInput(session, "syso_spec_pops",
#                     # label = "Special Populations",
#                     choices = sys_spec_pops_people)
# })

#### DISPLAY FILTER SELECTIONS ###
syso_detailBox <- reactive({
  
  sys_detailBox(
    detail_type = 'overview',
    methodology_type = input$syso_methodology_type,
    cur_project_types = input$syso_project_type,
    startDate = session$userData$ReportStart,
    endDate = session$userData$ReportEnd,
    age = input$syso_age,
    spec_pops = input$syso_spec_pops,
    race_eth = input$syso_race_ethnicity
    )
})


toggle_sys_components(prefix = 'syso', FALSE, init=TRUE) # initially hide them

#### FILTERS ###

# Population reactives ----------------------------------------------------



observe({
  windowSize(input$dimension)
})

# Get period report_dates --------------------------------------------
get_months_in_report_period <- function(reportStart = session$userData$ReportStart,
                                        reportEnd = session$userData$ReportEnd) {
  seq.Date(from = reportStart, to = reportEnd, by = "months")
} 
get_report_dates <- function(reportStart = session$userData$ReportStart, reportEnd = session$userData$ReportEnd) {
  months_in_report_period <- get_months_in_report_period(reportStart, reportEnd)
  c(
    list("Full" = c(reportStart, reportEnd)),
    setNames(
      lapply(months_in_report_period, function(d) {
        c(d, ceiling_date(d, "month") - days(1))
      }),
      months_in_report_period
    )
  )
}

# Get period-specific universe_ppl_flag datasets ---------------------------
period_specific_data <- reactive({
  req(!is.null(input$imported$name) | isTRUE(input$in_demo_mode))
  logToConsole(session, "in period_specific_data")
  
  empty_return <- list(Full = data.table(), Months = data.table())
  
  # Get filtered records based on user selection
  filtered_enrollments <- syso_enrollments_filtered()
  filtered_clients <- syso_client_categories_filtered() 

  # If either are empty, return empty
  if(nrow(filtered_clients) == 0 || nrow(filtered_enrollments) == 0) return(empty_return)
  
  # Apply all filters
  all_filtered <- filtered_enrollments %>% 
    join( 
      if(!IN_DEV_MODE) fselect(filtered_clients, PersonalID) else filtered_clients,
      on = "PersonalID",
      how = "inner"
    )
  
  if(IN_DEV_MODE) store_enrollment_categories_all_for_qc(all_filtered)
  
  period_data <- all_filtered %>% 
    expand_by_periods(chart_type = 'mbm', session = session) %>% # expand/repeat enrollments across periods
    get_active_info(all_filtered, lh_info_df = session$userData$lh_info,
                    reportStart = session$userData$ReportStart,
                    reportEnd = session$userData$ReportEnd) %>%
    get_inflows_and_outflows(session = session)
  
  if(nrow(period_data) > 0) {
    period_data <- period_data %>%
      remove_sequential_inactives()
  }
  
  exportTestValues(period_data = period_data)
  if(IN_DEV_MODE && nrow(period_data) > 0) {
    inflow_outflow_qc_checks(period_data)

    d <- enrollment_categories_all %>%
      join(
        period_data,
        on = c("PersonalID"),
        multiple = TRUE,
        drop.dup.cols = 'y',
        keep.col.order = FALSE
      ) %>%
      setorder(PersonalID, period, EntryDate) %>%
      fselect(PersonalID, period, EnrollmentID, ProjectType, EntryDate, MoveInDateAdjust, ExitAdjust, InflowTypeDetail, OutflowTypeDetail, lh_dates)
    
    saveRDS(d, file = here("sandbox/enrollment_categories_all.rds"))
    
    # saveRDS(period_data, file = here("sandbox/period_data.rds"))
    # browser()
    export_for_qc(period_data)
  }
  
  # Split into months and full-period datasets
  list(
    Full = fsubset(period_data, period == "Full"),
    Months = period_data %>%
      fsubset(period != "Full") %>%
      fmutate(month = factor(
        format(as.Date(period), "%b %y"), 
        levels = format(get_months_in_report_period(), "%b %y")
      ))
  )
})

# AS 11/14/25: This is a short-term fix. 
# Eventually, better to build out additional shinytests dedicated to testing different sets of filters
# The reason we do this is that we are now adding a Race/Ethnicity = Hisp... filter in main-valid
# If we left caching on, then it would have cached the previous combo of filters such that when we undid the Hisp/Latino filter
# it would not have re-run the period_specific_data reactive and re-updated the period_data helper_data file back to the fuller set
if(!isTRUE(getOption("shiny.testmode"))) 
  # This saves the *results* in the cache so if they change inputs back to 
  # something already seen, it doesn't have to re-run the code
  period_specific_data <- bindCache(
    period_specific_data,
    if(isTruthy(input$in_demo_mode)) "demo" else input$imported$name,

    # Client-level filters
    input$syso_age,
    input$syso_race_ethnicity,
    input$syso_spec_pops,

    # Enrollment-level filters
    input$syso_hh_type,
    input$syso_level_of_detail,
    input$syso_project_type,
    cache = "session"
  )

# Client-level flags, filtered ----------------------------------------------------
syso_client_categories_filtered <- reactive({
  
  
  logToConsole(session, "In syso_client_categories_filtered")
  req(!is.null(input$imported$name) | isTRUE(input$in_demo_mode))
  req(fnrow(session$userData$client_categories) > 0)
 
  session$userData$client_categories %>%
    fsubset(
      AgeCategory %in% input$syso_age &
      (if(input$syso_race_ethnicity == "All") rep(TRUE, fnrow(session$userData$client_categories)) else get(input$syso_race_ethnicity) == 1) & 
      (
        input$syso_spec_pops == "None" | (
          input$syso_spec_pops == "Veteran" &
          VeteranStatus == 1 & !AgeCategory %in% c("0 to 12", "13 to 17")
        ) | (
          input$syso_spec_pops == "NonVeteran" &
          VeteranStatus == 0 & !AgeCategory %in% c("0 to 12", "13 to 17")
        )
      )
    )
})


# Create passes-enrollment-filter flag to exclude enrollments from eecr -------
  #browser()

remove_sequential_inactives <- function(inflows_and_outflows) {
  # Only want the first of multiple inactives in a row.
  enrollments_to_remove <- inflows_and_outflows %>%
    fsubset(period != "Full", PersonalID, period, InflowTypeDetail, OutflowTypeDetail) %>%
    funique() %>%
    setorder(PersonalID, period) %>%
    fmutate(prev_period_outflow = flag(OutflowTypeDetail, g = PersonalID)) %>%
    fsubset(
      OutflowTypeDetail == "Inactive" & prev_period_outflow == "Inactive"
    ) %>%
    fselect(PersonalID, period)
  
  inflows_and_outflows_clean <- inflows_and_outflows %>%
    join(enrollments_to_remove, on = c("PersonalID", "period"), how="anti")

  return(inflows_and_outflows_clean)
}

export_for_qc <- function(inflows_and_outflows_clean) {
  path <- "/media/sdrive/projects/CE_Data_Toolkit/QC Datasets/new_vs_old_mbm_v6.xlsx"
  
  new <- inflows_and_outflows_clean %>% fselect(PersonalID, period, InflowTypeDetail, OutflowTypeDetail)
  old <- readRDS("/media/sdrive/projects/CE_Data_Toolkit/QC Datasets/mbm_10.21.25.rda") %>% 
    fselect(names(new)) %>% 
    funique() %>%
    fmutate(
      InflowTypeDetail = str_remove(InflowTypeDetail, "\n"),
      OutflowTypeDetail = str_remove(OutflowTypeDetail, "\n")
    )
  x <- join(
    new, 
    old, 
    column=TRUE, 
    on=c("PersonalID","period"), 
    how="full"
  ) %>% 
    join(enrollment_categories_all, multiple=TRUE) %>% 
    fmutate(
      diff = fifelse(InflowTypeDetail != InflowTypeDetail_old | OutflowTypeDetail != OutflowTypeDetail_old, TRUE, NA),
      unknown_reengaged_diff = InflowTypeDetail == "Unknown" & InflowTypeDetail_old == "Re-engaged from Non-Permanent"
    ) %>% 
    fgroup_by(PersonalID) %>% 
    fmutate(
      has_unknown_reengaged_diff = any(unknown_reengaged_diff, na.rm=TRUE),
      has_other_diff = any(diff & !unknown_reengaged_diff, na.rm=TRUE)
    ) %>% 
    fungroup() %>% 
    fsubset(
      has_unknown_reengaged_diff | has_other_diff, 
      PersonalID, period, InflowTypeDetail, OutflowTypeDetail, InflowTypeDetail_old, OutflowTypeDetail_old, 
      has_unknown_reengaged_diff, has_other_diff, diff, EnrollmentID, ProjectType, EntryDate, MoveInDateAdjust, ExitAdjust, Destination, lh_dates
    ) 
  
  # Approved diffs
  approved_inflow_outflows <- fread("/media/sdrive/projects/CE_Data_Toolkit/QC Datasets/approved_inflow_outflows.csv")
  x <- x %>%
    join(approved_inflow_outflows, on = c("PersonalID", "period")) %>%
    fmutate(new_status = InflowTypeDetail != InflowTypeDetail_approved_inflow_outflows | OutflowTypeDetail != OutflowTypeDetail_approved_inflow_outflows) %>%
    fsubset(!PersonalID %in% approved_inflow_outflows$PersonalID | new_status) %>%
    fselect(-InflowTypeDetail_approved_inflow_outflows, -OutflowTypeDetail_approved_inflow_outflows)
  
  message(paste0("Total diff: ",fndistinct(x$PersonalID)))
  message(paste0("Other diff: ",fndistinct(x %>% fsubset(has_other_diff) %>% fselect(PersonalID))))

# # Print as a nice table
# get_counts <- function(dt, dataset_name) {
#   rbindlist(list(
#     dt[, .(FlowType = "Inflow", Category = InflowTypeDetail, Count = uniqueN(PersonalID)), by = InflowTypeDetail],
#     dt[, .(FlowType = "Outflow", Category = OutflowTypeDetail, Count = uniqueN(PersonalID)), by = OutflowTypeDetail]
#   ))[, Dataset := dataset_name]
# }
# 
# get_counts_by_period <- function(dt, dataset_name) {
#   rbindlist(list(
#     dt[, .(FlowType = "Inflow", Category = InflowTypeDetail, Count = uniqueN(PersonalID)), by = .(period, InflowTypeDetail)],
#     dt[, .(FlowType = "Outflow", Category = OutflowTypeDetail, Count = uniqueN(PersonalID)), by = .(period, OutflowTypeDetail)]
#   ))[, Dataset := dataset_name]
# }
# 
# recent <- fread("/media/sdrive/projects/CE_Data_Toolkit/QC Datasets/full_inflow_outflows_mbm_simplified_newest_10.30.25.csv") %>%
#   fselect(PersonalID, period, InflowTypeDetail, OutflowTypeDetail)
# # Get counts for all datasets
# all_counts_by_period <- rbindlist(list(
#   get_counts_by_period(old, "Old"),
#   get_counts_by_period(recent, "Recent"),
#   get_counts_by_period(new, "Active Destination+Exit")
# ))
# wide_table_by_period <- dcast(all_counts_by_period, FlowType + Category + period ~ Dataset, value.var = "Count", fill = 0) %>%
#   colorder(FlowType, Category, Old, Recent, `Active Destination+Exit`)
# 
# 
# all_counts <- rbindlist(list(
#   get_counts(old, "Old"),
#   get_counts(recent, "Recent"),
#   get_counts(new, "Active Destination+Exit")
# ))
# 
# wide_table <- dcast(all_counts, FlowType + Category ~ Dataset, value.var = "Count", fill = 0) %>%
#   colorder(FlowType, Category, Old, Recent, `Active Destination+Exit`)
# 
# print(wide_table)
# browser()

  # update without removing (writes over existing data)
  # wb <- openxlsx2::wb_load(path)
  # unknown_reengaged <- x %>% fsubset(has_unknown_reengaged_diff, -has_other_diff, -has_unknown_reengaged_diff) %>% roworder(PersonalID)
  # wb$add_data(sheet = "Unknown-Reengaged", x = unknown_reengaged, start_col = 1, start_row = 1, na.strings="")
  # 
  # other_diffs <- x %>% fsubset(has_other_diff, -has_unknown_reengaged_diff, -has_other_diff) %>% roworder(PersonalID)
  # wb$add_data(sheet = "Other diffs", x = other_diffs, start_col = 1, start_row = 1, na.strings="")
  # 
  # raw_data <- enrollment_categories_all %>% fsubset(PersonalID %in% funique(x$PersonalID)) %>% roworder(PersonalID, EntryDate)
  # wb$add_data(sheet = "Raw data", x = raw_data, start_col = 1, start_row = 1, na.strings="")
  # 
  # # Save the workbook
  # wb$save(path)
}

store_enrollment_categories_all_for_qc <- function(all_filtered) {
  # Get an enrollment-level dataset with all enrollments and LH dates, for QC purposes
  # Get all InformationDates for a given enrollment in one cell
  lh_agg <- if(nrow(session$userData$lh_info) > 0) {
    session$userData$lh_info %>% 
      fgroup_by(EnrollmentID) %>% 
      fsummarise(lh_dates = paste(lh_date, collapse = ",")) %>% 
      fungroup() %>%
      fsubset(lh_dates != "NA")
  } else data.table(EnrollmentID = NA, lh_dates = NA)
  
  enrollment_categories_all <<- all_filtered %>%
    join(lh_agg, on = "EnrollmentID") %>%
    fselect(c(enrollment_cols, "Destination", "lh_dates")) %>%
    funique()
}


inflow_outflow_qc_checks <- function(inflows_and_outflows_clean) {
  
  ## Inflow Unknown in Full Period -------
  bad_records <- inflows_and_outflows_clean %>%
    fsubset(InflowTypeDetail == "Unknown" & period == "Full")
  if(nrow(bad_records) > 0) {
    logToConsole(session, "ERROR: There's an Inflow-Unknown in the Full Annual data")
    if(IN_DEV_MODE & !isTRUE(getOption("shiny.testmode"))) {
      bad_records <- get_all_enrollments_for_debugging(bad_records, inflows_and_outflows_clean) %>% 
        fselect(inflow_debug_cols)
      View(bad_records)
      browser()
    }
  }
  
  ## Something's Wrong -------
  bad_records <- inflows_and_outflows_clean %>%
    fsubset(
      InflowTypeSummary == "something's wrong" | 
        OutflowTypeSummary == "something's wrong"
    )
  if(nrow(bad_records) > 0) {
    logToConsole(session, "ERROR: There are clients whose Inflow or Outflow is 'something's wrong'")
    if(IN_DEV_MODE & !isTRUE(getOption("shiny.testmode"))) {
      somethings_wrongs <- get_all_enrollments_for_debugging(bad_records, inflows_and_outflows_clean, multiple=TRUE) %>%
        fgroup_by(PersonalID) %>%
        fmutate(
          has_inflow_wrong = anyv(InflowTypeDetail, "something's wrong"),
          has_outflow_wrong = anyv(OutflowTypeDetail, "something's wrong"),
          has_continuous_at_start = anyv(InflowTypeDetail, "Continuous at Start"),
          has_continuous_at_end = anyv(OutflowTypeDetail, "Continuous at End")
        ) %>%
        fungroup()
      
      if(nrow(somethings_wrongs[has_inflow_wrong == TRUE]) > 0) View(somethings_wrongs[has_inflow_wrong == TRUE] %>% fselect(inflow_debug_cols, "has_continuous_at_start"))
      if(nrow(somethings_wrongs[has_outflow_wrong == TRUE]) > 0) View(somethings_wrongs[has_outflow_wrong == TRUE] %>% fselect(outflow_debug_cols, "has_continuous_at_end"))
      browser()
    }
    # e.g. PersonalID 623725 in Nov and 601540 in Dec
    # e.g. PersonalID 305204 and 420232 in Nov and 601540 and 620079 in Dec
    # e.g. PersonalID 14780 in Oct and Nov
    # 613426 - in Nov, they should be Active at start Homeless but the problem is that the lookback has no exit or destination
    # If we restrict Return/Re-Engaged to those with lookbacks with Exits to corresponding destination, then:
    #   PersonalIDs: 306663, 619032, 119222, 11943    
    # AS 5/12/25: With new was_lh_at_end condition in creating lecr, PersonalID 305204 (ICF-good) is "something's wrong" for annual
    #
    # PersonalID 687862 has inflow issue
    # PersonalID 688880, DEMO mode, Jan 22, Outflow
    # PersonalID 690120, DEMO mode, Apr 22, Outflow
    
    logToConsole(session, "ERROR: There are something's wrong records in the universe_ppl_flags data")
  }
  
  ## First/Last Month Inflow/Outflow != Full Inflow/Outflow-------
  bad_records_enrollid <- inflows_and_outflows_clean %>%
    fgroup_by(PersonalID) %>%
    fsummarize(
      first_enrl_month_inflow = ffirst(fifelse(period != "Full", EnrollmentID, NA)),
      full_period_inflow = ffirst(fifelse(period == "Full", EnrollmentID, NA)),
      
      last_enrl_month_outflow = flast(fifelse(period != "Full", EnrollmentID_lecr, NA)),
      last_enrl_month_outflow_noninactive = flast(fifelse(period != "Full" & OutflowTypeDetail != "Inactive", EnrollmentID_lecr, NA)),
      full_period_outflow = flast(fifelse(period == "Full", EnrollmentID_lecr, NA)),
      full_period_outflow_status = flast(fifelse(period == "Full", OutflowTypeDetail, NA))
    ) %>%
    fungroup() %>%
    fsubset(
      first_enrl_month_inflow != full_period_inflow |
        (last_enrl_month_outflow != full_period_outflow & full_period_outflow_status == "Inactive") |
        (last_enrl_month_outflow_noninactive != full_period_outflow & full_period_outflow_status != "Inactive")
    ) %>%
    fmutate(
      disc = fcase(
        first_enrl_month_inflow != full_period_inflow & (
          (last_enrl_month_outflow != full_period_outflow & full_period_outflow_status == "Inactive") |
            (last_enrl_month_outflow_noninactive != full_period_outflow & full_period_outflow_status != "Inactive")
          ), "both",
        first_enrl_month_inflow != full_period_inflow, "inflow",
        (last_enrl_month_outflow != full_period_outflow & full_period_outflow_status == "Inactive") |
          (last_enrl_month_outflow_noninactive != full_period_outflow & full_period_outflow_status != "Inactive"), "outflow"
        
      )
    )

  if(nrow(bad_records) > 0)  {
    logToConsole(session, "ERROR: There are clients whose first-month Inflow != Full Period Inflow and/or last-month Outflow != Full Period outflow")
    if(IN_DEV_MODE & !isTRUE(getOption("shiny.testmode"))) {
      bad_first_inflow_records <- get_all_enrollments_for_debugging(
        bad_records[first_enrl_month_inflow != full_period_inflow],
        inflows_and_outflows_clean,
        multiple = TRUE
      )
      if(nrow(bad_first_inflow_records) > 0) {
        bad_first_inflow_records <- bad_first_inflow_records %>%
          fgroup_by(PersonalID) %>%
          fmutate(
            has_something_wrong = anyv(InflowTypeDetail, "something's wrong") | 
              anyv(OutflowTypeDetail, "something's wrong"),
            has_continuous_at_start = anyv(InflowTypeDetail, "Continuous at Start")
          ) %>%
          fungroup() %>%
          fsubset(!has_something_wrong)
        
        if(nrow(bad_first_inflow_records) > 0) {
          View(bad_first_inflow_records %>% fselect(c(inflow_debug_cols, "has_continuous_at_start")))
          browser()
        }
      }
      
      bad_last_outflow_records <- get_all_enrollments_for_debugging(
        bad_records[
          (last_enrl_month_outflow != full_period_outflow & full_period_outflow == "Inactive") |
            (last_enrl_month_outflow_noninactive != full_period_outflow & full_period_outflow != "Inactive")
        ],
        inflows_and_outflows_clean,
        multiple = TRUE
      )
      if(nrow(bad_last_outflow_records) > 0) {
        bad_last_outflow_records <- bad_last_outflow_records %>%
          fgroup_by(PersonalID) %>%
          fmutate(
            has_something_wrong = anyv(InflowTypeDetail, "something's wrong") | 
              anyv(OutflowTypeDetail, "something's wrong"),
            has_continuous_at_end = anyv(OutflowTypeDetail, "Continuous at End")
          ) %>%
          fungroup() %>%
          fsubset(!has_something_wrong)
        
        if(nrow(bad_last_outflow_records) > 0) {
          View(bad_last_outflow_records %>% fselect(c(outflow_debug_cols, "has_continuous_at_end")))
          browser()
        }
      }
      # inflows_and_outflows_clean[PersonalID == 565354, .(PersonalID, period, EnrollmentID, ProjectType, EntryDate, ExitAdjust, InflowTypeDetail, OutflowTypeDetail)]
    }
  }
  
  ## ASHomeless and EntryDate on first of month with no recent days_since_last_lh -------
  bad_records <- inflows_and_outflows_clean %>%
    join(enrollment_categories_all, on="PersonalID", how="left", multiple=TRUE) %>%
    fsubset(period != "Full") %>%
    fsubset(
      InflowTypeDetail == "Homeless" & 
        EntryDate == as.Date(period) &
        EntryDate != session$userData$ReportStart &
        (first_active_date_in_period - prev_active) > 14
    )
  if(nrow(bad_records) > 0) {
    if(IN_DEV_MODE & !isTRUE(getOption("shiny.testmode"))) {
      bad_ashomeless <- get_all_enrollments_for_debugging(
        bad_records,
        inflows_and_outflows_clean,
        multiple = TRUE
      )
      View(bad_ashomeless)
      browser()
    }
  }
  
  ## Re-Engaged/Return after Non-Exit ---
  bad_records <- inflows_and_outflows_clean %>%
    fsubset(
      period != "Full", 
      PersonalID, period, InflowTypeDetail, OutflowTypeDetail
    ) %>%
    funique(cols=c("PersonalID", "period", "InflowTypeDetail", "OutflowTypeDetail")) %>%
    setorder(PersonalID, period) %>%
    fmutate(
      inflow_flag = grepl("Return|Re-engaged", InflowTypeDetail),
      prev_outflow = flag(OutflowTypeDetail, g=PersonalID), 
      prev_outflow_flag = !grepl("Exited|Inactive", prev_outflow) & !is.na(prev_outflow)
    ) %>%
    fgroup_by(PersonalID) %>%
    fsummarize(has_issue = any(inflow_flag & prev_outflow_flag, na.rm=TRUE)) %>%
    fungroup() %>%
    fsubset(has_issue)
  if(nrow(bad_records) > 0) {
    if(IN_DEV_MODE) {
      bad_return_after_nonexit <- get_all_enrollments_for_debugging(
        bad_records,
        inflows_and_outflows_clean,
        multiple = TRUE
      ) %>%
        fselect(
          PersonalID, period, EnrollmentID, ProjectType, EntryDate, MoveInDateAdjust, ExitAdjust, lh_dates, InflowTypeDetail, OutflowTypeDetail
        )
      if(nrow(bad_return_after_nonexit) > 0) {
        View(bad_return_after_nonexit)
        browser()
      }
      
    }
  }
  
  ## Non-Re-Engaged/Return after Exit ---
  bad_records <- inflows_and_outflows_clean %>%
    fsubset(
      period != "Full", 
      PersonalID, period, InflowTypeDetail, OutflowTypeDetail
    ) %>%
    funique(cols=c("PersonalID", "period", "InflowTypeDetail", "OutflowTypeDetail")) %>%
    setorder(PersonalID, period) %>%
    fmutate(
      inflow_flag = !grepl("Return|Re-engaged|Unknown|First-Time Homeless|Continuous at Start", InflowTypeDetail),
      prev_outflow = flag(OutflowTypeDetail, g=PersonalID), 
      prev_outflow_flag = grepl("Exited|Inactive", prev_outflow) & !is.na(prev_outflow)
    ) %>%
    fgroup_by(PersonalID) %>%
    fsummarize(has_issue = any(inflow_flag & prev_outflow_flag, na.rm=TRUE)) %>%
    fungroup() %>%
    fsubset(has_issue)
  if(nrow(bad_records) > 0) {
    if(IN_DEV_MODE) {
      bad_nonreturn_after_exit <- get_all_enrollments_for_debugging(
        bad_records,
        inflows_and_outflows_clean,
        multiple = TRUE
      ) %>%
        fselect(
          PersonalID, period, EnrollmentID, ProjectType, EntryDate, MoveInDateAdjust, ExitAdjust, lh_dates, InflowTypeDetail, OutflowTypeDetail
        )
      if(nrow(bad_nonreturn_after_exit) > 0) {
        View(bad_nonreturn_after_exit)
        browser()
      }
      
    }
  }
  
}

syso_enrollments_filtered <- create_filtered_enrollments_reactive("syso")
