get_brand_color <- function(color) {
  brand.yml::brand_color_pluck(brand, color)
}

# Age ---------------------------------------------------------------------

age_years <- function(earlier, later)
{
  floor(decimal_date(later) - decimal_date(earlier))
  
}

# Display Helpers ---------------------------------------------------------

fix_missing_destination <- function(ReferenceNo, Detail = NULL){
  if(!missing(Detail)){
    ReferenceNo <- fcase(
      is.na(ReferenceNo) & Detail == 'Exited, Non-Permanent', 99L,
      is.na(ReferenceNo) & Detail == 'Inactive', -888L,
      !is.na(ReferenceNo) & (ReferenceNo %in% perm_livingsituation) & Detail == 'Inactive', -888L,
      default = as.integer(ReferenceNo)
    )
  } 
  
  ReferenceNo
}

living_situation <- function(ReferenceNo) {
  
  fcase(
    ReferenceNo == 8,"Client doesn't know",
    ReferenceNo == 9,"Client prefers not to answer",
    ReferenceNo == 17,"Other",
    ReferenceNo == 24,"Deceased",
    ReferenceNo == 30,"No exit interview completed",
    ReferenceNo == 37,"Worker unable to determine",
    ReferenceNo == 99,"Data not collected",
    ReferenceNo == 101,"Emergency shelter/ h/motel paid for by a third party/Host Home shelter",
    ReferenceNo == 116,"Place not meant for habitation",
    ReferenceNo == 118,"Safe Haven",
    ReferenceNo == 204,"Psychiatric hospital/ other psychiatric facility",
    ReferenceNo == 205,"Substance abuse treatment facility or detox center",
    ReferenceNo == 206,"Hospital or other residential non-psychiatric medical facility",
    ReferenceNo == 207,"Jail/prison/juvenile detention",
    ReferenceNo == 225,"Long-term care facility or nursing home",
    ReferenceNo == 215,"Foster care home of foster care group home",
    ReferenceNo == 327,"Moved from HOPWA funded project to HOPWA TH",
    ReferenceNo == 302,"Transitional housing",
    ReferenceNo == 332,"Host Home (non-crisis)",
    ReferenceNo == 329,"Residential project or halfway house with no homeless criteria",
    ReferenceNo == 312,"Staying or living with family, temporary tenure",
    ReferenceNo == 313,"Staying or living with friends, temporary tenure",
    ReferenceNo == 314,"H/Motel paid for by household",
    ReferenceNo == 313,"Staying or living with friends, temporary tenure",
    ReferenceNo == 335,"Staying or living with family, temporary tenure",
    ReferenceNo == 336,"Staying or living in a friend's room, apartment or house",
    ReferenceNo == 335,"Staying or living in a family member's room, apartment, or house",
    ReferenceNo == 423,"Staying or living with friends, permanent tenure",
    ReferenceNo == 422,"Staying or living with family, permanent tenure",
    ReferenceNo == 435,"Rental by client, with ongoing housing subsidy",
    ReferenceNo == 410,"Rental by client, no ongoing housing subsidy",
    ReferenceNo == 426,"Moved from one HOPWA funded project to HOPWA PH",
    ReferenceNo == 421,"Owned by client, with ongoing housing subsidy",
    ReferenceNo == 411,"Owned by client, no ongoing housing subsidy",
    ReferenceNo == -888, "Inactive"
  )
}

rental_subsidy_types <- function(ReferenceNo){
  case_when(
    ReferenceNo == 419 ~ "VASH",
    ReferenceNo == 420 ~ "Other subsidy",
    ReferenceNo == 428 ~ "GPD TIP",
    ReferenceNo == 431 ~ "RRH or equivalent",
    ReferenceNo == 433 ~ "HCV vouncer (tenant or project based) (not dedicated)",
    ReferenceNo == 434 ~ "Public housing unit",
    ReferenceNo == 436 ~ "Emergency Housing Voucher",
    ReferenceNo == 437 ~ "Family Unification Program Voucher (FUP)",
    ReferenceNo == 438 ~ "Foster Youth to Independence Initiative (FYI)",
    ReferenceNo == 439 ~ "Permanent Supportive Housing",
    ReferenceNo == 440 ~ "Other permanent housing dedicated for formerly homeless persons",
  )
}

project_type <- function(ReferenceNo){
  fcase(
    ReferenceNo == 1, "Emergency Shelter (NbN)",
    ReferenceNo == 0, "Emergency Shelter (E/E)",
    ReferenceNo == 2, "Transitional Housing",
    ReferenceNo == 3, "Permanent Supportive Housing",
    ReferenceNo == 4, "Street Outreach",
    ReferenceNo == 6, "Services Only",
    ReferenceNo == 7, "Other",
    ReferenceNo == 8, "Safe Haven",
    ReferenceNo == 9, "PH - Housing Only",
    ReferenceNo == 10, "PH - Housing with Services",
    ReferenceNo == 11, "Day Shelter",
    ReferenceNo == 12, "Prevention",
    ReferenceNo == 13, "Rapid Rehousing",
    ReferenceNo == 14, "Coordinated Entry"
  )
}

project_type_abb <- function(ReferenceNo){
  fcase(
    ReferenceNo == 1, "ES (NbN)",
    ReferenceNo == 0, "ES (E/E)",
    ReferenceNo == 2, "TH",
    ReferenceNo == 3, "PSH",
    ReferenceNo == 4, "OUT",
    ReferenceNo == 6, "SSO",
    ReferenceNo == 7, "Other",
    ReferenceNo == 8, "SH",
    ReferenceNo == 9, "OPH no Svcs",
    ReferenceNo == 10, "OPH w/ Svcs",
    ReferenceNo == 11, "DAY",
    ReferenceNo == 12, "HP",
    ReferenceNo == 13, "RRH",
    ReferenceNo == 14, "CE"
  )
}

rel_to_hoh <- function(ReferenceNo){
  fcase(
    ReferenceNo == 1, "HoH",
    ReferenceNo == 2, "HoHs child",
    ReferenceNo == 3, "HoHs partner/spouse",
    ReferenceNo == 4, "HoHs other relation",
    ReferenceNo == 5, "Non-relation member",
    ReferenceNo == 99, "Data not collected"
  )
}

enhanced_yes_no_translator <- function(ReferenceNo) {
  fcase(
    ReferenceNo == 0, "No",
    ReferenceNo == 1, "Yes",
    ReferenceNo == 8, "Client doesn't know",
    ReferenceNo == 9, "Client declined",
    ReferenceNo == 99, "Data not collected",
    default = "something's wrong"
  )
}

translate_HUD_yes_no <- function(column_name){
  fcase(
    column_name == 1, "Yes", 
    column_name == 0, "No",
    column_name %in% c(dkr_dnc), "Unknown",
    default = "something's wrong"
  )
}

# Translate to Values -----------------------------------------------------

replace_yes_no <- function(column_name) {
  fcase(column_name == "No" | is.na(column_name), 0,
            column_name == "Yes", 1,
            default = "something's wrong")
}

# Import Helper -----------------------------------------------------------

parseDate <- function(datevar) {
  newDatevar <- parse_date_time(datevar,
                                orders = c("Ymd", "mdY"))
  return(newDatevar)
}

importFile <- function(upload_filepath = NULL, csvFile, guess_max = 1000) {
  if(isTRUE(str_sub(upload_filepath, -4, -1) != ".zip")) {
    capture.output("User tried uploading a non-zip file!") 
  }

  filename <- str_glue("{csvFile}.csv")
  if(!is.null(upload_filepath))
    filename = utils::unzip(
      zipfile = upload_filepath, 
      files=filename, 
      exdir=dirname(tempfile())
    )
  filename <- paste0(tempdir(), "/", basename(filename))
  
  expected_rclasses <- get_expected_rclasses(csvFile, filename)
   
  # import data
  data <- tryCatch(
    {
      data.table::fread(
        filename,
        col.names = names(expected_rclasses),
        colClasses = unlist(expected_rclasses),
        na.strings = c("NA",'""', ""),
        encoding = "UTF-8"
      )
    },
    error = function(e) {
      # If fread crashes due to malformed quoting/delimiters:
      if (grepl("colClasses|quoting|fields|columns|delimiter|separator|line [0-9]+", e$message, ignore.case = TRUE)) {
        warning(glue::glue("Malformed file: {csvFile}.csv: {e$message}"))
        return(NULL)
      } else {
        warning(glue::glue("Another import error for {csvFile}.csv: {e$message}"))
        return(NULL)
      }
      
    }
  )
  
  if (is.null(data)) return(NULL)
  
  # Validate that all character columns' *bytes* are actually valid UTF-8 rather than
  # relying on heuristic encoding detection (e.g. `readr::guess_encoding`, which 
  # can misclassify mostly-ASCII UTF-8 files as Latin-1), and re-import with 
  # encoding = unknown before decoding from WINDOWS-1252 to UTF-8. This should enable  
  # Eva's dashboard to maintain fidelity to the original special characters 
  # (accents, single curly quotes, non-breaking spaces, etc.), while also correctly 
  # interpreting them as single-character UTF-8 characters, for the purposes of string-length validation
  # 
  # OneA couple more notes on encoding:
  # - A file's encoding determines how characters are represented in raw bytes
  # - Almost all characters, special and otherwise, can be represented in UTF-8 bytes
  # - But if certain special characters are in a non-UTF-8 encoded file, e.g. ANSI/Windows-1252/Latin-1/ISO-8859-1, 
  # they will be stored in those encodings' bytes, and will not be valid UTF-8.
  # - an "unknown" encoding tells `fread` not to tag the bytes and then 
  # `stringi::stri_encode` tells it to encode everything from WINDOWS-1252 
  # (a superset of printable Latin-1) to UTF8.
  char_cols <- char_vars(data, return = "names")
  is_valid_utf8 <- TRUE
  for (col in char_cols) {
    if (!all(validUTF8(data[[col]]))) {
      is_valid_utf8 <- FALSE
      break
    }
  }
  
  if (!is_valid_utf8) {
    data <- data.table::fread(
      filename,
      col.names = names(expected_rclasses),
      colClasses = unlist(expected_rclasses),
      na.strings = c("NA",'""', ""),
      encoding = "unknown"
    )
    settransformv(
      data,
      char_cols,
      \(x) stringi::stri_encode(x, from = "WINDOWS-1252", to = "UTF-8")
    )
  }
  
  data[, (names(data)) := lapply(.SD, function(x) {
    if (is.character(x)) x[x == ""] <- NA
    return(x)
  }), .SDcols = names(data)]
  
  # handle dates - new data.table stores IDate as integer, but we want double for FSA
  settransformv(data, \(x) inherits(x, "IDate"), \(x) structure(as.double(x), class = "Date"))
  
  if(csvFile != "Export" & "DateDeleted" %in% colnames(data)){
    data <- data %>%
      fsubset(is.na(DateDeleted))
  }
  
  # remove the csv
  file.remove(filename)
  return(data)
}

get_expected_rclasses <- function(file, file_path) {
  # returns the expected rclasses of the columns in the file as named list, 
  # using data.table::fread column types,
  expected_rclasses <- cols_and_data_types %>%
    fsubset(CSV == file) %>%
    fmutate(
      type_for_lookup = fifelse(grepl("S", Type), "S", Type),
      DataType = sapply(type_for_lookup, function(t) {
        data_type_mapping[[t]][["RClass"]]
      })
    )
  
  cols_in_file <- tryCatch(
    names(read.csv(file_path, nrows = 0)),
    error = function(e) {
      warning(glue::glue("Failed to read header from {file_path}: {e$message}"))
      return(character(0))
    }
  )
  
  # get the rclasses for those columns that are actually in the file
  rclasses <- sapply(cols_in_file, function(col_name) {
    ifelse(col_name %in% expected_rclasses$Name,
           expected_rclasses$DataType[expected_rclasses$Name == col_name],
           "character")
  })
  
  return(rclasses)
}

logMetadata <- function(session, detail) {
  d <- data.frame(
    SessionToken = session$token,
    Datestamp = Sys.time(),
    Details = detail
  )
  
  filename <- paste0(METADATA_PATH,"/metadata.csv")
  
  invisible(write_csv(
    x = d,
    filename,
    append = TRUE,
    col_names = !file.exists(filename)
  ))
}

headerGeneric <- function(session, tabTitle, extraHTML = NULL) {
  renderUI({

    if(session$userData$valid_file() == 1) {
      list(h2(tabTitle),
           h4(strong("Date Range of Current File: "),
            paste(
             format(session$userData$meta_HUDCSV_Export_Start, "%m-%d-%Y"),
             "to",
             format(session$userData$meta_HUDCSV_Export_End, "%m-%d-%Y")
           )),
           extraHTML
      )
    } else {
      h4("This tab will show relevant data once you have uploaded your HMIS CSV Export.")
    }
  })
}

## function for sizing headers of within-page cards, tabs, and subtabs
## easier to define in one place and universally change if needed
headerTab <- function(tabTitle){
  h4(tabTitle)
}

headerCard <- function(cardTitle){
  h4(cardTitle)
}

headerSubTab <- function(subtabTitle){
  h5(subtabTitle)
}


logSessionData <- function(session) {
  d <- data.frame(
    SessionToken = session$token,
    Datestamp = Sys.time(),
    CoC = if(is.null(session$userData$Export$SourceID)) NA else session$userData$Export$SourceID,
    ExportID = if(is.null(session$userData$Export$ExportID)) NA else session$userData$Export$ExportID,
    SourceContactFirst = if(is.null(session$userData$Export$SourceContactFirst)) NA else session$userData$Export$SourceContactFirst,
    SourceContactLast = if(is.null(session$userData$Export$SourceContactLast)) NA else session$userData$Export$SourceContactLast,
    SourceContactEmail = if(is.null(session$userData$Export$SourceContactEmail)) NA else session$userData$Export$SourceContactEmail,
    SoftwareName = if(is.null(session$userData$Export$SoftwareName)) NA else session$userData$Export$SoftwareName,
    ImplementationID = if(is.null(session$userData$Export$ImplementationID)) NA else session$userData$Export$ImplementationID
  )
  
  export_fields_to_store <- c(
    "CoC" = "SourceID",
    "ExportID" = "ExportID",
    "SourceContactFirst" = "SourceContactFirst",
    "SourceContactLast" = "SourceContactLast",
    "SourceContactEmail" = "SourceContactEmail",
    "SoftwareName" = "SoftwareName",
    "ImplementationID" = "ImplementationID"
  )
    
  for(v in names(export_fields_to_store)) {
    d[v] <- if(v %in% names(session$userData$Export)) session$userData$Export[[v]] else NA
  }
  
  # put the export info in the log
  capture.output(d, file = stderr())
  
    
  filename <- paste0(METADATA_PATH, "/sessiondata.csv")
  write_csv(
    x = d,
    filename,
    append = TRUE,
    col_names = !file.exists(filename)
  )
}

logToConsole <- function(session, msg) {
  message(paste0(
    session$token, "  ",  
    Sys.time(), "  ",
    msg
  ))
}

logToConsoleFull <- function(session, msg) {
  d <- data.frame(
    SessionToken = session$token,
    Datestamp = Sys.time(),
    CoC = if(!is.null(session$userData$Export$SourceID)) session$userData$Export$SourceID else NA,
    ExportID = if(!is.null(session$userData$Export$ExportID)) session$userData$Export$ExportID else NA,
    Msg = msg
  )
  capture.output(d, file = stderr())
}
  
date_stamped_filename <- function(filename, ext = '.xlsx') {
  
  paste(filename, Sys.Date(), ext, sep = "")
}

nice_names <- function(df){
  
  if(is.null(df)){
    return(data.table())
  }
  
  names_from_janitor <- c("Ho h", "Co c", "Adjust")
  hmis_abbreviations <- c("HoH", "CoC", "")
  
  names(hmis_abbreviations) <- names_from_janitor
  
  df_names <- df %>%
    janitor::clean_names(
      "title",
      abbreviations = c("ID",
                        "ESSH",
                        "AMI",
                        "HH",
                        "VAMC",
                        "HP",
                        "RRH",
                        "PSH",
                        "ES",
                        "TH",
                        "SH",
                        "CE",
                        "CSV")) %>%
    colnames()
  
  final_names <- str_replace_all(df_names, hmis_abbreviations)
  
  colnames(df) <- final_names
  
  df
}

nice_names_timeliness <- function(df, record_type){
 
  if(is.null(df)){
    return(NULL)
  }
  mdn_string <- switch(record_type, 
                       'start' = 'Median Days to Project Start Record Entry',
                       'exit' = 'Median Days to Project Exit Record Entry',
                       'nbn' = 'Median Days to Night-by-Night Record Entry',
                       'cls' = 'Median Days to Current Living Situation Record Entry',
                       'ce_assess' = 'Median Days to CE Assessment Record Entry',
                       'ce_event' = 'Median Days to CE Event Record Entry')
  
  colnames(df) <- str_replace_all(names(df), 
                               c('OrganizationName' = 'Organization Name', 
                                 'ProjectID' = 'Project ID',
                                 'ProjectName' = 'Project Name',
                                 'ProjectType' = 'Project Type',
                                 'nlt0' = '< 0 Days',
                                 'n0' = '0 Days',
                                 'n1_3' = '1-3 Days',
                                 'n4_6' = '4-6 Days',
                                 'n7_10' = '7-10 Days',
                                 'n11p' = '11 + Days',
                                 'mdn' = mdn_string))
  df
}

# Sandbox -----------------------------------------------------------------

importFileSandbox <- function(csvFile) {
  filename = str_glue("{csvFile}.csv")
  filepath = paste0(directory, "data/", filename)
  data <- readr::read_csv(filepath
                   ,col_types = get_expected_rclasses(csvFile, filepath)
                   ,na = ""
  )
  return(data)
}


# Generate check data from evachecks.csv ----------------------------------

merge_check_info <- function(data, checkIDs) {
  return(data %>%
    bind_cols(
      evachecks %>% fsubset(ID %in% c(checkIDs))
    )
  )
}
merge_check_info_dt <- function(data, checkIDs) {
  m <- cbind(
    data,
    qDT(evachecks)[ID %in% c(checkIDs)]
  )
  if(nrow(data) == 0) m <- m[-1]
  return(m)
}


############################
# CUSTOM Rprof() FUNCTION
############################
custom_rprof <- function(expr, source_file_name, code_block_name = NULL) {
  startTime <- Sys.time()
  
  # Start profiling
  Rprof(tmp <- tempfile(), line.profiling = TRUE, numfiles=500L)
  
  # Evaluate the expression
  eval(expr)
  if(is.null(code_block_name)) {
    print(paste0(source_file_name, " took: "))
  } else {
    print(paste0(code_block_name, " in ", source_file_name, " took: "))
  }
  # Stop profiling
  Rprof(NULL)
  
  print(Sys.time() - startTime)
  
  # Get profiling summaries
  x <- summaryRprof(tmp, lines = "show")$by.total
  
  # Filter rows related to the source file
  x_final <- x[grepl(source_file_name, row.names(x)), ]
  
  # Order by time
  # x_final <- x_final[order(-x_final$total.time),]
  
  # Print the final results
  print(x_final)
  
  # Remove the temporary file
  unlink(tmp)
  unlink("Rprof.out")
}


# Misc --------------------------------------------------------------------
reset_postvalid_components <- function(session) {
  session$userData$dq_main <- NULL
  session$sendInputMessage('orgList', list(choices = NULL))
  session$sendInputMessage('currentProviderList', list(choices = NULL))
  session$sendCustomMessage('dateRangeCount', list(
    start = NA,
    end = NA
  ))
  session$userData$pdde_main <- NULL
  
  shinyjs::hide("syso_inflow_outflow_download_btn")
  shinyjs::hide("syso_inflow_outflow_download_btn_ppt")
  
  shinyjs::hide("syso_status_download_btn")
  shinyjs::hide("syso_status_download_btn_ppt")
  
  shinyjs::hide("sys_comp_download_btn")
  shinyjs::hide("sys_comp_download_btn_ppt")
  
  shinyjs::hide("syse_types_download_btn")
  shinyjs::hide("syse_types_download_btn_ppt")
  
  shinyjs::hide("syse_time_download_btn")
  shinyjs::hide("syse_time_download_btn_ppt")
 
  shinyjs::hide("syse_subpop_download_btn")
  shinyjs::hide("syse_subpop_download_btn_ppt")
  
  shinyjs::hide("syse_phd_download_btn")
  shinyjs::hide("syse_phd_download_btn_ppt")
}

reset_app <- function(session) {
  reset_session_vars(session)
  reset_postvalid_components(session)
}

# essentially resets the app
reset_session_vars <- function(session) {
  for(v in sessionVars) {
    if(v %in% reactive_session_vars) {
      val <- if(v == "file_structure_analysis_main") NULL else 0
      if(is.null(session$userData[[v]])) 
        session$userData[[v]] <- reactiveVal(val) 
      else 
        session$userData[[v]](val)
    } else 
      session$userData[[v]] <- NULL
  }
}

getNameByValue <- function(vector, val) {
  return(
    sub(
      "^[^.]+\\.",
      "",
      paste(names(unlist(vector))[unlist(vector) == val], collapse = ", ")
    )
  )
}

# for a set of 1/0, or checkbox, variables, check whether no other variables 
# were checked except for the specified ones
no_cols_selected_except <- function(df, list, exception) {
  rowSums(df[exception], na.rm = TRUE) > 0 &
    rowSums(df[setdiff(list, exception)], na.rm = TRUE) == 0
}

any_cols_selected_except <- function(df, list, exception) {
  rowSums(df[list] == 1, na.rm = TRUE) > 0 &
    rowSums(df[exception] == 1, na.rm = TRUE) == 0
}

# for a set of 1/0, or checkbox, variables, check whether at least 
# the specified numbers of variables were checked, except for the specified ones
min_cols_selected_except <- function(df, list, exception, num_cols_selected) {
  rowSums(df[exception], na.rm = TRUE) == 0 &
    rowSums(df[setdiff(list, exception)], na.rm = TRUE) >= num_cols_selected
}


summarize_df <- function(df) {
  lapply(df, function(col) {
    ## summary defaults were modified in R 4.6.0 to work differently than before
    ## adding character.method = NULL should handle character columns consistently with R < 4.6.0
    summary(col, character.method = NULL)
  })
}


replace_char_at <- function(string, position, replacement) {
  paste0(
    substr(string, 1, position - 1),
    replacement,
    substr(string, position + 1, nchar(string))
  )
}

# Debugging Inflow/Outflow-----------------
# This function pulls in all enrollments and columns for a given set of "bad" records
# so we can see their "full picture"
get_all_enrollments_for_debugging <- function(bad_records, universe_w_ppl_flags, multiple=FALSE, extra_cols=NULL) {
  bad_personalIDs <- unique(bad_records$PersonalID)
  
  enrollment_categories_all %>%
    fsubset(PersonalID %in% bad_personalIDs) %>%
    join(
      universe_w_ppl_flags,
      on = c("PersonalID"),
      multiple = multiple,
      drop.dup.cols = 'y',
      keep.col.order = FALSE
    ) %>%
    setorder(PersonalID, period, EntryDate) %>%
    fselect(PersonalID, period, EnrollmentID, ProjectType, EntryDate, MoveInDateAdjust, ExitAdjust, InflowTypeDetail, OutflowTypeDetail, lh_dates)
}

## create Destination Type df column from Destination 
add_destination_type <- function(df, as_factor = FALSE){
  if(!('Destination' %in% names(df))){
    warning('No destination column found. Returning df as-is.')
    return(df)
  }
  df <- df |>
    fmutate(`Destination Type` = fcase(
      Destination %in% perm_livingsituation, 'Permanent',
      Destination %in% 100:199, 'Homeless',
      Destination %in% temp_livingsituation, 'Temporary',
      Destination %in% institutional_livingsituation, 'Institutional',
      Destination %in% other_livingsituation, 'Other/Unknown',
      default = 'Other/Unknown'
    )
    )
  
  if(as_factor){
    df <- df |>
      fmutate(`Destination Type` = factor(`Destination Type`, levels = c('Permanent','Homeless','Institutional','Temporary','Other/Unknown')))
  }
  df
}

## list all destination types and subtypes based on allowed_destinations vector
## used for systems exit data downloads
list_all_destinations <- function(df, fill_zero=FALSE, add_totals = FALSE){
  destinations_df <- data.table(Destination = allowed_destinations) %>% 
    add_destination_type() %>% 
    fmutate(`Destination Type Detail`= living_situation(Destination)) %>% 
    fselect(-Destination)
  
  if(add_totals){
    total_row <- data.table(
      dest_type = c('Permanent','Homeless','Temporary','Institutional','Other/Unknown')
    ) %>% 
      fmutate(
        dest_type = factor(
          dest_type, 
          levels = c('Permanent','Homeless','Institutional','Temporary','Other/Unknown')
        ),
        `Destination Type Detail` = paste0('Total ', dest_type)
      ) %>% 
      frename(dest_type = 'Destination Type')
    
    destinations_df <- rowbind(destinations_df, total_row) %>% 
      roworder(`Destination Type`)
    
  }
  
  ## assumes you are passing a df with columns for Destination Type (Homeless, Temporary, Permanent, Institutionl, Other/Unknown)
  joined_df <- join(destinations_df, df, on=c('Destination Type','Destination Type Detail')) 
  
  if(fill_zero){
    joined_df %>% 
      replace_na(0)
  } else {
    joined_df 
  }
}

# removes special characters from org names when using them for DQ Export file names
standardize_org_name <- function(orgname){
  orgname <- gsub('\\\\','/',orgname)
  stringr::str_replace_all(orgname, "[@\\$%~\\^,/\\[+<>()|\\:&;#?*'\\]]", "_")
}

# show popup if upload scripts encounter errors
show_trycatch_popup <- function(script_name, err = ""){
  script_num <- as.numeric(substr(script_name, 1, 2))
  title <- ifelse(script_num <= 3, "Unsuccessful Upload","Problematic Upload")
  
  popup_txt <- paste0("<b>Location: </b>", script_name,'<br>',
                      '<b>Date of Issue: </b>', Sys.Date(), '<br>',
                      '<b>Time of Issue: </b>', format(Sys.time(),format='%H:%M',usetz = TRUE, tz="EST"))
  
  if(nzchar(err))
    popup_txt <- paste0(popup_txt, "<br><b>Error Message: </b>", err)
  
  showModal(
    modalDialog(
      HTML(
        "<p>Your upload encountered an issue in Eva's processing pipeline. Please report this issue on our <a target = '_blank' href = 'https://github.com/abtassociates/eva/issues'>GitHub</a> page, with the following information:</p><br>",
        popup_txt
      ),
      
      easyClose = TRUE,
      title = title,
      footer = modalButton("OK")
    )
  )
}


# This function converts the English in the provided text into code
# Used in, e.g., machine-readable-specs processing
clean_text <- function(text) {
  text %>%
    # Replace "=" with "==" (but not "==", "!=", "<=", ">=")
    stringi::stri_replace_all_regex("(?<![=!<>])=(?!=)", "==") %>%
    # Replace "in" with "%in%"
    stringi::stri_replace_all_regex("\\bin\\b", "%in%") %>%
    # Replace AND/and/And with &
    stringi::stri_replace_all_regex("\\b(?:AND|and|And)\\b", "&") %>%
    # Replace OR/or/Or with |
    stringi::stri_replace_all_regex("\\b(?:OR|or|Or)\\b", "|") %>%
    # Replace "is not null" with !is.na(...)
    stringi::stri_replace_all_regex("(\\w+)\\s+is not null", "!is.na($1)") %>%
    # Replace "is null" with is.na(...)
    stringi::stri_replace_all_regex("(\\w+)\\s+is null", "is.na($1)") %>%
    # Replace "between" with %between%
    stringi::stri_replace_all_regex("\\bbetween\\b", "%between%")
}
# Get snapshot of System Overview stuff
# key datasets (session$userData$enrollment_categories and period_data), when in dev mode
# are saved along the way in an RDS file in user's sandbox folder
get_snapshot <- function(personalID) {
  # read rds
  enrollment_categories <- readRDS(here("sandbox/enrollment_categories_all.rds"))
  print(enrollment_categories %>% fsubset(PersonalID %in% personalID))
}


## add counts in parens for table formatting
format_compare_value <- function(count, total){
  pct <- scales::percent(count/total, accuracy = 1, scale = 100)
  count <- format(count, big.mark = ",", scientific = FALSE, trim = TRUE)
  sprintf('%s (%s)', pct, count)
}

## % difference: not currently used
calc_pct_diff <- function(val1, val2, format = 'char'){
  if(val1 == 0 | val2 == 0){
    ifelse(format == 'char', '-', NA)
  } else {
    pct_diff <- abs(val1 - val2)/((val1 + val2)/2)
    ifelse(format == 'char', 
           scales::percent(pct_diff, accuracy = 0.1, scale = 100),
           pct_diff)
  }
}

# % change: used for time charts
calc_pct_change <- function(count_prev, count_current, accuracy = 1, format='char'){
  if(length(count_prev) == 0) {
    ifelse(format=='char', '-', NA)
  } else if(count_prev == 0){
    ifelse(format=='char', '-', NA)
  } else {
    pct_change <- (count_current - count_prev) / count_prev
    
    ifelse(format == 'char', 
           scales::percent(pct_change, accuracy = accuracy, scale = 100),
           pct_change)
  }
}

# Helper function for intentionally stopping script execution early.
intentional_stop <- function(session, message) {
  logToConsole(session, message)
  
  stop(
    structure(
      list(message = message), 
      class = c("intentional_stop", "error", "condition")
    )
  )
}

### System PerformancE Export
get_sys_export_id <- function(id_prefix, item) {
  paste0(id_prefix, "_export_", item$suffix, "_", gsub(".", "", item$ext, fixed = TRUE))
}

custom_sys_export_dropdown <- function(id_prefix) {
  export_id <- paste0(id_prefix, "_export_act")
  export_config <- get(paste0(id_prefix, "_export_config"))
  
  # 1. Identify the unique report groups (rows) in order
  unique_suffixes <- unique(sapply(export_config, function(x) x$suffix))
  
  # 2. Build the table rows dynamically
  table_rows <- lapply(unique_suffixes, function(sfx) {
    # Find configuration definitions matching this row group
    row_items <- Filter(function(x) x$suffix == sfx, export_config)
    
    # Retrieve PPT and Data items if they exist
    ppt_item  <- Filter(function(x) x$ext == ".pptx", row_items)
    xlsx_item <- Filter(function(x) x$ext == ".xlsx", row_items)
    
    # Extract row display name
    row_label <- row_items[[1]]$name
    
    # Check if this row is the Subpopulation row
    is_subpop <- grepl("subpop", sfx, ignore.case = TRUE)
    
    # Info icon with hover tooltip (shown when disabled)
    info_icon <- if (is_subpop) {
      tags$span(
        id = paste0(id_prefix, "_subpop_info_icon"),
        title = "You must select one or more subpopulations on the Exits by Subpopulation tab",
        style = "margin-left: 6px; cursor: help; color: #6c757d; display: none;",
        icon("info-circle")
      )
    } else {
      NULL
    }
    
    # Build check inputs or default placeholder if not present in configuration
    ppt_cell <- if (length(ppt_item) > 0) {
      checkboxInput(get_sys_export_id(id_prefix, ppt_item[[1]]), NULL, value = TRUE)
    } else {
      "-"
    }
    
    xlsx_cell <- if (length(xlsx_item) > 0) {
      checkboxInput(get_sys_export_id(id_prefix, xlsx_item[[1]]), NULL, value = TRUE)
    } else {
      "-"
    }
    
    tags$div(
      class = "row g-0 align-items-center py-1",
      tags$div(
        class = "col-5 text-nowrap d-flex align-items-center", 
        tags$span(row_label),
        info_icon
      ),
      tags$div(class = "col-4 d-flex justify-content-center", ppt_cell),
      tags$div(class = "col-3 d-flex justify-content-center", xlsx_cell)
    )
    
  })
  
  # 3. Assemble the Dropdown structure
  tags$div(
    id = paste0(id_prefix, "_export_btn"),
    class = "dropdown d-inline-block",
    style = "display: none",
    tags$button(
      class = "btn btn-default no-caret",
      type = "button",
      `data-bs-toggle` = "dropdown",
      `data-bs-auto-close` = "outside",
      `aria-expanded` = "false",
      icon("download"),
      "Download"
    ),
    tags$div(
      class = "dropdown-menu dropdown-menu-end p-3 export-dropdown-menu",
      style = "width: 480px;",
      
      # Master Header Row
      tags$div(
        class = "row g-0 align-items-center pb-2 mb-2 border-bottom fw-bold",
        tags$div(class = "col-5", style = "font-size: 0.9rem;", "Report"),
        tags$div(class = "col-4 d-flex justify-content-center", 
                 checkboxInput(paste0(id_prefix, "_export_all_pptx"), "Image", value = TRUE)),
        tags$div(class = "col-3 d-flex justify-content-center", 
                 checkboxInput(paste0(id_prefix, "_export_all_xlsx"), "Data", value = TRUE))
      ),
      
      # Dynamically generated rows
      table_rows,
      
      # Unified Export button
      downloadButton(export_id, "Download", style = "width: 100%; margin-top: 10px")
    )
  )
}

# Memory tracking
get_rss <- function() {
  status <- readLines("/proc/self/status")
  as.numeric(
    sub("VmRSS:\\s+([0-9]+) kB", "\\1", status[grep("^VmRSS:", status)])
  ) / 1024^2
}
log_memory <- function(label) {
  message(sprintf(
    "[MEMORY] %-40s %.2f GB",
    label,
    get_rss()
  ))
}

release_worker_memory <- function() {
  # 1. Run full R-level garbage collection
  gc(full = TRUE)
  
  # 2. Tell Linux C-level allocator to return memory to the OS
  if (Sys.info()[["sysname"]] == "Linux") {
    tryCatch({
      # Load glibc C standard library
      libc <- dyn.load("libc.so.6")
      # Call malloc_trim(0)
      .C("malloc_trim", 0L)
    }, error = function(e) NULL)
  }
}

# Format traceback
format_traceback <- function(err) {
  calls <- sys.calls()
  
  # 1. Find where the sourced script was executed
  # Look for the last source() call in the stack
  start_idx <- 1
  for (i in rev(seq_along(calls))) {
    cl_str <- deparse(calls[[i]][[1]])
    if (any(grepl("^source$|^base::source$", cl_str))) {
      # The actual code executed inside the file starts 3 frames after source()
      # (skipping withVisible and eval wrappers)
      start_idx <- min(i + 3, length(calls))
      break
    }
  }
  
  # 2. Trim error handler boilerplates at the end of the stack
  end_idx <- length(calls)
  for (i in seq(length(calls), start_idx)) {
    cl_str <- paste(deparse(calls[[i]][[1]]), collapse = " ")
    if (grepl("format_traceback|\\.handleSimpleError|h\\(", cl_str)) {
      end_idx <- i - 1
    } else {
      break
    }
  }
  
  relevant_calls <- calls[start_idx:end_idx]
  lines <- character()
  
  for (cl in relevant_calls) {
    src <- attr(cl, "srcref")
    
    if (!is.null(src)) {
      srcfile <- basename(attr(src, "srcfile")$filename)
      line_num <- src[1]
      # Extract verbatim formatted text from file
      code_str <- paste(as.character(src), collapse = "\n    ")
      lines <- c(lines, sprintf("--> [%s:%d]\n    %s", srcfile, line_num, code_str))
    } else {
      # For package functions (like reduce(), +, etc.)
      code_str <- paste(deparse(cl, width.cutoff = 80), collapse = "\n    ")
      lines <- c(lines, sprintf("--> (call)\n    %s", code_str))
    }
  }
  
  # Deduplicate consecutive pipe frames
  lines <- lines[c(TRUE, lines[-1] != lines[-length(lines)])]
  
  paste(
    sprintf("\n[ERROR]: %s\n", conditionMessage(err)),
    "----------------------------------------------------------------",
    "Source Traceback (Failure in Target Script):",
    "----------------------------------------------------------------",
    paste(lines, collapse = "\n\n"),
    "----------------------------------------------------------------\n",
    sep = "\n"
  )
}

last_wednesday <- function(year, month) {
  # Get the last day of the month
  last_day <- ceiling_date(ymd(paste(year, month, "01", sep = "-")), "month") - days(1)
  # Find the weekday of the last day (1 = Sunday, 7 = Saturday)
  weekday <- wday(last_day)
  # Calculate the difference to the last Wednesday (4 = Wednesday)
  diff <- ifelse(weekday >= 4, weekday - 4, weekday + 3)
  # Subtract the difference to get the last Wednesday
  last_day - days(diff)
}

get_pits <- function(session){
  # get the last date in activeInventory
  lastday <- as.Date(session$userData$ReportEnd)
  y_last <- year(lastday)
  # the quarters end on the last wednedsay of january, april, july & october
  # create a function to get the exact date given a month and year
  last_wednesday <- function(year, month) {
    # Get the last day of the month
    last_day <- ceiling_date(ymd(paste(year, month, "01", sep = "-")), "month") - days(1)
    # Find the weekday of the last day (1 = Sunday, 7 = Saturday)
    weekday <- wday(last_day)
    # Calculate the difference to the last Wednesday (4 = Wednesday)
    diff <- ifelse(weekday >= 4, weekday - 4, weekday + 3)
    # Subtract the difference to get the last Wednesday
    last_day - days(diff)
  }
  
  q1_PIT <- as.Date(fifelse( last_wednesday(y_last, 1) <= lastday, # if lastday is after the current year's 1st quarter,
                             last_wednesday(y_last,1), # use last wedensday of this january
                             last_wednesday(y_last-1,1))) # else use last wednesday of last january
  q2_PIT <- as.Date(fifelse( last_wednesday(y_last, 4) <= lastday, # if lastday is after the current year's 2nd quarter,
                             last_wednesday(y_last,4), # use last wedensday of this april
                             last_wednesday(y_last-1,4))) # else use last wednesday of last april
  q3_PIT <- as.Date(fifelse( last_wednesday(y_last, 7) <= lastday, # if lastday is after the current year's 3rd quarter,
                             last_wednesday(y_last,7), # use last wedensday of this july
                             last_wednesday(y_last-1,7))) # else use last wednesday of last july
  q4_PIT <- as.Date(fifelse( last_wednesday(y_last, 10) <= lastday, # if lastday is after the current year's 4th quarter,
                             last_wednesday(y_last,10), # use last wedensday of this october
                             last_wednesday(y_last-1,10))) # else use last wednesday of last october
  
  quarters <- c(q1_PIT, q2_PIT, q3_PIT, q4_PIT) # create vector of quarterly dates
  names(quarters) <- c("Q1", "Q2", "Q3", "Q4")
  return(quarters[quarters >= as.Date(session$userData$ReportStart)])
} # get quarterly dates - copied from 08_inv_util.r


calc_homeless_type <- function(enrl_df, lh_info_df, reportStart=session$userData$ReportStart, reportEnd=session$userData$ReportEnd){
 
  spans <- get_active_spans(enrl_df, enrl_df, lh_info_df, reportStart, reportEnd) 
  
  join(enrl_df, spans, how='left') %>% 
    ## field from get_active_spans
    fsubset(active_in_full_period) %>% 
    fgroup_by(PersonalID) %>% 
    fsummarize(
     
      HomelessnessType = fcase(
        (fsum(unsheltered) > 0) & (fsum(sheltered) > 0), 'Sheltered',#'Both'
        fsum(unsheltered) > 0, 'Unsheltered',
        fsum(sheltered) > 0, 'Sheltered',
        (fsum(permanent_housing) > 0) & (fsum(unsheltered) == 0) & (fsum(sheltered) == 0), 'PH Only',
        default='Other'
      )
    )
  
}


get_active_spans <- function(all_filtered_by_period, all_filtered, lh_info_df = session$userData$lh_info,
                             reportStart = session$userData$ReportStart, reportEnd = session$userData$ReportEnd){
  #logToConsole(session, "In get_active_spans")
  lh_info_filtered <- lh_info_df %>%
    # Bring in the adjusted/recoded EntryDate and ExitAdjust after session$userData$lh_info was created,
    join(
      all_filtered %>% fselect(EnrollmentID, EntryDate, ExitAdjust),
      on = "EnrollmentID",
      drop.dup.cols = "x",
      how = "inner",
      multiple = TRUE
    )  %>%
    fselect(
      PersonalID, EnrollmentID, ProjectType, EntryDate, MoveInDateAdjust, ExitAdjust, days_lh_valid, "active_start" = lh_date
    )
  
  entry_as_active <- all_filtered %>%
    fselect(PersonalID, EnrollmentID, ProjectType, EntryDate, MoveInDateAdjust, ExitAdjust, days_lh_valid) %>%
    fmutate(active_start = EntryDate)
  
  exit_as_active <- all_filtered %>%
    fsubset(
      ProjectType %in% nbn_non_res & !Destination %in% other_livingsituation & !is.na(Destination),
      PersonalID, EnrollmentID, ProjectType, EntryDate, MoveInDateAdjust, ExitAdjust, days_lh_valid
    ) %>%
    fmutate(active_start = pmax(ExitAdjust - 15, EntryDate, na.rm=TRUE))
  
  lh_spans <- rbindlist(list(
    lh_info_filtered,
    entry_as_active,
    exit_as_active
  ), use.names=TRUE) %>%
    funique() %>%
    fsubset(active_start >= EntryDate) %>%
    fmutate(
      MoveInDateAdjust = fifelse(MoveInDateAdjust > ExitAdjust, NA, MoveInDateAdjust),
      
      active_end = fcase(
        ProjectType %in% lh_project_types_nonbn, ExitAdjust,
        ProjectType %in% ph_project_types, fcoalesce(MoveInDateAdjust, ExitAdjust),
        default = pmin(active_start + days_lh_valid, ExitAdjust, na.rm=TRUE)
      )
    ) 
  
  ph_housed_spans <- all_filtered %>%
    fsubset(
      ProjectType %in% ph_project_types & !is.na(MoveInDateAdjust),
      PersonalID, EnrollmentID, ProjectType, EntryDate, MoveInDateAdjust, ExitAdjust, days_lh_valid
    ) %>%
    fmutate(
      active_start = MoveInDateAdjust,
      active_end = ExitAdjust
    )
  
  active_info <-  rowbind(
    lh_info_filtered,
    entry_as_active,
    exit_as_active,
    ph_housed_spans,
    fill = TRUE
  ) %>%
    fsubset(active_start >= EntryDate) %>%
    funique() %>%
    fmutate(
      MoveInDateAdjust = fifelse(MoveInDateAdjust > ExitAdjust, NA, MoveInDateAdjust),
      
      active_end = fcase(
        !is.na(active_end), active_end,
        ProjectType %in% lh_project_types_nonbn, ExitAdjust,
        ProjectType %in% ph_project_types, fcoalesce(MoveInDateAdjust, ExitAdjust),
        default = pmin(active_start + days_lh_valid, ExitAdjust, na.rm=TRUE)
      ),
      active_in_full_period = active_start <= reportEnd & active_end >= reportStart,
      days_lh_valid = NULL
    )
  
  return(active_info)
}
