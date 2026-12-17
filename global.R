
Sys.setenv(TZ = "America/New_York")

# Tidyverse packages
library(ggplot2)
library(dplyr)
library(tidyr)
library(readr)
library(purrr)
library(tibble)
library(stringr)
library(forcats)
library(lubridate)
library(rlang)     # For sym(), syms(), parse_expr()

library(shiny)
library(bslib) # bslib: bootstrap UI and theming
library(bsicons) # bsicons: bootstrap icons for tabs
library(shinyWidgets) # shinyWidgets: for System filters (i.e. pickerInputs)
library(scales) # scales: rendering percent labels in ggplot2
library(DT) # DT: interactive data tables
library(writexl) # writexl: for XLSX downloads
library(glue) # glue: string interpolation for cleaner dynamic strings
library(shinyjs) # shinyjs: javascript functionality
library(shinydisconnect)  # shinydisconnect: show message when session crashes
library(here) # here: specify directories relatively
library(shinycssloaders) # shinycssloaders: show loading animation while chart/table loads
library(data.table) # data.table: performance
library(ggalluvial) # ggalluvial: for System Status Sankey chart
library(treemapify) # treemapify: for System Exit Types chart
library(officer) # officer: construct PPTs for download
library(mirai) # mirai: asynch/parallel processing for performance
library(collapse) # collapse: performance
library(flextable) # flextable: tables in PPT. (DT does not work well with PPT)
library(promises) # promises: asynch/parallel processing for performance
library(ggarchery) # ggarchery: arrows for System Exit Comparison dotplots
library(ggnewscale) # used for applying pattern fills to sankey charts
library(brand.yml) # used for extracting style info from brand.yml file

options(shiny.maxRequestSize = 250 * 1024^2) # was 190MB, is now 222 MB, aka 222*1024^2=210763776
options(shiny.fullstacktrace = TRUE)
options(shiny.stacktraceon = TRUE)

set_collapse(na.rm = TRUE, verbose = FALSE, sort = FALSE, mask = "%in%") #masking %in% replaces it with the faster `fmatch`

# source files in /util that end with .R or .r
# except for Construct FSA Specs, since that relies on an external xlsx file 
utils_to_load <- dir("./util")[grepl(".R$|.r$", dir("./util"))]
utils_to_load <- setdiff(utils_to_load, "construct_specs_data.R")
load_first <- c("hardcodes.R", "helper_functions.R")
utils_to_load <- c(load_first, utils_to_load[utils_to_load %!iin% load_first])

for(f in utils_to_load) { source(here("util", f)) }

if(dir.exists(METADATA_PATH)) {
  capture.output("All good", file = stderr())
} else {
  dir.create(METADATA_PATH)
}

# Asynchronous processing, using mirai, of DQ and PDDE to save time------
# for a single user and multiple users
# Create DQ and PDDE script environment
mirai::daemons(1, output = TRUE)
mirai::everywhere({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(purrr)
  library(tibble)
  library(stringr)
  library(forcats)
  library(lubridate)
  library(rlang)     # For sym(), syms(), parse_expr()
  
  library(data.table)
  library(collapse)
  library(here)
  
  options(shiny.maxRequestSize = 200000000) # <- about 200MB, aka 200*1024^2
  options(shiny.fullstacktrace = TRUE)
  options(shiny.stacktraceon = TRUE)
  
  # source non-ui R files in /util 
  source(here("util","hardcodes.R"))
  source(here("util","helper_functions.R"))
  source(here("util","machine_readable_specs_helpers.R"))
  
  load_specs()
  
  set_collapse(na.rm = TRUE, verbose = FALSE) # suppress join printouts
})
onStop(function() daemons(0))

bslib_eva_theme <- bs_theme(
  version = 5,
  brand = TRUE,
  "card-bg" = "white",
  "navbar-bg" = get_brand_color("dark_blue"),
  "accordion-bg" = "white",
  "accordion-border-radius" = "8px",
  "accordion-inner-border-radius" = "8px",
  "sidebar-bg" = "white",
  "dropdown-bg" = "white",
  "input-bg" = "white",
  "nav-underline-link-active-color" = get_brand_color("dark_blue"),
  "modal-content-bg" = "white",
  font_scale = 0.875 # units are rem, 1rem = 16px
)

load_specs()

source('system_performance_ui_functions.R')
source(here("rcode", "server_07.0_system_performance.R"), local = TRUE)

source(here('rcode','mod_filter_panel.R'), local = TRUE)
source(here('rcode','mod_system_demographics.R'), local = TRUE)
source(here('rcode','mod_07.3_unsheltered.R'), local = TRUE)
