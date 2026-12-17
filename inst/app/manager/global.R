#==============================================================================
# Packages
#==============================================================================
suppressPackageStartupMessages(library(bslib))
suppressPackageStartupMessages(library(shinyWidgets))
suppressPackageStartupMessages(library(shiny))
suppressPackageStartupMessages(library(manager))

suppressPackageStartupMessages(library(dplyr))
suppressPackageStartupMessages(library(tidyr))
suppressPackageStartupMessages(library(purrr))

suppressPackageStartupMessages(library(DBI))
suppressPackageStartupMessages(library(pool))
suppressPackageStartupMessages(library(odbc))
suppressPackageStartupMessages(library(dbplyr))

suppressPackageStartupMessages(library(DT))
suppressPackageStartupMessages(library(sf))
suppressPackageStartupMessages(library(leaflet))
suppressPackageStartupMessages(library(mapview))

#==============================================================================
# Options
#==============================================================================

options(
  shiny.maxRequestSize = 100 * 1024^2,
  scipen = 6,
  digits = 8
)

#==============================================================================
# Sources
#==============================================================================

source("app_data.R")

source("modules/mod_select_data.R")
source("modules/mod_data.R")
source("modules/mod_data_page.R")
source("modules/mod_summary.R")
source("modules/mod_distribution.R")
source("modules/mod_guidance.R")
source("modules/mod_trends.R")
source("modules/mod_outliers.R")
source("modules/mod_intervals.R")
source("modules/mod_series_plots.R")
source("modules/mod_boxplots.R")
source("modules/mod_corr_plots.R")
source("modules/mod_geochemistry.R")
source("modules/mod_piper.R")
source("modules/mod_durov.R")
source("modules/mod_schoeller.R")
source("modules/mod_stiff.R")
source("modules/mod_charge_balance.R")
source("modules/mod_major_ions.R")
source("modules/mod_qa_qc.R")
source("modules/mod_qa_overview.R")
source("modules/mod_exploration.R")
source("modules/mod_characterization.R")
source("modules/mod_characterization_overview.R")
source("modules/mod_comparisons.R")

source("modules/ui/mod_select_data_ui.R")
source("modules/ui/mod_data_ui.R")
source("modules/ui/mod_data_page_ui.R")
source("modules/ui/mod_summary_ui.R")
source("modules/ui/mod_distribution_ui.R")
source("modules/ui/mod_guidance_ui.R")
source("modules/ui/mod_series_plots_ui.R")
source("modules/ui/mod_boxplots_ui.R")
source("modules/ui/mod_corr_plots_ui.R")
source("modules/ui/mod_trends_ui.R")
source("modules/ui/mod_outliers_ui.R")
source("modules/ui/mod_intervals_ui.R")
source("modules/ui/mod_geochemistry_ui.R")
source("modules/ui/mod_piper_ui.R")
source("modules/ui/mod_durov_ui.R")
source("modules/ui/mod_schoeller_ui.R")
source("modules/ui/mod_stiff_ui.R")
source("modules/ui/mod_charge_balance_ui.R")
source("modules/ui/mod_major_ions_ui.R")
source("modules/ui/mod_qa_qc_ui.R")
source("modules/ui/mod_qa_overview_ui.R")
source("modules/ui/mod_exploration_ui.R")
source("modules/ui/mod_characterization_ui.R")
source("modules/ui/mod_characterization_overview_ui.R")
source("modules/ui/mod_comparisons_ui.R")
#==============================================================================
# App Data
#==============================================================================

pool <- create_pool()

tables <- create_tables(pool)

query <- create_query(tables)

lookups <- create_lookups(tables)

site_list <- lookups$sites
location_list <- lookups$locations
constituent_list <- lookups$analytes

#==============================================================================
# Cleanup
#==============================================================================

onStop(function() {
  poolClose(pool)
})
