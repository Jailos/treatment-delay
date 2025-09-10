# ====================================================================
# 001_master_clean_v2.R
# Orchestrator for Treatment Delay Analysis (Updated Integration)
# ====================================================================

message(">>> Starting pipeline at: ", format(Sys.time(), "%Y-%m-%d %H:%M:%S"))

suppressPackageStartupMessages({
  library(tidyverse)
  library(stringr)
  library(glue)
  library(fs)
})

`%||%` <- function(a,b) if (!is.null(a)) a else b

project_dir <- here::here() %||% getwd()

config <- list(
  paths = list(
    project_dir = project_dir,
    delaydata_2024 = "/mnt/Z/Jailos/new_runx/delaydata_2024.RData",
    aug23_comp2    = "/mnt/Z/Jailos/new_runx/aug23.comp2.RData",
    nb_mat         = "/mnt/Z/delay/shapefiles/nb.am.mat.pred_africa.Rdata",
    antimal_csv    = "antimalusage_covariates.csv",
    antimal_csv_new= "antimalusage_covariates_new.csv",
    gbd2021_ts     = "/mnt/Z/GBD2021/.../TS_predictions_GAMkNN.csv",
    gbd2023_ts     = "/mnt/Z/GBD2023/.../TS_predictions_GAMkNN.csv"
  )
)

source_first_that_exists <- function(candidates, base_dir = ".") {
  for (f in candidates) {
    path <- file.path(base_dir, f)
    if (fs::file_exists(path)) {
      message(glue("  -> sourcing: {path}"))
      source(path, chdir = TRUE)
      return(invisible(path))
    }
  }
  stop(glue("None of the candidate files exist: {paste(candidates, collapse=', ')}"))
}

cands <- list(
  prepare_covariates = c("01_prepare_covariates.R", "2.prepare_covariatesx_trended.R"),
  compile_data       = c("02_compile_data.R", "3.compile_data.R"),
  table_to_raster    = c("03_table_to_raster.R", "4.table.to.raster.by.admin.delaytreat_bym_ru_CIs.R"),
  create_maps        = c("04_create_maps.R", "5.create.delay_R_maps_CIs.R"),
  create_bymgraph    = c("create_bymgraph.R", "CopyOfcreate_bymgraph_africa.R"),
  main_model_variants= c(
    "06_model_variants/model1.1_variant1.R",
    "06_model_variants/model1.1_variant2.R",
    "model1.1_el_ar1__edited_ar1xx_inc2_new-final_weighted-subregions2-reviewer.R",
    "model1.1_el_ar1__edited_ar1xx_inc2_new-final_weighted-subregions2-reviewer3.R",
    "CopyOfmodel1.1_el_ar1__edited_ar1xx_inc2_new-final_weighted-subregions-2modified-urban.R"
  ),
  plots              = c("07_plots.R", "delay_paper_plots_v3.R", "CopyOfDelay_plot_Works_v4.R")
)

if (TRUE) source_first_that_exists(cands$prepare_covariates, base_dir = "pipeline")
if (TRUE) source_first_that_exists(cands$compile_data, base_dir = "pipeline")
if (TRUE) source_first_that_exists(cands$table_to_raster, base_dir = "pipeline")
if (TRUE) source_first_that_exists(cands$create_maps, base_dir = "pipeline")
if (TRUE) source_first_that_exists(cands$create_bymgraph, base_dir = "pipeline")
if (TRUE) source_first_that_exists(cands$main_model_variants, base_dir = "pipeline")
if (TRUE) source_first_that_exists(cands$plots, base_dir = "pipeline")

message(">>> Finished pipeline at: ", format(Sys.time(), "%Y-%m-%d %H:%M:%S"))
