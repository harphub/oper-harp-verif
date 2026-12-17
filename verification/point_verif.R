#!/usr/bin/env Rscript

#================================================#
# MAIN POINT VERIFICATION SCRIPT
#================================================#

#================================================#
# PACKAGES ETC
#================================================#

suppressPackageStartupMessages({
  library(harp)
  library(here)
  library(argparse)
  library(yaml)
  library(dplyr) 
  library(tidyr) 
  library(purrr) # imap
  library(forcats) # fcst_inorder
  library(stringr) # str_to_title
  library(RColorBrewer) # Some colourmaps
  library(gridExtra) # For grid arrange
  library(grid) # For grid arrange
  library(pracma) # For logseq
  library(RSQLite) # For station selection
  library(scales) # For hue_pal()
  library(pals) # For trubetskoy palette
  library(scico) # For more (and better) colour palettes
})

# Check some optional packages
if ("sf" %in% rownames(installed.packages())) {
  library(sf)
  sf_available <- T
  world_data   <- rnaturalearth::ne_countries(scale = "medium", returnclass = "sf")
} else {
  cat("sf package not found - filtering via poly files will not work and will be skipped!\n")
  sf_available <- F
  world_data   <- ggplot2::map_data("world")
}
if ("cowplot" %in% rownames(installed.packages())) {
  library(cowplot)
  cowplot_available <- T
} else {
  cat("cowplot package not found\n")
  cowplot_available <- F
}

source(here::here("verification/fn_station_selection.R"))
source(here::here("verification/fn_verif_helpers.R"))
source(here::here("visualization/fn_plot_point_verif.R"))
source(here::here("visualization/fn_plot_aux_scores.R"))
source(here::here("visualization/fn_plot_helpers.R"))
source(here::here("visualization/fn_scorecard_signif.R"))
source(here::here("visualization/fn_plot_signif_diff.R"))
source(here::here("visualization/fn_plot_tile_scorecard.R"))
source(here::here("verification/new_det_ens_scores.R"))

# Turn off the "summarise() has grouped by ..." messages from summarise
options(dplyr.summarise.inform = FALSE)

#================================================#
# READ COMMAND LINE ARGUMENTS
#================================================#

if (!interactive()) {
  
  parser <- argparse::ArgumentParser()
  parser$add_argument("-start_date",
                      type    = "character",
                      default = " None",
                      help    = "First date to process in YYYYMMDDHH format")
  parser$add_argument("-end_date",
                      type    = "character",
                      default = "None",
                      help    = "Final date to process in YYYYMMDDHH format")
  parser$add_argument("-config_file",
                      type    = "character",
                      default = "None",
                      help    = "Configuration file")
  parser$add_argument("-params_file",
                      type    = "character",
                      default = "verification/set_params.R",
                      help    = "Parameter file")
  parser$add_argument("-params_list",
                      type    = "character",
                      default = "T2m",
                      help    = "Which parameters to verify. This should be a comma
                                 separated string of parameters, for example
                                 T2m,S10m,T,S. These parameters must exist in the 
                                 parameter file. If params_list is not specified, 
                                 only T2m is run. Using params_list = ALL is 
                                 NOT recommended in general as it will use all
                                 parameters in the params_file")
  parser$add_argument("-dynamic_sid_gen",
                      type    = "logical",
                      default = TRUE,
                      help    = "If TRUE, geographic SID lists are generated on 
                                 the fly during the verification based on the 
                                 options avilable in fn_station_selection.R.
                                 If FALSE, the static lists in sid_list.rds will
                                 be used")
  parser$add_argument("-plot_dynamic_sid",
                      type    = "logical",
                      default = FALSE,
                      help    = "If TRUE, a map of the SID lists used for each 
                                 parameter will be plotted in the verification
                                 directory.")
  parser$add_argument("-mod_def_rds",
                      type    = "logical",
                      default = FALSE,
                      help    = "Flag to prepend the project name to the
                                 default rds filenames")
  parser$add_argument("-add_proj_png",
                      type    = "logical",
                      default = FALSE,
                      help    = "Flag to prepend project name to the default png 
                                 filenames")
  parser$add_argument("-rolling_verif",
                      type    = "logical",
                      default = FALSE,
                      help    = "Flag to indicate rolling verification. This 
                                 should only be used for surface variables")
  parser$add_argument("-gen_sc_only",
                      type    = "logical",
                      default = FALSE,
                      help    = "Flag to run scorecard generation and plotting only.
                                 This is not compatible with rolling_verif option")
  parser$add_argument("-use_fixed_dates",
                      type    = "logical",
                      default = TRUE,
                      help    = "Use the input start/end dates in output figs/rds?
                                 If FALSE, the first/last valid fcst_dttm are used")
  parser$add_argument("-skip_aux_plots",
                      type    = "logical",
                      default = FALSE,
                      help    = "Skip the auxiliary plotting function")
  parser$add_argument("-skip_sid_verif",
                      type    = "logical",
                      default = FALSE,
                      help    = "Skip the SID verification i.e. map scores")
  parser$add_argument("-skip_thresh_verif",
                      type    = "logical",
                      default = FALSE,
                      help    = "Skip the threshold verification")

  args               <- parser$parse_args()
  start_date         <- args$start_date
  end_date           <- args$end_date
  config_file        <- args$config_file
  params_file        <- args$params_file
  params_list        <- args$params_list
  dynamic_sid_gen    <- args$dynamic_sid_gen
  plot_dynamic_sid   <- args$plot_dynamic_sid
  mod_def_rds        <- args$mod_def_rds
  add_proj_png       <- args$add_proj_png
  rolling_verif      <- args$rolling_verif
  gen_sc_only        <- args$gen_sc_only
  use_fixed_dates    <- args$use_fixed_dates
  skip_aux_plots     <- args$skip_aux_plots
  skip_sid_verif     <- args$skip_sid_verif
  skip_thresh_verif  <- args$skip_thresh_verif

} else {
  
  # Source options from here instead of CLI
  cat("Assuming we are in debug mode!\n")
  source(here::here("verification/source_options.R"))
  
}

# Check if required arguments are missing
if (any(c(start_date,end_date,config_file) == "None")) {
  stop("You need to provide start_date, end_date, and a config file")
}

# Check if config_file exists
if (!file.exists(here::here(config_file))) {
  stop("Cannot find config file",here::here(config_file))
}

# Check if param file exists
if (!file.exists(here::here(params_file))) {
  stop("Cannot find parameter file",here::here(params_file))
}

# Check start/end dates
sedate     <- check_sedate(start_date,end_date)
start_date <- sedate$start_date
end_date   <- sedate$end_date

# Read in the parameter file
source(here::here(params_file))

#================================================#
# READ OPTIONS FROM THE CONFIG FILE
#================================================#

cat("%%%%%%%%% point_verif: Using config file",config_file,"and parameter file",params_file,"%%%%%%%%%\n")
ttime_start <- Sys.time()

CONFIG          <- load_config(here::here(config_file))
project_name    <- check_config_input(CONFIG,"verif","project_name")
fcst_model      <- check_config_input(CONFIG,"verif","fcst_model")
fcst_ref_model  <- check_config_input(CONFIG,"verif","fcst_ref_model",default=NULL)     
lead_time_str   <- check_config_input(CONFIG,"verif","lead_time")
lead_time_param  <- check_config_input(CONFIG,"verif","lead_time_param",default=NULL)
lt_batch_size   <- check_config_input(CONFIG,"verif","lead_time_batch_size",default=NULL)
lead_time_aux   <- CONFIG$verif$lead_time_aux
by_step         <- check_config_input(CONFIG,"verif","by_step")
fcst_type       <- check_config_input(CONFIG,"verif","fcst_type",default="none")
fcst_path       <- check_config_input(CONFIG,"verif","fcst_path",default="")
fcst_template   <- check_config_input(CONFIG,"verif","fcst_template",default="fctable")
fcst_format     <- check_config_input(CONFIG,"verif","fcst_format",default="fctable")
obs_path        <- check_config_input(CONFIG,"verif","obs_path")
obs_template    <- check_config_input(CONFIG,"verif","obs_template",default="obstable")
obs_format      <- check_config_input(CONFIG,"verif","obs_format",default="obstable")
model_as_obs    <- check_config_input(CONFIG,"verif","model_as_obs",default=FALSE)
if (!isFALSE(model_as_obs)) {
  model_as_obs_name   <- check_config_input(CONFIG,"verif","model_as_obs",z="model_as_obs_name")
  model_as_obs_path   <- check_config_input(CONFIG,"verif","model_as_obs",z="model_as_obs_path")
  model_as_obs_by     <- check_config_input(CONFIG,"verif","model_as_obs",z="model_as_obs_by",default = "1h")
  model_as_obs_tmpl   <- check_config_input(CONFIG,"verif","model_as_obs",z="model_as_obs_tmpl",default = "fctable")
  model_as_obs_format <- check_config_input(CONFIG,"verif","model_as_obs",z="model_as_obs_format",default = "fctable")
} else {
  model_as_obs_name   <- FALSE
}
use_climatology <- check_config_input(CONFIG,"verif","use_climatology",default=FALSE)
if (!isFALSE(use_climatology)) {
  climatology_name   <- check_config_input(CONFIG,"verif","use_climatology",z="climatology_name")
  climatology_path   <- check_config_input(CONFIG,"verif","use_climatology",z="climatology_path")
  climatology_year   <- check_config_input(CONFIG,"verif","use_climatology",z="climatology_year")
  climatology_by     <- check_config_input(CONFIG,"verif","use_climatology",z="climatology_by",default = "1h")
  climatology_tmpl   <- check_config_input(CONFIG,"verif","use_climatology",z="climatology_tmpl",default = "fctable")
  climatology_format <- check_config_input(CONFIG,"verif","use_climatology",z="climatology_format",default = "fctable")
  clim_in_plots      <- check_config_input(CONFIG,"verif","use_climatology",z="clim_in_plots",default = FALSE)
  ava_model          <- check_config_input(CONFIG,"verif","use_climatology",z="ava_model",default=FALSE)
  ava_acc_metric     <- check_config_input(CONFIG,"verif","use_climatology",z="ava_acc_metric",default="msss")
  use_climatology    <- TRUE
} else {
  climatology_name   <- NULL
  clim_in_plots      <- FALSE
}
verif_path      <- check_config_input(CONFIG,"verif","verif_path")
domains         <- check_config_input(CONFIG,"verif","domains",default="All")
domains_UA      <- check_config_input(CONFIG,"verif","domains_UA",default=list(NULL))
members         <- CONFIG$verif$members
lags            <- check_config_input(CONFIG,"verif","lags")
shifts          <- check_config_input(CONFIG,"verif","shifts",default=list(NULL))
num_ref_members <- check_config_input(CONFIG,"verif","num_ref_members",default="Inf")
ua_fcst_cycle   <- check_config_input(CONFIG,"verif","ua_fcst_cycle",default=F)
ua_restrict_vh  <- check_config_input(CONFIG,"verif","ua_restrict_vh",default=T)
lt_split        <- check_config_input(CONFIG,"verif","lt_split",default=F)
force_valid_thr <- check_config_input(CONFIG,"verif","force_valid_thr",default=F)
skip_qc         <- check_config_input(CONFIG,"verif","skip_qc",default=F)
parallel_read   <- check_config_input(CONFIG,"verif","parallel_read",default=F)
parallel_read_c <- check_config_input(CONFIG,"verif","parallel_read_c",default=-1)
drop_any_na     <- check_config_input(CONFIG,"verif","drop_any_na",default=TRUE)
lt_grp_only     <- check_config_input(CONFIG,"verif","lt_grp_only",default=FALSE)
quant_range     <- check_config_input(CONFIG,"verif","quant_range",default=NULL)
if (!is.null(quant_range)) {
  quant_range <- eval(parse(text = quant_range))
}
plot_output     <- check_config_input(CONFIG,"post","plot_output",default="default")
create_png      <- check_config_input(CONFIG,"post","create_png",default=T)
use_parallel    <- check_config_input(CONFIG,"post","use_parallel",default=F)
use_parallel_c  <- check_config_input(CONFIG,"post","use_parallel_c",default = -1)
save_sidrds     <- check_config_input(CONFIG,"post","save_sidrds",default=F)
mc_file         <- check_config_input(CONFIG,"post","mc_file",default=NULL)
cmap            <- check_config_input(CONFIG,"post","cmap",default="Set2")
cmap_hex        <- check_config_input(CONFIG,"post","cmap_hex",default="magma")
map_cbar_d      <- check_config_input(CONFIG,"post","map_cbar_d",default=F)
min_thr_cases   <- check_config_input(CONFIG,"post","min_thr_cases",default=20)
min_ua_lt_cases <- check_config_input(CONFIG,"post","min_ua_lt_cases",default=100)
create_scrd     <- check_config_input(CONFIG,"scorecards","create_scrd",default=F)

# Convert members and lags to named lists for read_point_forecast
members_list    <- get_named_list(members,fcst_model,"members")
lags_list       <- get_named_list(lags,fcst_model,"lags")
shifts_list     <- get_named_list(shifts,fcst_model,"shifts")
fcst_template   <- get_named_list(fcst_template,fcst_model,"fcst_template",skip_parse=T)

# Abort if directories do not exist
check_dir_list <- c(obs_path,verif_path)
if (fcst_path == "") {
  message("No fcst_path provided - file paths will be resolved by file_template only!")
} else {
  check_dir_list <- c(check_dir_list,fcst_path)
}
check_dirs_exist(check_dir_list)

if ((!dir.exists(plot_output)) && (!(plot_output %in% c("default","png")))) {
  stop(plot_output," does not exist")
}

if (plot_output %in% c("default","png")) {
  dstr <- switch(plot_output,
                 "default" = "archive",
                 "png"     = "png")
  plot_output   <- file.path(verif_path,dstr)
  if (!dir.exists(plot_output)) {
    dir.create(plot_output,showWarnings = TRUE,recursive = FALSE)
  }
}

# Create project_name directory if it does not exist
verif_path      <- file.path(verif_path,project_name)
plot_output     <- file.path(plot_output,project_name)
if (!dir.exists(verif_path)) {
  dir.create(verif_path,showWarnings = TRUE,recursive = FALSE)
}
if (!dir.exists(plot_output)) {
  dir.create(plot_output,showWarnings = TRUE,recursive = FALSE)
}

#================================================#
# DEFINE/GENERATE USEFUL VARIABLES
#================================================#

# Generate the parent cycles from start/end_date and by (used for EPS lagging)
all_pc        <- harpCore::seq_dttm(start_date,end_date,by_step)
all_pc        <- harpCore::as_YMDh(harpIO::str_datetime_to_datetime(all_pc))
parent_cycles <- sort(as.numeric(unique(substr(all_pc,9,10))))

# Number of days considered
num_days <- as.numeric(difftime(harpCore::as_dttm(end_date),
                                harpCore::as_dttm(start_date),
                                units = "days"))

# All possible UA variables considered (used during check in boostraping)
all_possible_UA_vars <- c("Z","T","RH","D","S","Q","Td")

# Generate the the stationlists (not required, should be done offline)
gen_station_lists <- FALSE
YYYY              <- substr(end_date,0,4)
sql_file          <- file.path(obs_path,
                               paste0("OBSTABLE_",YYYY,".sqlite"))
sl_dir            <- file.path(here::here("verification"))
sid_lists_fname   <- "sid_lists.rds" 
if ((gen_station_lists) & (!dynamic_sid_gen)) {
  # This is only required to generate the pre-defined station lists.
  # "DINI" and "T2m" are just dummy arguments in this case
  cat("Generating static SID lists in point_verif - do you really want to do this?\n")
  tmp_df   <- fn_station_selection(domain_choice    = "DINI",
                                   param            = "T2m",
                                   generate_domains = TRUE,
                                   domains_to_gen   = "All_Domains",
                                   plot_domains     = TRUE,
                                   sl_dir           = sl_dir,
                                   sql_file         = sql_file,
                                   png_path         = plot_output,
                                   domain_file      = sid_lists_fname,
                                   multlatlon_rmv   = TRUE)
  rm(tmp_df)
}

# Forecast type string
if (fcst_type == "eps") {
  ft_str <- "ens"
} else if (fcst_type == "det") {
  ft_str <- fcst_type
} else {
  stop("fcst_type '",fcst_type,"' is not recognised (only 'det' or 'eps' allowed), aborting!")
}
# Define string for threhsolds
t_s_str <- paste0(ft_str,"_threshold_scores")

# Default missing data
missing_data <- list("verif"   = NA_character_,
                     "sc_data" = NA_character_)

#================================================#
# OPTION CHECKS
#================================================#

# Filter the params_list from "params_file" if specified
if (params_list == "ALL") {
  cat("Verify all parameters in",params_file," (this is NOT recommended!)\n")
} else {
  pt        <- parse_input_params(params_list,params)
  params    <- pt$params
  param_csf <- pt$param_csf
}

# Make the grps for different verification types
# If you are using lead_time_batch_size, do not group over valid_hour, valid_dttm/ymd
# as this is not handled correctly. Also turn off SID verif as this requires valid_hour, 
# and do not run threshold verif over all lead times.
if (!is.null(lt_batch_size)) {
  grps_surface_default   <- harpCore::make_verif_groups(c("lead_time"),
                                                        c("fcst_cycle","station_group"))
  grps_UA_default        <- harpCore::make_verif_groups(c("lead_time"),
                                                        c("fcst_cycle","station_group"))
  grps_SID_default       <- NULL
  grps_threshold_default <- NULL
  skip_sid_verif         <- TRUE
  message("===== WARNING FOR lead_time_batch_size =====")
  message("You have activated lead_time_batch_size. As a result:")
  message("1) grouping over valid hour/dttm is disabled as this functionality is not supported")
  message("2) As a result of 1), upper-air profiles at valid hours are disabled")
  message("3) station maps are disabled as the valid hours are not handled correctly")
  message("4) threshold scores over all lead times are disabled")
  message("To disable this warning, use lead_time_batch_size: NULL")
  message("===== END OF WARNING FOR lead_time_batch_size =====")
} else {
  if (lt_grp_only) {
    sfc_time_vars <- "lead_time"
    ua_time_vars  <- "lead_time"
  } else {
    sfc_time_vars <- c("lead_time","valid_hour","valid_dttm")
    ua_time_vars  <- c("lead_time","valid_hour")
  }
  grps_surface_default   <- harpCore::make_verif_groups(sfc_time_vars,c("fcst_cycle","station_group"))
  grps_UA_default        <- harpCore::make_verif_groups(ua_time_vars,c("fcst_cycle","station_group"))
  grps_SID_default       <- list("SID",c("SID","valid_hour"))
  grps_threshold_default <- list("station_group",c("station_group","fcst_cycle"))
}

# Do not group over "station_group"!
grps_surface_default <- grps_surface_default[grepl("station_group",
                                             grps_surface_default,fixed = TRUE)]
grps_UA_default      <- grps_UA_default[grepl("station_group",
                                             grps_UA_default,fixed = TRUE)]

# Change valid_dttm grouping if you are looking at a longer period of time
valid_dttm_col <- "valid_dttm"
if (num_days > 100) {
  cat("Aggregating data to daily scores for timeseries plots as you are looking at many days!\n")
  valid_dttm_col <- "valid_ymd"
  grps_surface_default <- lapply(grps_surface_default, function(x) {
    x[x == "valid_dttm"] <- "valid_ymd"
    x
  })
}

# Convert num_ref_members to Inf if required
if (!is.na(num_ref_members)) {
  if (num_ref_members == "Inf") {
    num_ref_members = Inf
  }
}

# Rolling verif stuff
if (rolling_verif) {
  
  # Check the number of days - if the period is too long, then abort!
  if (num_days >= 15) {
    cat("Rolling verif is TRUE but num_days=",num_days,", aborting!\n")
    stop("Period too long for rolling scores")
  }
  
  cat("Running in rolling verification mode!\n
      A reduced set of scores will be plotted with no rds files\n")
  cat("Changing plot_output in the config file to include a 'rolling' prefix\n")
  cat("You may need to create this directory if it does not already exist\n")
  po_split                       <- stringr::str_split_1(plot_output,"/")
  po_split[length(po_split) - 1] <- paste0("rolling_",
                                           po_split[length(po_split) - 1])
  plot_output                    <- paste(po_split,collapse = "/")
  create_scrd                    <- FALSE
  if (!dir.exists(plot_output)) {
    dir.create(plot_output,showWarnings = TRUE,recursive = FALSE)
  }
  
}

# Checks for the scorecard generation
if ((rolling_verif) & (gen_sc_only)) {
  stop("Cannot use rolling_verif and gen_sc_only options together!")
}
if (gen_sc_only) {
  if (create_scrd) {
    cat("Only generating scorecard data and plotting\n")
  } else {
    cat("gen_sc_only is TRUE but create_scrd is FALSE in config - the latter has priority!\n")
    silent_stop("Switch create_scrd to TRUE in config")
  }
}
if ((length(params) == 1) & (!gen_sc_only)) {
  cat("Only one input parameter, switching off scorecard generation\n")
  create_scrd <- FALSE
}

# png_projname is prefixed to the default png name
if (add_proj_png) {
  png_projname <- project_name
} else {
  png_projname <- NA_character_
}

# Checks for fixed dates
if (use_fixed_dates) {
  fsd <- start_date
  fed <- end_date
  cat("Using fixed start and end dates",fsd,"-",fed,"\n")
} else {
  fsd <- NA_character_
  fed <- NA_character_
}

# Check for parallel sqlite reading
# Do not start up multiple sessions for reading and image generation (former
# taking preference!)
if (parallel_read) {
  if (all(c("future","furrr") %in% rownames(installed.packages()))) {
    if (parallel_read_c>1) {
      parallel_read_c <- floor(parallel_read_c)
      cat("Starting",parallel_read_c,"workers for sqlite reading\n")
      library(future)
      library(furrr)
      plan(multisession,workers=parallel_read_c)
    } else {
      cat("parallel_read_c =",parallel_read_c,"- it should be a whole number >1!\n")
      parallel_read <- FALSE
    }
  } else {
    cat("parallel_read is TRUE but future and furrr were not found, switching off\n")
    parallel_read <- FALSE
  }
  # Load in future.apply if parallel image gen is on too
  if ((use_parallel) && (create_png)) {
    if ("future.apply" %in% rownames(installed.packages())) {
      library(future.apply)
    } else {
      cat("use_parallel is TRUE but future.apply was not found, switching off\n")
      use_parallel <- FALSE
    }
  }
} else {
  # Check for parallel image generation
  if ((use_parallel) && (create_png)) {
    if ("future.apply" %in% rownames(installed.packages())) {
      if (use_parallel_c>1) {
        use_parallel_c <- floor(use_parallel_c)
        cat("Starting",use_parallel_c,"workers for parallel image generation\n")
        library(future.apply)
        plan(multisession,workers=use_parallel_c)
      } else {
        cat("use_parallel_c =",use_parallel_c,"- it should be a whole number >1!\n")
        use_parallel <- FALSE
      }
    } else {
      cat("use_parallel is TRUE but future.apply was not found, switching off\n")
      use_parallel <- FALSE
    }
  }
}

# Lead times to use in aux plots
if (!is.null(lead_time_aux)) {
  lead_time_aux <- eval(parse(text = lead_time_aux))
} else {
  # Default before this option was introduced
  lead_time_aux <- seq(3,48,3)
}

# Check if model_colours file was provided
cmap <- try_model_colours(mc_file,cmap,fcst_model)

#================================================#
# FIND MODEL WITH MIN NUMBER OF STATIONS TO 
# REDUCE INITIAL IO
#================================================#

# Use param_csf defined when creating "params" above
if (is.null(fcst_ref_model)) {
  model_domain_min <- create_station_filter(start_date,
                                            fcst_model,
                                            param_csf,
                                            fcst_path,
                                            fcst_template,
                                            fcst_format,
                                            sl_dir)
} else {
  if (!(fcst_ref_model %in% fcst_model)) {
    stop("fcst_ref_model ",fcst_ref_model," needs to exist in fcst_model!")
  } else {
    message("Assuming ",fcst_ref_model," is the model with the fewest number of stations")
    model_domain_min <- fcst_ref_model
  }
}

# Get members and lags corresponding to this model_domain_min
if (!is.na(model_domain_min)) {
  members_domain_min <- members_list[[model_domain_min]]
  lags_domain_min    <- lags_list[[model_domain_min]]
  fcst_template_domain_min <- fcst_template[[model_domain_min]]
}

#================================================#
# MAIN VERIFICATION FUNCTION
#================================================#

run_verif <- function(prm_info, prm_name) {
  
  cat("<<<<<<<<<<<< Verifying",prm_name,">>>>>>>>>>>>>>\n")
  
  #================================================#
  # OPTION CHECKS
  #================================================#
  
  if (!is.null(prm_info$vc)) {
    vertical_coordinate <- prm_info$vc
  } else {
    vertical_coordinate <- NA_character_
  }
  
  # Reset to default groups
  grps_param     <- switch(
    vertical_coordinate,
    "pressure" = map(grps_UA_default, ~c(.x, "p")),
    "height"   = map(grps_UA_default, ~c(.x, "z")),
    grps_surface_default
  )
  grps_SID       <- grps_SID_default
  grps_threshold <- grps_threshold_default
  
  if (!is.na(vertical_coordinate)) {
    if (!ua_fcst_cycle) {
      # Remove grouping by fcst_cycle for UA vars
      grps_param <- lapply(grps_param,function(x) x[x != "fcst_cycle"])
      grps_param <- grps_param[lapply(grps_param,length) > 0] 
      grps_param <- unique(grps_param)
    }
    
    # If domains_UA was specified, use this. Otherwise use domains
    if (!is.null(domains_UA[[1]])) {
      domains_to_run <- domains_UA
    } else {
      domains_to_run <- domains
    }
    cat("Using domains",domains_to_run,"for UA variables\n")
    
  } else {
    domains_to_run <- domains
  }
  
  # Do not run threshold scores if in rolling verif (or if it is turned off)
  if ((rolling_verif) || (skip_thresh_verif)){
    thresholds_param <- NULL
  } else {
    thresholds_param <- prm_info$thresholds
  }

  # Select correct lead time for param
  if (prm_name %in% names(lead_time_param)){
    lead_time <- eval(parse(text = lead_time_param[prm_name]))
  } else if ((prm_name %in% all_possible_UA_vars) && ("UA" %in% names(lead_time_param))) {
    lead_time <- eval(parse(text = lead_time_param["UA"]))
  } else {
    lead_time <- eval(parse(text = lead_time_str))
  }
  cat("Using lead times: ", lead_time, "\n")
  
  # Split lead_time vector into smaller batches defined by lt_batch_size
  if (is.null(lt_batch_size)) {
    lt_batch_size <- length(lead_time)
  }
  lead_list <- split(lead_time, ceiling(seq_along(lead_time)/lt_batch_size))
  num_iterations <- length(lead_list)

  # Initialise timings
  dt_read  <- 0
  dt_aux   <- 0
  dt_verif <- 0
  dt_plot  <- 0
  dt_scrd  <- 0
  
  cat("Start the forecast/obs reading\n")
  st_read <- Sys.time()
  
  #================================================#
  # READ POINT FORCEAST
  #================================================#
  
  # This step reads the "smallest" model first, gets all stations, and then
  # uses this list when reading all models
  # Can just read the first lead time as all we want is the available stations, 
  # and this should not change with lead time for the forecasts!
  # Need to be careful with Pcp though!
  if (!is.na(model_domain_min)) {
    if (grepl("AccPcp",prm_name,fixed = T)) {
      acc_period <- gsub("h","",gsub("AccPcp","",prm_name,fixed=T),fixed=T)
      if (!numbers_only(acc_period)) {
        stop("I don't recognise parameter ",prm_name)
      }
      acc_period <- as.double(acc_period)
      lt_tmp <- lead_time[lead_time>=acc_period]
      if (length(lt_tmp)==0) {
        warning_message <- paste0(
          "You are looking at parameter ",
          prm_name,
          " but all of your lead times ",
          paste0(lead_time,collapse = ","),
          " are below the accumulation period - skipping this parameter"
        )
        message(warning_message)
        return(missing_data)
      }
      if (min(lt_tmp) == acc_period){
        lt_tmp <- min(lt_tmp)
      } else {
        lt_tmp <- c(min(lt_tmp)-acc_period,min(lt_tmp))
      }
    } else {
      lt_tmp <- lead_time[1]
    }
    fcst_tmp <- try_rpforecast(start_date,
                               end_date,
                               by_step,
                               model_domain_min,
                               fcst_type,
                               prm_name,
                               lt_tmp,
                               members_domain_min,
                               lags_domain_min,
                               fcst_path,
                               fcst_template_domain_min,
                               fcst_format,
                               NULL,
                               vertical_coordinate,
                               parallel_read = parallel_read,
                               use_ml = FALSE, 
                               drop_any_na = drop_any_na)
    
    if (is.null(fcst_tmp)) {
      message("Failure during the FCTABLE reading process for ",prm_name,
              ", moving on to the next parameter")
      return(missing_data)
    }

    stations_filter <- sort(harpCore::unique_stations(fcst_tmp))
    rm(fcst_tmp)
  } else {
    stations_filter <- NULL
  }

  verif_all <- list()
  fcst_all <- list()
  # Loop over iterations.
  for (i in 1:num_iterations) {

  cat("Lead time:", lead_list[[i]], "( Iteration", i, "of", num_iterations, ")\n")
  cat(rep("=", 80), "\n", sep = "")

  # Accumulated parameters can't be looped
  harp_parameter <- harpIO::parse_harp_parameter(
    prm_name,
    vertical_coordinate = vertical_coordinate
  )

  if (harp_parameter$accum > 0 && all(lead_list[[i]] * 3600 < harp_parameter$accum)) {
    warning_message <- paste0(
      "Cannot accumulate ",
      harpIO:::parse_accum(harp_parameter),
      harp_parameter$acc_unit,
      " ",
      harp_parameter$basename,
      " for lead time: ",
      lead_list[[i]],
      "h. Skipping to next iteration.\n"
    )
    warning(warning_message, call. = FALSE, immediate. = TRUE)
    next()
  }
  
  # Read all the models
  fcst <- try_rpforecast(start_date,
                         end_date,
                         by_step,
                         fcst_model,
                         fcst_type,
                         prm_name,
                         lead_list[[i]],
                         members_list,
                         lags_list,
                         fcst_path,
                         fcst_template,
                         fcst_format,
                         stations_filter,
                         vertical_coordinate,
                         parallel_read = parallel_read,
                         drop_any_na = drop_any_na)
  
  if (is.null(fcst)) {
    message("Failure during the FCTABLE reading process for ",prm_name,
            ", moving on to the next parameter")
    return(missing_data)
  }
  # Save lt_unit attribute before it is dropped by other operations.
  lt_unit <- attr(fcst,"lt_unit")
  
  #================================================#
  # LAG THE FORECAST FOR EPS EXPERIMENTS
  #================================================#
  
  if ((fcst_type == "eps") && (!isTRUE(attr(fcst,"ml")))) {
    
    message("Caution: Doing explicit lagging. With harp v0.3 this will be done as part of read_point_forecast.")
    fcst <- try_epslag(fcst,
                       fcst_model,
                       parent_cycles,
                       vertical_coordinate)
    
    if (is.null(fcst)) {
      message("Failure during the model data lagging process for ",prm_name,
              ", moving on to next parameter")
      return(missing_data)
    }
    
  } 
  
  #================================================#
  # SHIFT THE FORECAST (EXPERIMENTAL)
  #================================================#
  
  if ((!is.null(shifts_list[[1]])) & (fcst_type == "det")) {
    cat("Looks like you are trying to shift the models in time with:\n")
    print(shifts_list)
    fcst <- harpPoint::shift_forecast(
      fcst,
      fcst_shifts = shifts_list,
      keep_unshifted = F
    )
    # And do some renaming (to reduce length of legend)
    shifted_names <- gsub("shifted_","s",names(fcst))
    # If the shift is zero hours, remove this from the model name
    shifted_names <- gsub("_s0h","",shifted_names)
    for (ii in seq(1,length(fcst))) {
      fcst[[ii]][["fcst_model"]] <- shifted_names[ii]
    }
    names(fcst) <- shifted_names
  }
  
  #================================================#
  # ADD IN THE CLIMATOLOGY AS A MODEL
  #================================================#
  use_climatology_local <- use_climatology
  climatology_name_local <- climatology_name
  
  if (use_climatology) {
    
    cat("Now add in climatology from model",climatology_name,"\n")
    
    if (fcst_type != "det") {
      stop("Climatology option only working in determinstic mode so far!")
    }
    
    # Valid days to grab
    clim_days <- fcst[[1]]$valid_dttm %>% 
      unique() %>%
      harpCore::as_ymdh() %>%
      sort() %>% 
      substr(.,5,10)
    clim_sdat <- paste0(climatology_year,min(clim_days))
    clim_edat <- paste0(climatology_year,max(clim_days))
    
    # Then read in climatology data
    clm_prm_name <- prm_name
    if (grepl("AccPcp",prm_name,fixed = T)) {
      clm_prm_name <- paste0("analysis_",clm_prm_name)
    }
    mm        <- list(NULL)
    names(mm) <- climatology_name
    lm        <- list("0h")
    names(lm) <- climatology_name
    clim_data <- try_rpforecast(clim_sdat,
                                clim_edat,
                                climatology_by,
                                climatology_name,
                                fcst_type,
                                clm_prm_name,
                                0,
                                mm,
                                lm,
                                climatology_path,
                                climatology_tmpl,
                                climatology_format,
                                stations_filter,
                                vertical_coordinate)
    if (is.null(clim_data)) {
      
      message("Failure during the climatology FCTABLE reading process for ",prm_name,
              ", not using climatology for this parameter!")
      use_climatology_local <- FALSE
      climatology_name_local <- NULL
      
    } else {
    
      # Then filter to just month, day, hour, SID
      cols_to_sel <- c("valid_dttm","SID","fcst")
      cols_to_sel <- switch(
        vertical_coordinate,
        "pressure" = c(cols_to_sel,"p"),
        "height"   = c(cols_to_sel,"z"),
        cols_to_sel
      )
      clim_data <- clim_data %>% 
        dplyr::select(all_of(cols_to_sel)) %>% 
        dplyr::rename(clm = fcst) %>%
        harpCore::expand_date(.,"valid_dttm") %>%
        dplyr::select(-valid_dttm,-valid_year)
      
      # Make a fake forecast model based on first model and use it for climatology
      qwe <- fcst[[1]] %>% 
        harpCore::expand_date(.,"valid_dttm") %>%
        dplyr::select(-valid_year)
      # If multiple years are present the same day may be matched multiple times, 
      # hence many-to-one. Then replace forecast by climatology values.
      qwe2 <- dplyr::inner_join(qwe,
                                clim_data[[1]],
                                relationship = "many-to-one",
                                by = setdiff(colnames(clim_data[[1]]),"clm")) %>%
        dplyr::mutate(fcst_model = climatology_name,fcst = clm) %>%
        dplyr::select(-clm,-valid_month,-valid_day,-valid_hour,-valid_minute)
      clim_data[[1]] <- qwe2
      # Then add this in to forecast model object
      fcst <- c(fcst,clim_data)
      
      cat("Added climatology successfully!\n")
      
    }
    
  }
  
  #================================================#
  # COMMON CASE, SCALE, FILTER TO MAX FORECAST
  #================================================#

  fcst <- switch(
    vertical_coordinate,
    "pressure" = harpCore::common_cases(fcst, p),
    "height"   = harpCore::common_cases(fcst, z),
    harpCore::common_cases(fcst)
  )
  
  # Scale the forecast object
  fcst <- scale_fcst(fcst,prm_info)
  
  # Filter forecasts to max value if indicated in the param file
  # For ensembles, all members must be <= the maximum
  fcst <- fcst_fctmax_filter(fcst,
                             fcst_type,
                             prm_info,
                             vertical_coordinate)
  
  #================================================#
  # READ OBS, SCALE, AND JOIN
  #================================================#
  
  if (prm_name == "T2m_uncorrected") {
    prm_name_obs <- "T2m"
  } else {
    prm_name_obs <- prm_name
  }
  
  # Read the actual observations or use a model as observations
  if (isFALSE(model_as_obs)){
  obs <- try_rpobs(fcst,
                   prm_name_obs,
                   prm_info,
                   obs_path,
                   obs_template,
                   obs_format,
                   vertical_coordinate)
  if (prm_name_obs != prm_name) {
    obs <- dplyr::rename(obs,!!prm_name:=all_of(prm_name_obs))
  }

  if (is.null(obs)) {
    message("No obs found for ",prm_name,", moving on to the next parameter")
    return(missing_data)
  }
  if (nrow(obs) < 1) {
    message("No obs found for ",prm_name,", moving on to the next parameter")
    return(missing_data)
  }
  # Add a check to see if all values are the same in the case of many (>100) obs.
  # This likely indicates some sort of issue with the OBSTABLE
  num_unique_obs = length(unique(obs[[prm_name]]))
  if ((num_unique_obs == 1) && (nrow(obs) >= 100)) {
    message("There are ",nrow(obs)," obverved values but they are all = ",obs[[prm_name]][1])
    message("Check the OBSTABLE! Moving on to the next parameter")
    return(missing_data)
  }
  
  if (!is.null(prm_info$scale_obs)) {
    obs <- do.call(
      harpCore::scale_param,
      c(list(x = obs,
             col = {{prm_name}}),
             prm_info$scale_obs)
    )
  }
  } else {
    
    cat("Using forecast model",model_as_obs_name,"at lead_time=0 as observations!\n")
    # Now do try_rpforecast 
    all_valid <- harpCore::unique_valid_dttm(fcst[[1]]) %>% sort()
    mm        <- list(NULL)
    names(mm) <- model_as_obs_name
    lm        <- list("0h")
    names(lm) <- model_as_obs_name
    if (grepl("AccPcp",prm_name,fixed = T)) {
      obs_prm_name <- paste0("analysis_",prm_name)
    } else {
      obs_prm_name <- prm_name
    }
    cat("Using parameter name",obs_prm_name,"when reading lead_time=0 forecasts\n")
    obs <- try_rpforecast(all_valid[1],
                          tail(all_valid,1),
                          model_as_obs_by,
                          model_as_obs_name,
                          fcst_type,
                          obs_prm_name,
                          0,
                          mm,
                          lm,
                          model_as_obs_path,
                          model_as_obs_tmpl,
                          model_as_obs_format,
                          stations_filter,
                          vertical_coordinate)
    
    if (is.null(obs)) {
      message("Failure during the FCTABLE reading process for ",prm_name,
              ", moving on to the next parameter")
      return(missing_data)
    }
    
    if (unique(obs[[1]]$parameter) != prm_name) {
      if ((unique(obs[[1]]$parameter) == obs_prm_name) && (grepl("AccPcp",obs_prm_name,fixed = T))) {
        obs[[1]]$parameter <- "Pcp"
      } else {
        stop("Something weird happened with the parameter name when reading forecasts as obs")
      }
    }
    
    # Now scale and drop columns
    obs <- scale_fcst(obs,prm_info)
    obs <- obs %>% dplyr::select(-fcst_model,-fcst_dttm,-lead_time,-fcst_cycle) %>%
      dplyr::rename(!!prm_name:="fcst")
    obs <- obs[[1]]
    
  }
  
  # Check if obs SID is character, can cause issues when joining
  obs_SID_type  <- typeof(obs$SID)
  fcst_SID_type <- typeof(fcst[[1]]$SID)
  if (obs_SID_type == "character") {
    if (fcst_SID_type != "character") {
      message("Converting forecast SID from ",fcst_SID_type," to character to match obs")
      fcst <- fcst %>% harpPoint::mutate_list(SID = as.character(SID))
    }
  }
  
  fcst <- tryCatch(
    {
      harpCore::join_to_fcst(fcst, obs)
    },
    error = function(cond){
      cat("An error was detected during join_to_fcst for",prm_name,"\n")
      cat("Here is the original message:\n")
      message(conditionMessage(cond))
      cat("The obs dataframe has units",unique(obs$units),":\n")
      cat("The fcst dataframe has the following units for each model:\n")
      for (cm in names(fcst)){
        cat(cm,"units:",unique(fcst[[cm]]$units),"\n")
      }
      return(NULL)
    }
  )
  if (is.null(fcst)) {
    message("Failure during join_to_fcst for ",prm_name,
            ", moving on to next parameter")
    return(missing_data)
  }
  
  fcst <- switch(
    vertical_coordinate,
    "pressure" = harpCore::common_cases(fcst, p),
    "height"   = harpCore::common_cases(fcst, z),
    harpCore::common_cases(fcst)
  )
  
  et_read <- Sys.time()
  dt_read <- round(as.numeric(et_read - st_read,units = "secs"))
  cat("Finished the forecast and obs reading\n")

  #================================================#
  # QUALITY CHECKS, ADD VALID_HOUR, IF UA THEN ONLY
  # LOOK AT CERTAIN HOURS
  #================================================#
  
  fcst <- fcst_qc(fcst,
                  {{prm_name}},
                  prm_info,
                  vertical_coordinate,
                  num_days,
                  model_as_obs,
                  skip_qc = skip_qc)
  if (is.null(fcst)) {
    message("Failure after the QC check for parameter ",prm_name,
            ", moving on to next parameter")
    return(missing_data)
  }
  
  # Add in one more common cases check to be safe
  fcst <- switch(
    vertical_coordinate,
    "pressure" = harpCore::common_cases(fcst, p),
    "height"   = harpCore::common_cases(fcst, z),
    harpCore::common_cases(fcst)
  )
  
  if (is.null(fcst)) {
    message("Skipping parameter ",prm_name," as fcst is empty")
    return(missing_data)
  }
  
  # Add valid_hour to fcst
  fcst <- harpCore::expand_date(fcst,valid_dttm)
  fcst <- harpPoint::mutate_list(fcst,
                                 valid_hour = sprintf("%02d",valid_hour))
  if (valid_dttm_col == "valid_ymd" ){
    fcst <- harpPoint::mutate_list(fcst,
                                   valid_ymd = as.POSIXct(as.Date(valid_dttm)))
  }
  
  # If UA variable, restrict to main valid hours i.e. 00, 06, 12, 18 Z
  if (!is.na(vertical_coordinate)) {
    if (ua_restrict_vh) {
      tgvh      <- c("00","06","12","18")
      availvh  <- intersect(unique(fcst[[1]]$valid_hour),
                            tgvh) %>% sort()
      if (length(availvh) > 0) {
        fcst <- fcst %>% filter_list(valid_hour %in% availvh)
        cat("Restricting UA variable",prm_name,"to valid hours",availvh,"Z\n")
      } else {
        cat("Did not find any valid hours",tgvh,"in the data, skipping restriction\n")
      }
    }
  }
  
  #================================================#
  # HANDLE CASE OF ONE MEMBER FROM ENSEMBLES
  #================================================#
  
  # Deal with reading one particular member in each ensemble.
  # As such, fcst_type should be changed to "det" instead of "eps", and some
  # renaming needs to be carried out. This is relevant, e.g., when comparing 
  # control members in ensembles (and avoids having to re-convert)
  
  # Initialise verif_fcst_type as input fcst_type, this is then used in verif fns
  verif_fcst_type <- fcst_type 
  if (fcst_type == "eps") {
    
    # Sum over models and check if only one member exists in each ensemble
    sum_total_members <- 0
    for (cm in names(fcst)) {
      cur_memebrs       <- sum(grepl("mbr0",names(fcst[[cm]]),fixed = TRUE))
      sum_total_members <- sum_total_members + cur_memebrs
    }
    
    if (sum_total_members == length(names(fcst))) {
      cat("This looks like a determinstic comparison of ensemble members!\n")
      cat("Switching to fcst_type = det and renaming models\n")
     
      new_model_name_vec   <- NULL
      fcst                 <- harpCore::as_det(fcst)
      for (cm in names(fcst)) {
        new_model_name             <- paste0(cm,"mbr",
                                             sprintf("%03d",
                                                     members_list[[cm]]))
        new_model_name_vec         <- c(new_model_name_vec,new_model_name)
        fcst[[cm]][["fcst_model"]] <- new_model_name
      }
      names(fcst)          <- new_model_name_vec
      verif_fcst_type      <- "det"
      t_s_str              <- "det_threshold_scores"
      ft_str               <- "det"
    }
  }
  
  #================================================#
  # HANDLE THE STATION GROUPING
  #================================================#
  
  # Add a check to see if a domain choice is a single station
  all_station_groups <- NULL
  
  if (any(domains_to_run %in% harpCore::unique_stations(fcst))) {
    single_sids <- harpCore::unique_stations(fcst)[harpCore::unique_stations(fcst) %in% domains_to_run]
    for (qwe in single_sids) {
      qwee               <- data.frame(qwe,as.character(qwe)) %>% tidyr::as_tibble()
      names(qwee)        <- c("SID","station_group")
      all_station_groups <- dplyr::bind_rows(all_station_groups,qwee)
    }
    rm(qwe,qwee)
    # Remove this from domains_to_run as it does not need to be generated
    domains_to_run <- setdiff(domains_to_run,single_sids)
    cat("Adding single stations",single_sids,"to domains list\n")
  }
  
  # Dynamic generation of station lists
  if (dynamic_sid_gen){
    cs_list <- fn_station_selection(domain_choice = domains_to_run,
                         param            = prm_name,
                         generate_domains = FALSE,
                         domains_to_gen   = domains_to_run,
                         plot_domains     = plot_dynamic_sid,
                         fcst_object      = fcst,
                         obs_object       = obs,
                         poly_dir         = here::here("verification/poly_files"),
                         multlatlon_rmv   = TRUE)
  } else {
    # Get domains from station_selection
    cs_list <- fn_station_selection(domain_choice = base::setdiff(domains_to_run,"All"),
                                    param       = prm_name,
                                    domain_file = sid_lists_fname)
  }
  
  # Convert into suitable format and add
  avail_domains <- base::intersect(names(cs_list),domains_to_run)
  if (length(avail_domains) > 0) {
    for (ad in avail_domains) {
      cl <- cs_list[[ad]] %>% dplyr::mutate("station_group" = ad) %>% 
        dplyr::select(SID,"station_group")
      if ((typeof(cl$SID) != "character") && (typeof(all_station_groups$SID) == "character") ) {
        cl <- cl %>% dplyr::mutate(SID = as.character(SID))
      }
      all_station_groups <- dplyr::bind_rows(all_station_groups,cl)
    }
  }

  # Extract all SIDS as a group
  if (("All" %in% domains_to_run) & (!("All" %in% unique(all_station_groups$station_group)))) {
    all_sids <- data.frame(harpCore::unique_stations(fcst),"All") %>%
      tibble::as_tibble()
    names(all_sids) <- c("SID","station_group")
    # Filter out stations_to_rmv
    all_sids <- all_sids %>%
      dplyr::filter(!(SID %in% cs_list[["stations_to_rmv"]][["SID"]]))
    all_station_groups <- dplyr::bind_rows(all_station_groups,all_sids)
  }
  
  if (is.null(all_station_groups)) {
    message("No domains found, skipping parameter ",prm_name)
    return(missing_data)
  } else {
    fcst <- harpCore::join_to_fcst(fcst,all_station_groups,force = TRUE)
    # Make sure something exists after joining
    if (length(fcst[[1]][["SID"]]) == 0) {
      message("No domain data found after joining, skipping parameter ",prm_name)
      return(missing_data)
    }
  }
  
  # Add back in lt_unit
  attributes(fcst)[["lt_unit"]] <- lt_unit
  # Calculate the number of stations in each station group for each cycle and valid hour.
  # This ensures that the number of stations appearing in the subtitle is more
  # accurate and consistent!
  n_stations_1 <- fcst[[1]] %>% dplyr::group_by(station_group) %>%
    dplyr::summarise(num_stations = length(unique(SID))) %>%
    dplyr::mutate(fcst_cycle = "All", valid_hour = "All")
  n_stations_2  <- fcst[[1]] %>% dplyr::group_by(station_group,fcst_cycle) %>%
    dplyr::summarise(num_stations = length(unique(SID)))  %>%
    dplyr::mutate(valid_hour = "All")
  n_stations_3  <- fcst[[1]] %>% dplyr::group_by(station_group,valid_hour) %>%
    dplyr::summarise(num_stations = length(unique(SID)))  %>%
    dplyr::mutate(fcst_cycle = "All")
  n_stations_4  <- fcst[[1]] %>% dplyr::group_by(station_group,fcst_cycle,valid_hour) %>%
    dplyr::summarise(num_stations = length(unique(SID))) 
  n_stations     <- bind(n_stations_1,n_stations_2,n_stations_3,n_stations_4) %>%
    dplyr::distinct()
  
  # Additional handling of thresholds_param when set to "default" and for
  # using the comparator.
  if (!is.null(thresholds_param)) {
    if (all(thresholds_param == "default")) {
      par_unit         <- unique(fcst[[1]][["units"]])
      gpc              <- get_param_classes(prm_name,par_unit,score = "freq")
      thresholds_param <- gpc$brks
      cat("Using the default threshold breaks",thresholds_param,"for",prm_name,"\n")
    }
  }
  # Get the comparator
  if (is.null(prm_info$comparator)) {
    comparator <- "ge"
  } else {
    comparator <- prm_info$comparator
    # If the comparator is between, create a list of length 2 vectors which are
    # the start and end of each interval. Assuming that thresholds in params
    # file is just a sequence of these.
    if (comparator == "between") {
      if (!is.null(thresholds_param)) {
        thresholds_param <- purrr::map(
          seq_along(thresholds_param)[-length(thresholds_param)],
          ~ thresholds_param[.x:(.x + 1)]
        )
      }
    }
  }

    fcst_all[[i]] <- fcst

    #================================================#
    # VERIFICATION FOR DIFFERENT GROUPS
    #================================================#
    
    st_verif <- Sys.time()
    if (!gen_sc_only) {
    verif_all[[i]] <- fn_run_verif_groups(fcst = fcst,
                                     prm_name = prm_name,
                                     vertical_coordinate = vertical_coordinate,
                                     fcst_type = verif_fcst_type,
                                     num_ref_members = num_ref_members,
                                     grps_param = grps_param,
                                     grps_threshold = grps_threshold,
                                     grps_SID = grps_SID,
                                     all_station_groups = all_station_groups,
                                     thresholds_param = thresholds_param,
                                     comparator = comparator,
                                     create_png = create_png,
                                     force_valid_thr = force_valid_thr,
                                     t_s_str = t_s_str,
                                     valid_dttm_col = valid_dttm_col,
                                     quant_range = quant_range,
                                     run_sid = !skip_sid_verif)
    }
    et_verif <- Sys.time()
    dt_verif <- dt_verif + round(as.numeric(et_verif - st_verif,units = "secs"))

  }  # end loop over lead times
  
  fcst <- dplyr::bind_rows(fcst_all)
  class(fcst) <- c("harp_list", "list") 
  
  # Define a list to store the sc data for this parameter over all domains
  list_scrd_data <- list()
  
  if (!gen_sc_only) {

    verif_all <- verif_all[purrr::map_lgl(verif_all, ~!is.null(.x))]
  
    if (length(verif_all) < 1) {
      stop("No data to verify", call. = FALSE)
    }

    verif <- purrr::map(verif_all, "verif") %>% list_to_harp_verif()
    if (!is.null(verif_all[[1]]$verif_sid)) {
      verif_sid <- purrr::map(verif_all, "verif_sid") %>% list_to_harp_verif()
    } else {
      verif_sid <- NULL
    }

    # If climatology is available, compute some skill scores relative to this
    if (use_climatology_local) {
      
      verif_clim <- verif
      if (verif_fcst_type == "det") {
        verif_clim[[1]] <- verif_clim[[1]] %>% 
          dplyr::mutate(mse = (rmse)**2)
        verif_ss_clim <- verif_clim[[1]] %>%
          dplyr::filter(fcst_model == climatology_name) %>%
          dplyr::mutate(mse_clm = mse) %>%
          dplyr::select(-fcst_model,-bias,-rmse,-mae,-stde,-mse)
        if ("mean_fcst" %in% colnames(verif_ss_clim)) {
          verif_ss_clim <- verif_ss_clim %>% dplyr::select(-mean_fcst,-mean_obs)
        }
        if ("mse_bias" %in% colnames(verif_ss_clim)) {
          verif_ss_clim <- verif_ss_clim %>% dplyr::select(-mse_bias,-mse_var,-mse_miss,-corr,-act,-varr)
        }
        cnames = setdiff(intersect(colnames(verif_ss_clim),
                                   colnames(verif_clim[[1]])),
                         c("fcst_model","mse_clm"))
        verif_clim[[1]] <- dplyr::inner_join(
          verif_clim[[1]],
          verif_ss_clim,
          relationship = "many-to-one",
          by = cnames
        ) %>%
          dplyr::mutate(msss = 1 - (mse/mse_clm))
      }
      
      # Then remove climatology from plotting if desired
      if (!clim_in_plots) {
        verif_clim <- verif_clim %>%
          harpPoint::filter_list(fcst_model != climatology_name)
        if ((is.na(vertical_coordinate)) & (!is.null(verif_sid))) {
          verif_sid    <- verif_sid %>%
            harpPoint::filter_list(fcst_model != climatology_name)
        }
      }
      
      # Now prepare data for accuracy vs activity plot
      if (!isFALSE(ava_model)) {
        nfa <- aux_scores_out$nfa %>% dplyr::ungroup()
        if (!(ava_model %in% unique(nfa$fcst_model))) {
          cat("Did not find ava_model",ava_model,"in the NFA data - skipping AVA plot!\n")
        } else {
          # Grab accuracy data from computed scores
          if (!(ava_acc_metric) %in% colnames(verif_clim[[1]])) {
            cat("Did not find accuracy metric",ava_acc_metric,"for the AVA plots, skipping!\n")
          } else {
            
            acc_data <- verif_clim[[1]] %>%
              dplyr::filter(lead_time %in% unique(nfa$lead_time),
                            station_group %in% unique(nfa$station_group),
                            fcst_model %in% unique(nfa$fcst_model))
            cols_to_sel <- c("fcst_model","lead_time","station_group",
                             "num_stations","num_cases",ava_acc_metric)
  
            if ("fcst_cycle" %in% colnames(acc_data)) {
              acc_data <- acc_data %>%
                dplyr::filter(fcst_cycle %in% unique(nfa$fcst_cycle))
              cols_to_sel <- c(cols_to_sel,"fcst_cycle")
            }
            
            # Handle UA data
            if (max(nfa$iter) > 0) {
              if ("p" %in% colnames(nfa)) {
                acc_data <- acc_data %>%
                  dplyr::filter(p %in% unique(nfa$p))
                cols_to_sel <- c(cols_to_sel,"p")
              } else if ("z" %in% colnames(nfa)) {
                acc_data <- acc_data %>%
                  dplyr::filter(z %in% unique(nfa$z))
                cols_to_sel <- c(cols_to_sel,"z")
              } else {
                stop("How did this happen?")
              }
            }
            
            # Now grab columns that you need 
            acc_data <- acc_data %>% 
              dplyr::select(all_of(cols_to_sel)) %>%
              dplyr::mutate(lead_time = as.integer(lead_time))
            
            # Now merge with nfa data
            common_cols <- intersect(colnames(nfa),
                                     colnames(acc_data))
            nfa <- dplyr::inner_join(nfa,
                                     acc_data,
                                     by = common_cols,
                                     relationship = "one-to-one")
            
            # Now get the reference data and compute relative diff in 
            # accuracy and activity
            ava_acc_metric_ref <- paste0(ava_acc_metric,"_ref")
            nfa_ref <- nfa %>% dplyr::filter(fcst_model == ava_model) %>%
              dplyr::mutate(nfa_ref = nfa,
                            !!ava_acc_metric_ref := get(ava_acc_metric)) %>%
              dplyr::select(-nfa,-all_of(ava_acc_metric),-fcst_model,-fcact,-obact)
            nfa <- nfa %>% dplyr::filter(fcst_model != ava_model)
            gcols <- setdiff(colnames(nfa),
                             c("fcst_model","fcact","obact","nfa",ava_acc_metric))
            nfa <- inner_join(
              nfa,
              nfa_ref,
              relationship = "many-to-one",
              by = gcols
            ) %>%
              dplyr::mutate(act_diff = 100*(nfa - nfa_ref)/(nfa_ref),
                            acc_diff = 100*(get(ava_acc_metric) - get(ava_acc_metric_ref))/(get(ava_acc_metric_ref)))
            
            # Then select cols you need
            cols_to_sel <- c(setdiff(cols_to_sel,ava_acc_metric),"act_diff","acc_diff")
            nfa <- nfa %>% dplyr::select(all_of(cols_to_sel))
            
            # Then pass to plotting
            verif_ava <- verif_clim
            if (length(verif_ava) > 1) {
              verif_ava[[2]] <- NULL
            }
            verif_ava[[1]] <- nfa
            fn_plot_point_verif(verif_ava,
                                plot_output,
                                valid_dttm_col = valid_dttm_col,
                                png_projname   = png_projname,
                                rolling_verif  = rolling_verif,
                                cmap           = cmap,
                                map_cbar_d     = map_cbar_d,
                                fsd            = fsd,
                                fed            = fed,
                                n_stations     = n_stations,
                                use_parallel   = use_parallel,
                                plot_num_cases = FALSE,
                                clim_name      = climatology_name_local,
                                ava_ref        = ava_model,
                                ava_metric     = ava_acc_metric)
          }
        }
        
      }
      
    }
    
    #================================================#
    # AUX SCORES
    #================================================#
    
    st_aux <- Sys.time()
    if ((create_png) & (!skip_aux_plots)) {
      fn_plot_aux_scores(fcst,
                              plot_output,
                              png_projname  = png_projname,
                              rolling_verif = rolling_verif,
                              cmap          = cmap,
                              cmap_hex      = cmap_hex,
                              lt_split      = lt_split,
                              fsd           = fsd,
                              fed           = fed,
                              use_parallel  = use_parallel,
                              vc            = vertical_coordinate,
                              lt_to_use     = lead_time_aux,
                              clim_name     = climatology_name_local,
                              clim_in_plots = clim_in_plots)
    }
    et_aux <- Sys.time()
    dt_aux <- round(as.numeric(et_aux - st_aux,units = "secs"))
    
    #================================================#
    # CALL PLOTTING SCRIPT FOR DIFFERENT GROUPS
    #================================================#
  
    st_plot <- Sys.time()
    if (create_png) {
      
      if (exists("verif_clim")) {
        df_to_plot <- verif_clim
      } else {
        df_to_plot <- verif
      }
      
      fn_plot_point_verif(df_to_plot,
                               plot_output,
                               valid_dttm_col = valid_dttm_col,
                               png_projname  = png_projname,
                               rolling_verif = rolling_verif,
                               cmap          = cmap,
                               map_cbar_d    = map_cbar_d,
                               fsd           = fsd,
                               fed           = fed,
                               n_stations    = n_stations,
                               use_parallel  = use_parallel,
                               clim_name     = climatology_name_local,
                               plot_num_obs  = TRUE,
                               min_thr_cases = min_thr_cases,
                               min_ua_lt_cases = min_ua_lt_cases,
                               quant_range   = quant_range,
                               fcst          = fcst)
      if ((is.na(vertical_coordinate)) & (!is.null(verif_sid))) {
        fn_plot_point_verif(verif_sid,
                                 plot_output,
                                 table_SIDS    = FALSE,
                                 png_projname  = png_projname,
                                 rolling_verif = rolling_verif,
                                 cmap          = cmap,
                                 map_cbar_d    = map_cbar_d,
                                 fsd           = fsd,
                                 fed           = fed,
                                 n_stations    = n_stations,
                                 use_parallel  = use_parallel)
        # Save the verification object used for SIDs if desired
        if ((save_sidrds) && (!rolling_verif)) {
          sidname <- paste(project_name,prm_name,"SID",start_date,end_date,sep = "_")
          saveRDS(object = verif_sid,
                  file   = file.path(plot_output,
                                     paste0(sidname,".rds")))
        }
      }
      
      message("Saved pngs to:")
      message(plot_output)
    }
    
    et_plot <- Sys.time()
    dt_plot <- round(as.numeric(et_plot - st_plot,units = "secs"))
        
    #================================================#
    # SAVE TO RDS
    #================================================#
    
    if (!rolling_verif) {
      
      if (!dir.exists(file.path(verif_path))) {
        dir.create(file.path(verif_path),
                   showWarnings = TRUE,
                   recursive    = FALSE)
      }
      if (mod_def_rds) {
        custom_rds <- "{verif_path}/{projectname}.harpPointVerif.harp.{parameter}.harp.{start_date}-{end_date}.harp.{models}.rds"
        harpIO::save_point_verif(verif,
                                 verif_path          = verif_path,
                                 verif_file_template = custom_rds,
                                 projectname         = project_name)
      } else {
        harpIO::save_point_verif(verif,
                                 verif_path = verif_path)
      }
      
      # Save the verification object used for climatology scores
      if (exists("verif_clim")) {
        vtpname <- paste(project_name,prm_name,start_date,end_date,"climscores",sep = "_")
        saveRDS(object = verif_clim,
                file   = file.path(plot_output,
                                   paste0(vtpname,".rds")))
      }
      
    }
        
  } else { # if gen_sc_only=TRUE
        
    # Set "verif" output to a dummy output in this case (but not NA)
    verif <- "Skipped due to gen_sc_only"
        
  } # Close the if (!gen_sc_only) condition
      
      
  #================================================#
  # SCORECARDS
  #================================================#
  
  st_scrd <- Sys.time()
  if (create_scrd) {
    
    for (scrd_domain in unique(fcst[[1]][["station_group"]])) {
      
      fcst_scrd      <- filter_list(fcst,station_group == scrd_domain)
      # Then remove climatology from plotting if desired
      if (!clim_in_plots) {
        avail_names  <- names(fcst_scrd)
        if (!is.null(climatology_name)) {
          avail_names  <- avail_names[avail_names != climatology_name]
        }
        fcst_scrd    <- fcst_scrd[avail_names]
      }
      list_scrd_data <- gen_sc(list_scrd_data,
                               fcst_scrd,
                               {{prm_name}},
                               scrd_domain,
                               CONFIG,
                               verif_fcst_type,
                               vertical_coordinate,
                               all_possible_UA_vars,
                               num_ref_members)
      rm(fcst_scrd)
    }
  }
  et_scrd <- Sys.time()
  dt_scrd <- round(as.numeric(et_scrd - st_scrd,units = "secs"))
  
  # Timings
  cat("Timing (s): Reading the data:",dt_read,"\n")
  cat("Timing (s): Aux plotting    :",dt_aux,"\n")
  cat("Timing (s): All verif       :",dt_verif,"\n")
  cat("Timing (s): Plotting        :",dt_plot,"\n")
  cat("Timing (s): Scorecard data  :",dt_scrd,"\n")
  
  # Return the data to the calling environment
  return(list("verif"   = verif,
              "sc_data" = list_scrd_data))
  
}

#================================================#
# CALL VERIF FUNCTION OVER ALL PARAMS
#================================================#

verif <- purrr::imap(params, run_verif)

# Check if any NAs exist in the verif output due to missing data
sc_data_exists <- FALSE
for (jj in names(params)) {
  if (all(is.na(verif[[jj]][["verif"]]))) {
    verif[[jj]] <- NULL # Remove this parameter from the list
  } else {
    # Check if scorecard data exists for at least one parameter
    if (length(verif[[jj]][["sc_data"]]) > 0) {
      sc_data_exists <- TRUE
    }
  }
}

#================================================#
# SCORECARD PLOTTING
#================================================#

# Generate scorecards/diffs if desired
if ((create_scrd) & (sc_data_exists)) {
  
  fn_gen_sc_plots(verif,
                  CONFIG,
                  plot_output,
                  verif_path,
                  fsd,
                  fed,
                  png_projname = png_projname,
                  model_as_obs = model_as_obs_name,
                  tile_lts = seq(3,72,3))
  
}

ttime_end <- Sys.time()
ttime     <- round(as.numeric(ttime_end - ttime_start,units = "mins"),1)
cat("%%%%%%%%%%%% point_verif: Finished config file",config_file,"in",ttime,"mins %%%%%%%%%%%%\n")
