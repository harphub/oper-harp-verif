
#================================================#
# HELPER FUNCTIONS FOR SURFACE AND UA PLOTTING
# 
# NOTE: THIS SCRIPT IS TO BE DEPRECATED AND 
# SHOULD BE USED WITH CAUTION!
#================================================#

numbers_only <- function(x) !grepl("\\D", x)

#================================================#
# FILTER NUMBER OF CASES FOR THRESHOLD SCORES
#================================================#

filter_thr_cases <- function(verif,
                             fcst_type,
                             min_thr_cases = 20) {
  
  # Filter threshold scores to cases where we have a significant number of cases
  t_s_str <- paste0(fcst_type,"_threshold_scores")
  if (!is.null(verif[[t_s_str]])) {
    if (fcst_type == "det") {
      obs_col_name <- "num_cases_for_threshold_observed"
    } else if (fcst_type == "ens") {
      obs_col_name <- "num_cases_observed"
    } else {
      stop("How did this happen?")
    }
    if (max(verif[[t_s_str]][[obs_col_name]]) < min_thr_cases) {
      message(paste0("The max number of observed cases in the threshold scores = ",
                     max(verif[[t_s_str]][[obs_col_name]]),
                     " is less than min_thr_cases = ",min_thr_cases,
                     ", skipping filtering!"))
    } else {
      verif[[t_s_str]] <- verif[[t_s_str]] %>% 
        dplyr::filter(get(obs_col_name) >= min_thr_cases)
    }
  }
  
  return(verif)
  
}

#================================================#
# FILTER UA LEADTIME SCORES TO MIN CASES
#================================================#

filter_ua_cases <- function(verif,
                            param,
                            fcst_type,
                            rolling_verif,
                            all_possible_UA_vars,
                            min_cases_filter = 100){

  # When plotting, filter out situations where very few cases exist
  # Only do this for UA leadtime scores, generally not required for surface
  if (rolling_verif) {
    min_cases_filter <- 1
  }
  
  if (param %in% all_possible_UA_vars) {
    verif <- filter_verif(verif,
                          fcst_type,
                          min_cases_filter)
  }
  
  return(verif)
  
}

#================================================#
# GENERATE SCORECARD PLOTS
#================================================#

fn_gen_sc_plots <- function(verif,
                            CONFIG,
                            plot_output,
                            verif_path,
                            fsd,
                            fed,
                            lplot = FALSE,
                            tile_only = FALSE,
                            model_as_obs = FALSE,
                            png_projname = NA_character_,
                            tile_lts = seq(0,66,3)) {
  
  model_names <- NULL
  score_names <- NULL
  if (lplot) {
  model_names <- unique(verif[[1]][[1]][[1]][["fcst_model"]])
  score_names <- unique(verif[[1]][[1]][[1]][["score"]])
  } else {
  for (ii in seq(1,length(verif))) {
    if (length(verif[[ii]][["sc_data"]]) > 0) {
      # First domain, first tibble (i.e. summary scores)
      qwe         <- unique(verif[[ii]][["sc_data"]][[1]][[1]][["fcst_model"]])
      qwe2        <- unique(verif[[ii]][["sc_data"]][[1]][[1]][["score"]])
      model_names <- unique(c(model_names,qwe))
      score_names <- unique(c(score_names,qwe2))
    }
  }
  }
  sc_models <- unique(c(CONFIG$scorecards$ref_model,model_names))
  
  # Check fcst/ref model consistency
  for (ii in seq(1,length(sc_models))) {
    scm <- sc_models[ii]
    if (!(scm %in% model_names)) {
      # Look for renamed version
      if (any(grepl(scm,model_names,fixed = TRUE))) {
        scm_renamed <- model_names[grepl(scm,model_names,fixed = TRUE)]
        if (length(scm_renamed) == 1) {
          cat("Using model name",scm_renamed,"instead of",scm,"\n")
          sc_models[ii] <- scm_renamed
        } else {
          stop("Fringe case in scorecard model check, what's going on?")
        }
      } else {
        stop("Model ",scm," was not found in scorecard data, aborting!")
      }
    }
  }
  
  # Check score consistency
  if (all(CONFIG$scorecards$scores %in% score_names)) {
    sc_scores <- CONFIG$scorecards$scores
  } else {
    cat("Switch scorecard scores to default\n")
    if ("mean_bias" %in% score_names) {
      sc_scores <- c("mean_bias","rmse","crps","spread")
    } else {
      sc_scores <- c("bias","rmse","stde")
    }
  }
  
  # Loop over all models and plot scores relative to ref_model
  reference <- CONFIG$scorecards$ref_model
  models_to_consider <- setdiff(sc_models,reference)
  if (length(models_to_consider) == 0) {
    stop("Something weird happened in the scorecard generation!")
  }
  
  # Remove AccPcp6h is looking at MERA vs MERA analysis
  params_to_use <- CONFIG$scorecards$parameters
  if (reference == "MERA") {
    if (!isFALSE(model_as_obs)) {
      if (model_as_obs %in% c("MERA_analysis","MERA")) {
        params_to_use <- params_to_use[params_to_use != "AccPcp6h"]
      }
    }
  }

  for (cmodel in models_to_consider) {
  scard_fname_out <- NA_character_
  if (!tile_only) {
  scard_fname_out <- fn_scorecard_signif(verif,
                                         sc_scores,
                                         params_to_use,
                                         cmodel,
                                         reference,
                                         plot_output,
                                         plot_signif = CONFIG$scorecards$plot_signif,
                                         verif_path = verif_path,
                                         png_projname = png_projname,
                                         fsd  = fsd,
                                         fed  = fed)
  }
  # Plot the "tile" scorecards
  if (!is.na(scard_fname_out) || (lplot)) {
    if (file.exists(scard_fname_out) || (lplot)) {
      if (lplot) {
        sc_data <- verif
      } else {
        sc_data <- readRDS(scard_fname_out)
      }
      fn_plot_tile_scorecard(sc_data,
                             sc_scores,
                             cmodel,
                             reference,
                             plot_output,
                             params_to_plot = params_to_use,
                             significance = 0.95,
                             png_projname = png_projname,
                             leadtimes = tile_lts,
                             fsd  = fsd,
                             fed  = fed)
      # And then do it for each individual score over different signifs
      for (cs in sc_scores) {
        fn_plot_tile_scorecard(sc_data,
                               cs,
                               cmodel,
                               reference,
                               plot_output,
                               params_to_plot = params_to_use,
                               significance = c(0.68,0.95,0.997),
                               png_projname = png_projname,
                               leadtimes = tile_lts,
                               fsd  = fsd,
                               fed  = fed)
      }
    }
  }
  } # Model loop
  
}

#================================================#
# DROP VERIF ATTRIBUTES
#================================================#

fn_drop_verif_attr <- function(verif) {
  
  for (ca in c("dttm","stations","group_vars","all_lts_avail")) {
    attr(verif,ca) <- NULL
  }
  return(verif)
}

#================================================#
# PARALLEL PLOTTING FUNCTION
#================================================#

fn_plot_parallel <- function(plot_list,fxoption_list,world = NULL) {
  
  message("Total number of plots to generate: ",length(plot_list))
  future_lapply(seq_along(plot_list),
                future.seed = TRUE,
                function(i) {
                  
    options(dplyr.summarise.inform = FALSE)
    x <- plot_list[[i]]
    
    tryCatch({

    if (x$p_map) {
      
      p_c <- fn_plot_map(x$verif,
                         x$title,
                         x$subtitle,
                         fxoption_list,
                         x$vroptions,
                         world = world)
      if (is.object(p_c)) {
        fn_save_png(p_c           = p_c,
                    fxoption_list = fxoption_list,
                    vroption_list = x$vroptions,
                    fcst_type     = x$fcst_type,
                    score         = x$score,
                    vlt           = x$vlt,
                    map_ind       = TRUE)
      }
      
    } else if (x$p_prof) {
      
      p_c <- fn_plot_profile(x$verif,
                             x$title,
                             x$subtitle,
                             x$p_cases,
                             fxoption_list,
                             x$vroptions)
      fn_save_png(p_c           = p_c,
                  fxoption_list = fxoption_list,
                  vroption_list = x$vroptions,
                  fcst_type     = x$fcst_type,
                  score         = x$score,
                  vlt           = x$vlt)
      
    } else {
      
      p_c  <- fn_plot_point(x$verif,
                            x$title,
                            x$subtitle,
                            fxoption_list,
                            x$vroptions,
                            vlt = x$vlt,
                            vth = x$vth)
      if (x$p_cases) {
        p_numcases <- fn_plot_numcases(x$verif,
                                       fxoption_list,
                                       x$vroptions)
        if ((!is.null(x$ncc_h1)) && (!is.null(x$ncc_h2))) {
          p_c        <- fn_nc_combine(p_c,
                                      p_numcases,
                                      h1 = x$ncc_h1,
                                      h2 = x$ncc_h2)
        } else {
          p_c        <- fn_nc_combine(p_c,p_numcases)
        }
      }
      if (x$fcst_type != "NA"){
        fn_save_png(p_c           = p_c,
                    fxoption_list = fxoption_list,
                    vroption_list = x$vroptions,
                    fcst_type     = x$fcst_type,
                    score         = x$score,
                    vlt           = x$vlt,
                    vth           = x$vth)
      }
      
    } # p_map/p_prof
      
    TRUE
    }, error = function(e) {
    message("FAILED: ",i)
    message(conditionMessage(e))
    str(x)
    FALSE
    })
  })
  
}

#================================================#
# HELPER FUNCTION TO GET NUMBER OF STATIONS FROM DF
#================================================#

fn_get_n_stations <- function(n_stations,station_group_var,station,cycle,vhour){

  n_out <- NULL
  # Add a check that the value for station exists in n_stations. Avoids unnecessary
  # warning messages which are not necessarily useful (as "All" can appear in
  # station_group as a result of fn_check_verif, but this is not actually an error)
  if ((!is.null(n_stations)) && (station %in% unique(n_stations[[station_group_var]]))) {
    if (all(c(station_group_var,"fcst_cycle","valid_hour") %in% names(n_stations))) {
      
      ns_val <- n_stations %>% filter(get(station_group_var) == station,
                                      fcst_cycle == cycle,
                                      valid_hour == vhour)
      ns_val <- ns_val$num_stations
      if (length(ns_val == 1)) {
        n_out <- ns_val
      } else {
        cat("Found n_stations but did not find unique info for stations",station,", cycle",cycle,"\n")
      }
    }
  }
  return(n_out)
}

#================================================#
# HELPER FUNCTION TO COMBINE IMAGE WITH NUM_CASES
#================================================#

fn_nc_combine <- function(p,p_nc,h1=4,h2=1) {
  
  if (!is.object(p) || !is.object(p_nc)) {
    
    p_c <- NA_character_
    
  } else {
  
  if (!exists("cowplot_available")) {
    if ("cowplot" %in% rownames(installed.packages())) {
      library(cowplot)
      cowplot_available <- T
    } else {
      cowplot_available <- F
    }
  }
  
  if (cowplot_available) {
    p_c <- cowplot::plot_grid(p,
                              p_nc,
                              align = "v",
                              ncol  = 1,
                              nrow  = 2,
                              rel_heights = c(h1/5,h2/5))
  } else {
    p_c <- gridExtra::grid.arrange(p,
                                   p_nc,
                                   ncol = 1,
                                   nrow = 2,
                                   heights = c(h1,h2))
  }
    
  }
  
  return(p_c)
  
}

#================================================#
# HELPER FUNCTION TO DEFINE THE PNG NAME
#================================================#

fn_png_name <- function(fcst_type,
                        score,
                        xg_str,
                        param,
                        cycle,
                        sdate,
                        edate,
                        station,
                        vlt="NA",
                        vth="NA",
                        projectname=NA_character_){
  
  # Save pngs using the following file template:
  # PARAM-FTYPE-SCORE-XAXIS-FC-DTGSTART-DTGEND-STATION-VALID(LT)-THRESHOLD.png
  SCORE       <- paste0(fcst_type,"-",score,"-",xg_str)
  png_fname   <- paste(param,SCORE,cycle,sdate,edate,station,vlt,vth,sep = "-")
  png_fname   <- paste0(png_fname,".png")
  if (!is.na(projectname)) {
    png_fname <- paste0(projectname,"-",png_fname)
  }
  
  return(png_fname)
}

#================================================#
# HELPER FUNCTION FOR SAVING PNGS
#================================================#

fn_save_png <- function(p_c,
                        fxoption_list,
                        vroption_list,
                        fcst_type,
                        score,
                        vlt     = "NA",
                        vth     = "NA",
                        map_ind = FALSE){
  

  png_fname <- fn_png_name(fcst_type,
                           score,
                           vroption_list$xg_str,
                           fxoption_list$param,
                           vroption_list$cycle,
                           fxoption_list$sdate,
                           fxoption_list$edate,
                           vroption_list$station,
                           vlt = vlt,
                           vth = vth,
                           projectname = fxoption_list$png_projname)
  
  #if (!is.object(p_c)){
  if (!inherits(p_c, c("ggplot","gtable","grob","ggdraw"))) {
  
    cat("The figure for",png_fname,"does not exist\n") 
    
  } else {
  
  fw <- if (map_ind) fxoption_list$fw_map else fxoption_list$fw
  fh <- if (map_ind) fxoption_list$fh_map else fxoption_list$fh
    
  # Increase width for timeseries
  if (vroption_list$xg_str == "vd") {
    fw <- 10
  }
  
  ggplot2::ggsave(plot     = p_c,
                  filename = png_fname,
                  path     = fxoption_list$png_archive,
                  width    = fw,
                  height   = fh,
                  units    = fxoption_list$fig_units,
                  dpi      = fxoption_list$fig_dpi,
                  bg       = "white",
                  device   = 'png')
  
  }
}

#================================================#
# GET START/END DATES FOR FOLDER AND TITLE
#================================================#

get_sedate <- function(fsd,
                       fed,
                       cy_start,
                       cy_end){
  
  if (is.character(cy_start)) {
    cy_start <- harpIO::str_datetime_to_datetime(cy_start)
    cy_end   <- harpIO::str_datetime_to_datetime(cy_end)
  }

  if ((!is.na(fsd)) & (!is.na(fed))) {
    sdate      <- fsd
    edate      <- fed
    tsdate     <- harpCore::as_YMDh(cy_start)
    tedate     <- harpCore::as_YMDh(cy_end)
  } else {
    sdate      <- harpCore::as_YMDh(cy_start)
    edate      <- harpCore::as_YMDh(cy_end)
    tsdate     <- sdate
    tedate     <- edate
  }

return(list("sdate"  = sdate,
            "edate"  = edate,
            "tsdate" = tsdate,
            "tedate" = tedate))

}

#================================================#
# CHECK THAT PNG ARCHIVE POINTS TO SDATE/EDATE
#================================================#

check_png_sedate <- function(sdate,
                             edate,
                             png_archive){
  
  d_end <- paste0(sdate,"-",edate)
  if (basename(png_archive) != d_end) {
    png_archive <- file.path(png_archive,d_end)
  }
  if (!dir.exists(png_archive)) {
    dir.create(file.path(png_archive),showWarnings = TRUE,recursive = FALSE)
  }
  
  return(png_archive)
  
}

#================================================#
# RETURN SOME INFORMATION FROM THE VERIF OBJECT
#================================================#

fn_check_verif <- function(df,
                           verif,
                           dfnames){
  
  # Check if "station_group" exists
  station_group_var = "station_group"
  if (station_group_var %in% dfnames) {
    stations <- unique(df[[station_group_var]])
  } else {
    stations <- c("All")
    verif <- verif %>% harpPoint::mutate_list("{station_group_var}" := "All") 
    # Note that {} and := are used to assign a variable to a column
  }
  
  # The same for fcst_cycle
  if ("fcst_cycle" %in% dfnames) {
    cycles <- unique(df[["fcst_cycle"]])
  } else {
    cycles <- c("All")
    verif  <- verif %>% harpPoint::mutate_list(fcst_cycle = "All")
  }
  
  # And check what leadtimes exist
  if ("lead_time" %in% dfnames) {
    leadtimes <- unique(df[["lead_time"]])
  } else {
    leadtimes <- NA_character_
  }
  
  # And check what validhours exist
  if ("valid_hour" %in% dfnames) {
    validhours <- unique(df[["valid_hour"]])
  } else {
    validhours <- NA_character_
  }
  return(list("verif"             = verif,
              "cycles"            = cycles,
              "stations"          = stations,
              "leadtimes"         = leadtimes,
              "validhours"        = validhours,
              "station_group_var" = station_group_var))
}

#================================================#
# HELPER FUNCTION FOR SIMPLE PLOTS
#================================================#

fn_plot_point <- function(verif,
                          title_str,
                          subtitle_str,
                          fxoption_list,
                          vroption_list,
                          vlt="NA",
                          vth="NA"){
  
  # Read options
  c_typ        <- vroption_list$c_typ
  c_ftyp       <- vroption_list$c_ftyp
  score        <- vroption_list$score
  xgroup       <- vroption_list$xgroup
  cycle        <- vroption_list$cycle
  station      <- vroption_list$station
  xg_str       <- vroption_list$xg_str
  fylims       <- vroption_list$fylims
  line_size    <- fxoption_list$line_size
  stroke_size  <- fxoption_list$stroke_size
  ptheme_l     <- fxoption_list$ptheme_l
  mcolors      <- fxoption_list$mcolors
  line_styles  <- fxoption_list$line_styles
  par_unit     <- fxoption_list$par_unit
  ens_spec     <- fxoption_list$ens_spec
  png_archive  <- fxoption_list$png_archive
  sdate        <- fxoption_list$sdate
  edate        <- fxoption_list$edate
  fw           <- fxoption_list$fw
  fh           <- fxoption_list$fh
  param        <- fxoption_list$param
  num_models   <- fxoption_list$num_models
  point_size   <- fxoption_list$point_size
  fig_units    <- fxoption_list$fig_units
  fig_dpi      <- fxoption_list$fig_dpi
  png_projname <- fxoption_list$png_projname
  score_sep    <- fxoption_list$score_sep
  comp_val     <- fxoption_list$comp_val
  thr_brks     <- fxoption_list$thr_brks
  clim_name    <- fxoption_list$clim_name
  ava_ref      <- fxoption_list$ava_ref
  ava_metric   <- fxoption_list$ava_metric
  quant_range  <- fxoption_list$quant_range
  if (all(grepl("_scores",names(verif)))) {
    df <- verif[[paste0(c_ftyp,"_",c_typ,"_scores")]]
  } else {
    df <- verif
  }
  
  # x/y labels
  xl <- gsub("_"," ",stringr::str_to_title(xgroup))
  yl <- par_unit             
  if (xgroup == "threshold_val") {
    if (comp_val == "ge") {
      cvstr <- ">= Threshold"
    } else if (comp_val == "gt") {
      cvstr <- "> Threshold"
    } else if (comp_val == "le") {
      cvstr <- "<= Threshold"
    } else if (comp_val == "lt") {
      cvstr <- "< Threshold"
    } else if (comp_val == "eq") {
      cvstr <- "= Threshold"
    } else if (comp_val == "between"){
      cvstr <- "Classes (between)"
    } else if (comp_val == "outside") {
      cvstr <- "Classes (outside)"
    } else {
      stop("Comp_val abort!")
    }
    xl <- paste0(cvstr," (",par_unit,")")
    yl <- ""
  } else if (xgroup == "mids") {
    xl <- par_unit
    yl <- "Frequency"
    if ("freq_bias" %in% names(df)) {
      mcolors <- mcolors[names(mcolors) != "OBS"]
      yl <- ""
    }
  } else if (xgroup == "qobs") {
    xl <- paste0("Sorted obs. (",par_unit,")")
    yl <- paste0("Sorted forecasts (",par_unit,")")
    stroke_size <- 0
    point_size  <- 0
    qobs_diag   <- TRUE
  } else if (xgroup == "act_diff") {
    xl <- "Relative diff in NFA (%)"
    yl <- paste0("Relative diff in ",stringr::str_to_title(ava_metric)," (%)")
    point_size  <- 2.0
    stroke_size <- 0
    line_size   <- 0.5
  }
  
  # A check on the type of xgroup (in case of character type for 
  # lead_time and validhour)
  if ((xgroup %in% names(df)) & (is.character(df[[xgroup]])) &
      ((xgroup == "lead_time") || (xgroup == "valid_hour"))) {
    df[[xgroup]] <- as.numeric(df[[xgroup]])
  }
  
  # Split score into its individual parts
  all_scores   <- strsplit(score,score_sep)[[1]]
  num_scores   <- length(all_scores)
  # Remove "mbr" from the title
  title_scores <- gsub("mbr","",all_scores) 
  # Remove underscore from score names
  title_scores <- gsub("_"," ",stringr::str_to_title(title_scores)) 
  
  # Plot title
  if (length(title_scores) == 1) {
    if (title_scores == "Nfa") {
      title_scores <- "Normalised Forecast Activity"
    } else if (title_scores == "Msss") {
      title_scores <- "Mean Squared Skill Score"
      if (!is.null(clim_name)) {
        subtitle_str <- paste0(subtitle_str," : Relative to ",clim_name)
      }
    } else if (title_scores == "Quant") {
      title_scores <- "Quantile-Quantile"
    } else if (title_scores == "Qdiff") {
      title_scores <- "Quantile-Quantile difference"
      yl <- paste0("Sorted forecasts - obs. (",par_unit,")")
      qobs_diag <- FALSE
    } else if (title_scores == "Acc diff"){
      title_scores <- "Accuracy vs Activity difference"
      if (!is.null(ava_ref)) {
        subtitle_str <- paste0(subtitle_str," : Relative to ",ava_ref)
      }
    } else if (title_scores == "Quantile coverage") {
      title_scores <- "% of obs in quantile range"
      if (!is.null(quant_range)) {
        subtitle_str <- paste0(subtitle_str,
                               " : Quantile range ",quant_range[1]," - ",quant_range[2])
      }
      yl <- paste0("%")
    }
  }
  ptitle <- paste0(paste0(title_scores,collapse = ", ")," : ",title_str)
  
  # Change point size if we are looking at valid_dttm/ymd
  if (xgroup %in% c("valid_dttm","valid_ymd")) {
    stroke_size <- 0
    point_size  <- 0
    if (xgroup == "valid_dttm") {
      xl       <- "Valid date"
    } else if (xgroup == "valid_ymd") {
      xl           <- "Valid day"
      subtitle_str <- paste0(subtitle_str," : Data aggregated to daily temporal resolution")
    }
  }
  
  # If looking at lead_time, use fixed y-limits if specified
  if ((xgroup == "lead_time") & (!is.null(fylims[1]))) {
    ylims <- fylims
  } else {
    ylims <- NULL
  }
  
  # Plot according to number of scores 
  # (and handle some special scores for plot_point_verif)
  if (all(all_scores %in% ens_spec)) {
    # Create the colour table for plot_point_verif
    models_tmp     <- names(mcolors)
    colours_tmp    <- unname(mcolors)
    # Colour table
    ctab           <- data.frame(fcst_model = models_tmp,colour = colours_tmp)
    colnames(ctab) <- c("fcst_model","colour")
    nlr            <- 1
    if (num_models > 2) {
      nlr          <- 2
    }
    if (all_scores == "rank_histogram") {
      all_scores_plot <- c("rank_histogram","normalized_rank_histogram")
    } else {
      all_scores_plot <- all_scores
    }
    for (cur_score in all_scores_plot) {
      if (length(str_split(subtitle_str,"\n")[[1]]) > 1){
        caption_str <- str_split(subtitle_str,"\n")[[1]][2]
      } else {
        caption_str <- "none"
      }
      plot_point_verif(verif,
                       {{cur_score}},
                       rank_is_relative = "TRUE",
                       rank_hist_type   = "bar",
                       colour_by        = "fcst_model",
                       colour_table     = ctab,
                       plot_title       = ptitle,
                       plot_subtitle    = str_split(subtitle_str,"\n")[[1]][1],
                       legend_position  = "top",
                       plot_caption     = caption_str,
                       num_legend_rows  = nlr,
                       base_size        = 8)
      
      # Save 
      png_fname <- fn_png_name(c_ftyp,
                               cur_score,
                               xg_str,
                               param,
                               cycle,
                               sdate,
                               edate,
                               station,
                               vlt,
                               vth,
                               projectname = png_projname)
      # Can get a lot of messages for reliability etc
      suppressMessages(
        ggplot2::ggsave(filename = png_fname,
                        path     = png_archive,
                        width    = fw,
                        height   = fh,
                        units    = fig_units,
                        dpi      = fig_dpi,
                        device   = 'png')
      )
    }
    
    p_out <- NA_character_
    return(p_out)
    
  } else if (any(grepl("mbr",all_scores))) {
    
    # If looking at valid_dttm, then use only one column
    if (xgroup %in% c("valid_dttm","valid_ymd")) {
      ncols = 1
    } else {
      ncols = min(num_models,2)
    }
    c_score <- gsub("mbr","",all_scores)
    
    # If OBS exists as a fcst_model, then add this in
    df_ctrl <- df %>% dplyr::filter(member == "mbr000")
    
    # This deals with the case of dailyvar/timeseries
    if ("OBS" %in% unique(df[["member"]])) {
      df_obs  <- df %>% dplyr::filter(member == "OBS") 
      df_mean <- df %>% dplyr::filter(member == "mean")
      df      <- df %>% dplyr::filter(!(member %in% c("mean","spread","OBS")))
      if ((nrow(df) == 0) || (nrow(df_obs) == 0) || (nrow(df_mean) == 0)) {
        p_out <- NA_character_
        return(p_out)
      }
      p_out <- ggplot2::ggplot() +
        ggplot2::geom_path(data      = df,
                           aes(x     = get(xgroup),
                               y     = get(c_score),
                               group = interaction(fcst_model,member)),
                           alpha     = 0.5,
                           linewidth = line_size,
                           color     = "gray") +
        ggplot2::geom_path(data      = df_ctrl,
                           aes(x     = get(xgroup),
                               y     = get(c_score),
                               color = "mbr000"),
                           linewidth = line_size) +
        ggplot2::geom_path(data      = df_mean,
                           aes(x     = get(xgroup),
                               y     = get(c_score),
                               color = "Mean"),
                           linewidth = line_size) +
        ggplot2::geom_path(data      = df_obs,
                           aes(x     = get(xgroup),
                               y     = get(c_score),
                               color = "OBS"),
                           linewidth = line_size) +
        ggplot2::facet_wrap(vars(fcst_model),
                            ncol = ncols) +
        ggplot2::labs(x        = xl,
                      y        = yl,
                      title    = ptitle,
                      subtitle = subtitle_str,
                      color    = "") + 
        ptheme_l
      
    } else {
      
      p_out <- ggplot2::ggplot() +
        ggplot2::geom_path(data      = df,
                           aes(x     = get(xgroup),
                               y     = get(c_score),
                               group = interaction(fcst_model,member)),
                           alpha     = 0.5,
                           linewidth = line_size,
                           color     = "gray") +
        ggplot2::geom_path(data      = df_ctrl,
                           aes(x     = get(xgroup),
                               y     = get(c_score)),
                           color     = "red",
                           linewidth = line_size) +
        ggplot2::facet_wrap(vars(fcst_model),
                            ncol = ncols) +
        ggplot2::labs(x        = xl,
                      y        = yl,
                      title    = ptitle,
                      subtitle = subtitle_str) + 
        ptheme_l
      
    }
      
    # Add zero line if relevant
    cp_ylim <- ggplot2::layer_scales(p_out)$y$range$range
    if ((cp_ylim[1] < 0) && (cp_ylim[2] > 0) && (xgroup != "qobs")) {
      p_out <- p_out + ggplot2::geom_hline(yintercept = 0,
                                           linewidth  = line_size,
                                           color      = "black",
                                           linetype   = "dashed")
    }

    if (xgroup == "lead_time") {
      cp_xlim <- ggplot2::layer_scales(p_out)$x$range$range
      if ((cp_xlim[2] - cp_xlim[1]) < 12) {
        lt_sep <- 1
      } else {
        lt_sep <- 6
      }
      p_out <- p_out + ggplot2::scale_x_continuous(breaks = seq(0,720,lt_sep))
      if (!is.null(ylims[1])) {
        p_out <- p_out + ggplot2::scale_y_continuous(limits = ylims)
      }
    }
    return(p_out)
    
  } else {
    
    add_colour_lab   <- F
    add_linetype_lab <- F
    if (num_scores == 1) {
      # Remove Inf/-Inf values which may appear for ens skill scores
      df    <- df[!is.infinite(df[[all_scores]]),]
      if (nrow(df) == 0) {
        p_out <- NA_character_
        return(p_out)
      }
      p_out <- df %>% 
        ggplot2::ggplot(aes(x     = get(xgroup),
                            color = forcats::fct_inorder(fcst_model))) +
        ggplot2::geom_line(aes(y     = get(all_scores)),
                           linewidth = line_size) 
      if (xgroup == "act_diff") {
        p_out <- p_out +
          ggplot2::geom_point(aes(y     = get(all_scores),
                                  alpha = lead_time),
                              stroke = stroke_size,
                              size   = point_size)
      } else {
        p_out <- p_out +
          ggplot2::geom_point(aes(y  = get(all_scores)),
                              stroke = stroke_size,
                              size   = point_size)
      }

      tsns  <- 8
      add_colour_lab <- T
    } else if (num_scores == 2) {
      # Remove Inf/-Inf values which may appear for ens skill scores
      df    <- df[!is.infinite(df[[all_scores[1]]]),]
      df    <- df[!is.infinite(df[[all_scores[2]]]),]
      if (nrow(df) == 0) {
        p_out <- NA_character_
        return(p_out)
      }
      p_out <- df %>% 
        ggplot2::ggplot(aes(x     = get(xgroup),
                            color = forcats::fct_inorder(fcst_model))) +
        ggplot2::geom_line(aes(y        = get(all_scores[1]),
                               linetype = title_scores[1]),
                           linewidth    = line_size) +
        ggplot2::geom_point(aes(y  = get(all_scores[1])),
                            stroke = stroke_size,
                            size   = point_size) +
        ggplot2::geom_line(aes(y        = get(all_scores[2]),
                               linetype = title_scores[2]),
                           linewidth    = line_size) +
        ggplot2::geom_point(aes(y = get(all_scores[2])),
                            stroke = stroke_size,
                            size   = point_size)
      tsns  <- 6
      add_colour_lab <- T
      add_linetype_lab <- T
    } else {
      stop("Number of scores=",num_scores," is not considered in plot_point")
    }
    
    p_out <- p_out + 
      ggplot2::labs(x        = xl,
                    y        = yl,
                    title    = ptitle,
                    subtitle = subtitle_str) +
      ptheme_l + 
      ggplot2::scale_color_manual(values = mcolors)
    if (add_colour_lab) {
      p_out <- p_out + ggplot2::labs(color = "")
    }
    if (add_linetype_lab) {
      p_out <- p_out + ggplot2::labs(linetype = "")
    }
    
    if (!is.null(ylims[1])) {
      p_out <- p_out + ggplot2::scale_y_continuous(limits = ylims)
    }

    cp_ylim <- layer_scales(p_out)$y$range$range
    if ((cp_ylim[1] < 0) && (cp_ylim[2] > 0) && (xgroup != "qobs")) {
      p_out <- p_out + ggplot2::geom_hline(yintercept = 0,
                                          linewidth  = line_size,
                                          color      = "black",
                                          linetype   = "dashed")
    }
    
    if ((xgroup == "mids")) {
      if ("freq_bias" %in% names(df)) {
        p_out <- p_out + ggplot2::geom_hline(yintercept = 1,
                                            linewidth  = line_size,
                                            color      = "black",
                                            linetype   = "dashed")
      }
      p_out <- p_out + ggplot2::labs(
        subtitle = paste0(subtitle_str," (bins=(], min included, num obs > 0)")
      )
    }
    if (xgroup == "qobs") {
      if (qobs_diag) {
        cp_xlim <- layer_scales(p_out)$x$range$range
        xy_min <- min(c(cp_xlim,cp_ylim))
        xy_max <- max(c(cp_xlim,cp_ylim))
        p_out <- p_out + ggplot2::geom_abline(intercept = 0,
                                              slope     = 1,
                                              color     = "black",
                                              linewidth = 0.5) +
          ggplot2::scale_x_continuous(limits = c(xy_min,xy_max)) +
          ggplot2::scale_y_continuous(limits = c(xy_min,xy_max))
      } else {
        p_out <- p_out + ggplot2::geom_hline(yintercept = 0,
                                             linewidth  = 0.5,
                                             color      = "black")
      }
    }
    if (length(all_scores) == 1) {
      if (all_scores %in% c("nfa","msss")) {
        p_out <- p_out + ggplot2::geom_hline(yintercept = 1,
                                             linewidth  = line_size,
                                             color      = "black",
                                             linetype   = "dashed")
      }
      if (all_scores == "acc_diff") {
        p_out <- p_out + ggplot2::geom_hline(yintercept = 0,
                                             linewidth  = line_size,
                                             color      = "black",
                                             linetype   = "dashed") +
          ggplot2::geom_vline(xintercept = 0,
                              linewidth  = line_size,
                              color      = "black",
                              linetype   = "dashed") +
          ggplot2::scale_alpha_continuous(range=c(0.25,1),guide = "none") +
          ggplot2::labs(alpha = "")
      }
      if (all_scores == "frequency_bias") {
        p_out <- p_out + ggplot2::geom_hline(yintercept = 1,
                                             linewidth  = line_size,
                                             color      = "black",
                                             linetype   = "dashed")
      }
    }
    
    # Change to log axis for precip threshold scores, and add breaks
    if (xgroup == "threshold_val") {
      
      pb_use <- fn_thr_brks_for_plot(p_out,thr_brks)

      if (grepl("AccPcp",param,fixed = TRUE)) {
        if (pb_use[1] == 0) {
          min_pb_use <- NA
          pb_use     <- pb_use[pb_use>0]
        } else {
          min_pb_use <- min(pb_use)
        }
        p_out <- p_out + ggplot2::scale_x_continuous(trans        = "log10",
                                                     breaks       = pb_use,
                                                     labels       = pb_use,
                                                     limits       = c(min_pb_use,max(pb_use)),
                                                     minor_breaks = NULL)
      } else {
        p_out <- p_out + ggplot2::scale_x_continuous(breaks       = pb_use,
                                                     labels       = pb_use,
                                                     limits       = c(min(pb_use),max(pb_use)),
                                                     minor_breaks = NULL)
      }
      p_out <- p_out + ggplot2::theme(
        axis.text.x = ggplot2::element_text(angle = 45,vjust = 0.75))
    }
    
    # Change the breaks for lead_time/validhour plots
    if (xgroup == "lead_time") {
      cp_xlim <- layer_scales(p_out)$x$range$range
      if ((cp_xlim[2] - cp_xlim[1]) < 12) {
        lt_sep <- 1
      } else {
        lt_sep <- 6
      }
      p_out <- p_out + ggplot2::scale_x_continuous(breaks = seq(0,720,lt_sep))
    } else if (xgroup == "valid_hour") {
      p_out <- p_out + ggplot2::scale_x_continuous(breaks = seq(0,21,3),
                                                   minor_breaks = NULL)
    } else if (xgroup == "mids") {
      
      pb_use <- fn_thr_brks_for_plot(p_out,vroption_list$p_breaks)
      
      if (vroption_list$log_ind) {
        if (pb_use[1] == 0) {
          min_pb_use <- NA
          pb_use     <- pb_use[pb_use>0]
        } else {
          min_pb_use <- min(pb_use)
        }
        p_out <- p_out + ggplot2::scale_x_continuous(
          trans        = "pseudo_log",
          breaks       = pb_use,
          labels       = pb_use,
          limits       = c(min_pb_use,max(pb_use)),
          minor_breaks = NULL)
      } else {
        p_out <- p_out + ggplot2::scale_x_continuous(
          breaks       = pb_use,
          labels       = pb_use,
          limits       = c(min(pb_use),max(pb_use)),
          minor_breaks = NULL)
      }

      p_ylim <- ggplot2::layer_scales(p_out)$y$range$range
      if ("freq_bias" %in% names(df)) {
        c_breaks <- c(seq(0,2,0.5),3,4,seq(5,15,2.5),seq(20,100,10))
      } else {
        c_breaks <- round(pracma::logseq(max(1,p_ylim[1]),p_ylim[2],6),0)
      }
      p_out    <- p_out + ggplot2::scale_y_continuous(
          trans  = "pseudo_log",
          breaks = c_breaks,
          labels = as.character(c_breaks))
      
      p_out <- p_out + ggplot2::theme(
        axis.text.x = ggplot2::element_text(angle = 45,vjust = 0.75))
    }

    # Change the legend to multiple rows if required
    if ((num_models == 3)) {
      p_out <- p_out + ggplot2::theme(
        legend.text = ggplot2::element_text(size = tsns))
    } else if (num_models >= 4) {
      p_out <- p_out + ggplot2::guides(
        color = ggplot2::guide_legend(nrow = 2,byrow = TRUE))
      p_out <- p_out + ggplot2::theme(
        legend.text = ggplot2::element_text(size = tsns))
    }
    
    return(p_out)
  }
}

#================================================#
# HELPER FUNCTION FOR BREAKS TO USE IN THR PLOTS
#================================================#

fn_thr_brks_for_plot <- function(p_out,p_breaks) {
  
  p_xlim   <- layer_scales(p_out)$x$range$range
  pbi      <- grep(TRUE,dplyr::between(p_breaks,p_xlim[1],p_xlim[2]))
  if (length(pbi) == 0) {
    cat("Something weird happened in the frequency dist - investigate!\n")
    pb_use <- p_breaks
  } else {
    if (pbi[1] > 1) {
      pbi = c(pbi[1]-1,pbi)
    }
    if (pbi[length(pbi)] != length(p_breaks)) {
      pbi = c(pbi,pbi[length(pbi)]+1)
    }
    pb_use <- p_breaks[pbi]
  }
  
  return(pb_use)
  
} 

#================================================#
# HELPER FUNCTION FOR PLOTTING THE NUMBER OF CASES
#================================================#

fn_plot_numcases <- function(verif,
                             fxoption_list,
                             vroption_list){
  
  # Read options
  c_typ       <- vroption_list$c_typ
  c_ftyp      <- vroption_list$c_ftyp
  xgroup      <- vroption_list$xgroup
  line_size   <- fxoption_list$line_size
  stroke_size <- fxoption_list$stroke_size
  point_size  <- fxoption_list$point_size
  ptheme_nc   <- fxoption_list$ptheme_nc
  mcolors     <- fxoption_list$mcolors
  param       <- fxoption_list$param
  thr_brks    <- fxoption_list$thr_brks
  
  if (all(grepl("_scores",names(verif)))) {
    df <- verif[[paste0(c_ftyp,"_",c_typ,"_scores")]]
  } else {
    df <- verif
  }
  
  # A check on the type of xgroup (in case of character type for
  # lead_time and validhour)
  if ((xgroup %in% names(df)) & (is.character(df[[xgroup]])) &
      ((xgroup == "lead_time") || (xgroup == "valid_hour"))) {
    df[[xgroup]] <- as.numeric(df[[xgroup]])
  }
  
  # Reduce point size for timeseries plots
  if (xgroup %in% c("valid_dttm","valid_ymd")) {
    point_size <- 0
  }
  
  if (c_typ == "summary") {
    ncy    <- "num_cases"
    ylabel <- "Num. cases"
  } else if (c_typ == "threshold") {
    if (c_ftyp == "det") {
      ncy  <- "num_cases_for_threshold_observed"
    } else if (c_ftyp == "ens") {
      ncy  <- "num_cases_observed"
    }
    ylabel <- "Num. cases obs."
  }
  
  if (xgroup == "mids") {
    ncy       <- "obs_count"
    ylabel    <- "Num. cases obs."
    if ("freq_bias" %in% names(df)) {
      mcolors <- mcolors[names(mcolors) != "OBS"]
    }
  }
  
  p_out <- df %>%
    ggplot2::ggplot(aes(x     = get(xgroup),
                        color = forcats::fct_inorder(fcst_model))) +
    ggplot2::geom_line(aes(y     = get(ncy)),
                       linewidth = line_size) +
    ggplot2::geom_point(aes(y  = get(ncy)),
                        stroke = stroke_size,
                        size   = point_size) +
    ggplot2::labs(x     = " ",
                  y     = ylabel,
                  color = " ") +
    ptheme_nc +
    ggplot2::scale_color_manual(values = mcolors)
  
  # Change axis transformation if applicable
  p_ylim <- ggplot2::layer_scales(p_out)$y$range$range
  if ((p_ylim[2] - p_ylim[1]) > 1000) {
    c_breaks <- round(pracma::logseq(max(1,p_ylim[1]),p_ylim[2],3),0)
    p_out    <- p_out + ggplot2::scale_y_continuous(
      trans  = "pseudo_log",
      breaks = c_breaks,
      labels = as.character(c_breaks),
      minor_breaks = FALSE)
  } else {
    c_breaks <- unique(round(pracma::linspace(p_ylim[1],p_ylim[2],3),0))
    p_out    <- p_out + ggplot2::scale_y_continuous(
      breaks = c_breaks,
      labels = as.character(c_breaks),
      minor_breaks = FALSE)
  }
  
  # Change to log axis for precip threshold scores, and add breaks
  if (xgroup == "threshold_val") {
    
    pb_use <- fn_thr_brks_for_plot(p_out,thr_brks)
    
    if (grepl("AccPcp",param,fixed = TRUE)) {
      if (pb_use[1] == 0) {
        min_pb_use <- NA
        pb_use     <- pb_use[pb_use>0]
      } else {
        min_pb_use <- min(pb_use)
      }
      p_out <- p_out + ggplot2::scale_x_continuous(trans        = "log10",
                                                   breaks       = pb_use,
                                                   labels       = pb_use,
                                                   limits       = c(min_pb_use,max(pb_use)),
                                                   minor_breaks = NULL)
    } else {
      p_out <- p_out + ggplot2::scale_x_continuous(breaks       = pb_use,
                                                   labels       = pb_use,
                                                   limits       = c(min(pb_use),max(pb_use)),
                                                   minor_breaks = NULL)
    }
    p_out <- p_out + ggplot2::theme(
      axis.text.x = ggplot2::element_text(angle = 45,vjust = 0.75))
  }

  # Change the breaks for lead_time/validhour plots
  if (xgroup == "lead_time") {
    cp_xlim <- layer_scales(p_out)$x$range$range
    if ((cp_xlim[2] - cp_xlim[1]) < 12) {
      lt_sep <- 1
    } else {
      lt_sep <- 6
    }
    p_out <- p_out + ggplot2::scale_x_continuous(breaks = seq(0,720,lt_sep))
  } else if (xgroup == "valid_hour") {
    p_out <- p_out + ggplot2::scale_x_continuous(breaks = seq(0,21,3),
                                                 minor_breaks = NULL)
  } else if (xgroup == "mids") {
    p_breaks <- vroption_list$p_breaks
    p_xlim   <- layer_scales(p_out)$x$range$range
    pbi      <- grep(TRUE,dplyr::between(p_breaks,p_xlim[1],p_xlim[2]))
    if (length(pbi) == 0) {
      cat("Something weird happened in the frequency dist - investigate!\n")
      pb_use <- p_breaks
    } else {
      if (pbi[1] > 1) {
        pbi = c(pbi[1]-1,pbi)
      }
      if (pbi[length(pbi)] != length(p_breaks)) {
        pbi = c(pbi,pbi[length(pbi)]+1)
      }
      pb_use <- p_breaks[pbi]
    }
    if (vroption_list$log_ind) {
      if (pb_use[1] == 0) {
        min_pb_use <- NA
        pb_use     <- pb_use[pb_use>0]
      } else {
        min_pb_use <- min(pb_use)
      }
      p_out <- p_out + ggplot2::scale_x_continuous(
        trans        = "pseudo_log",
        breaks       = pb_use,
        labels       = pb_use,
        limits       = c(min_pb_use,max(pb_use)),
        minor_breaks = NULL)
    } else {
      p_out <- p_out + 
        ggplot2::scale_x_continuous(breaks       = pb_use,
                                    labels       = pb_use,
                                    limits       = c(min(pb_use),max(pb_use)),
                                    minor_breaks = NULL)
    }
    p_out <- p_out + ggplot2::theme(
      axis.text.x = ggplot2::element_text(angle = 45,vjust = 0.75))
  }
  
  return(p_out)
}

#================================================#
# HELPER FUNCTION FOR PLOTTING MAPS FROM A
# VERIF OBJECT
#================================================#

fn_plot_map <- function(verif,
                        title_str,
                        subtitle_str,
                        fxoption_list,
                        vroption_list,
                        world = NULL){
  if (sf_available) {
    if (is.null(world)) {
      world <- rnaturalearth::ne_countries(scale = "medium", returnclass = "sf")
    }
  } else {
    if (is.null(world)) {
      world <- ggplot2::map_data("world")
    }
  }
  # Read options
  c_typ      <- vroption_list$c_typ
  c_ftyp     <- vroption_list$c_ftyp
  score      <- vroption_list$score
  num_models <- fxoption_list$num_models
  par_unit   <- fxoption_list$par_unit
  station    <- vroption_list$station
  score_sep  <- fxoption_list$score_sep
  param      <- fxoption_list$param
  map_cbar_d <- fxoption_list$map_cbar_d
  geo_check  <- fxoption_list$geo_check
  # Check for geolist
  if (is.null(geo_check)) {
    geo_check <- FALSE
  }
  
  if (geo_check) {
    df <- verif
  } else {
    if (score != "num_obs") {
      df       <- verif[[paste0(c_ftyp,"_",c_typ,"_scores")]]
    } else {
      df       <- verif
    }
  }
    
  # Split sscore into its individual parts
  all_scores   <- strsplit(score,score_sep)[[1]]
  num_scores   <- length(all_scores)
  # Remove "mbr" from the title
  title_scores <- gsub("mbr","",all_scores)
  # Remove underscore from score names
  title_scores <- gsub("_"," ",stringr::str_to_title(title_scores)) 
  
  # Plot title
  ptitle <- paste0(paste0(title_scores,collapse = ", ")," : ",title_str)
  
  # In the map plotting it is assumed that the SID lat/lons are included in 
  # the verification object. Otherwise, nothing can be done
  if (((all(c("lat","lon") %in% names(df))) & (num_scores == 1)) || (geo_check)) {
    
    # Colorbar options
    if (!geo_check) {
      c_min   <- min(df[[score]],na.rm = TRUE)
      c_max   <- max(df[[score]],na.rm = TRUE)
      min_lon <- min(df[["lon"]])
      max_lon <- max(df[["lon"]])
      min_lat <- min(df[["lat"]])
      max_lat <- max(df[["lat"]])
     
      # If there is only one station, then skip!
      if ( (min_lon == max_lon) & (min_lat == max_lat)) {
  	   warning("Skipping map plotting as only one SID found")
  	   return(NA_character_)
      }
    } else {
      c_min <- df[[score]] %>% unlist()
      c_min <- min(c_min,na.rm = T)
      c_max <- df[[score]] %>% unlist()
      c_max <- max(c_max,na.rm = T)
    }
    
    if (geo_check) {
      geo_map <- get_map(df,col = {{score}}, polygon = T)
      p_map   <- ggplot2::ggplot() +
        harpVis::geom_georaster(aes(geofield = get(score)), df, na.rm = T) +
        ggplot2::geom_polygon(
          aes(x, y, group = group), geo_map, colour = "grey30", fill = "transparent"
        ) 
    } else {
      if (score == "num_obs") {
        p_map <- df %>% ggplot2::ggplot(aes(lon,lat,
                                            fill = .data[[score]]))
      } else {
        p_map <- df %>% ggplot2::ggplot(aes(lon,lat,
                                            fill = .data[[score]],
                                            size = abs(.data[[score]])))
      }
    }
    
    # Get the cmap and brks
    cbar_opts <- fn_get_map_cbar(map_cbar_d,c_min,c_max,score,param,par_unit,
                                 geo_check = geo_check)
    
    if (!geo_check){
    if (sf_available) {
      p_map <- p_map +
        ggplot2::geom_sf(data        = world,
                         fill        = "gray100",
                         colour      = "black",
                         inherit.aes = FALSE)
    } else {
      p_map <- p_map + 
        ggplot2::geom_polygon(data        = world,
                              mapping     = aes(long, lat, group = group),
                              fill        = "grey100",
                              colour      = "black",
                              inherit.aes = FALSE)
    }
    p_map <- p_map +
      ggplot2::geom_point(colour = 'grey40',pch = 21)
    }
    p_map <- p_map +
      ggplot2::labs(title    = ptitle,
                    subtitle = subtitle_str,
                    fill     = "") +
      ggplot2::theme(
            panel.background          = ggplot2::element_rect(fill = "grey95"),
            panel.grid                = ggplot2::element_blank(),
            axis.text                 = ggplot2::element_blank(),
            axis.ticks                = ggplot2::element_blank(),
            axis.title                = ggplot2::element_blank(),
            plot.title                = ggplot2::element_text(size = 10),
            plot.title.position       = "plot",
            legend.text               = ggplot2::element_text(size = 8),
            plot.subtitle             = ggplot2::element_text(size = 8), 
            legend.title              = ggplot2::element_text(size = 8),
            legend.position           = "right", 
            legend.key.height         = unit(1.5,"cm"),
            strip.background          = ggplot2::element_rect(fill = "white"),
            strip.text                = ggplot2::element_text(size = 8))
    if (((num_models > 1) || (geo_check)) && ("fcst_model" %in% names(df))) {
      p_map <- p_map + 
        ggplot2::facet_wrap(
        vars(fcst_model),
        ncol = min(num_models,3))
    }
    if ((score != "num_obs") && (!geo_check)) {
      p_map <- p_map +
        ggplot2::labs(size = "") +
        ggplot2::scale_size_continuous(range = c(0.1, 3)) + # Controls point size
        ggplot2::guides(size = "none") # Remove size label from legend
    }
      
    if (!geo_check) {
    if (sf_available) {
      p_map <- p_map + ggplot2::coord_sf(xlim = c(min_lon-0.2,max_lon+0.2),
                                         ylim = c(min_lat-0.2,max_lat+0.2))
    } else {
      p_map <- p_map + ggplot2::coord_cartesian(xlim = c(min_lon-0.2,max_lon+0.2),
                                                ylim = c(min_lat-0.2,max_lat+0.2))
    }
    } else {
      p_map <- p_map + harpVis::theme_harp_map() +
        ggplot2::theme(legend.key.height = unit(1.5,"cm"))
      if (sf_available) {
        p_map <- p_map + ggplot2::coord_sf(expand = FALSE)
      } else {
        p_map <- p_map + ggplot2::coord_cartesian(expand = FALSE)
      }
    }
    
    if ((map_cbar_d) & (!is.null(cbar_opts$brks[1]))) {
      p_map <- p_map + ggplot2::binned_scale(
        scale_name = "map_plot",
        name = paste0("(",par_unit,")"),
        aesthetics = "fill",
        palette = function(x) cbar_opts$cmap,
        breaks = cbar_opts$brks,
        limits = c(min(cbar_opts$brks),max(cbar_opts$brks)),
        labels = function(x) round(x,2),
        oob = scales::squish,
        guide = "colorsteps"
      ) 
    } else {
      p_map <- p_map + cbar_opts$cmap
    }
    
    return(p_map)
  } else {
    warning("Cannot plot maps as lat/lon missing or multiple scores specified")
    return(NA_character_)
  }
  
}

#================================================#
# DEFINE THE COLOURBAR OPTIONS USED IN MAP PLOTTING
#================================================#

fn_get_map_cbar <- function(map_cbar_d,c_min,c_max,score,param,par_unit,
                            geo_check = FALSE){
  
  # Get breaks from this function
  gpc      <- get_param_classes(param,par_unit,score = score)
  brks     <- gpc$brks
  plot_ind <- gpc$plot_ind
  log_ind  <- gpc$log_ind
  
  if (score == "num_obs") {
    map_cbar_d <- F
  }
  
  # If plot_ind is FALSE, it means that param+par_unit is not recognised above.
  # Hence you need to use a default continuous scale.
  if ((!plot_ind) && (map_cbar_d)) {
    cat("No breaks found for",param,"with units",par_unit,". Switching off discrete cbar.\n")
    map_cbar_d <- F
  }
  
  if (map_cbar_d){
  
  # Then get the cmap
  if (score %in% c("bias","mean_bias")) {
    scico_pal <- "vik"
    scico_dir <- 1
  } else {
    if (geo_check) {
      scico_pal <- "lajolla"
    } else {
      scico_pal <-"lipari"
    }
    scico_dir <- -1
  }
  cmap <- scico::scico(length(brks)-1,
                       palette   = scico_pal,
                       direction = scico_dir)
  if (param == "sc_percentage") {
    cmap <- scico::scico(length(brks)-1,
                         palette   = scico_pal,
                         direction = -1,
                         begin     = 0.25,
                         end       = 0.75)
    cmap[length(brks)/2] <- "white"
  }
  if (geo_check) {
    if (scico_pal == "vik") {
      cmap[length(brks)/2] <- "white"
    } else {
      # Add white at bottom, drop the first colour
      cmap <- c("white",cmap[2:length(cmap)])
    }
  }
  
  # Then filter the cmap to just the colours which cover the range cmin-cmax
  bl <- brks[brks<c_min]
  if (length(bl) > 0){
    bl_ind <- which(brks == tail(bl,1))
    bl_val <- NULL
  } else { 
    bl_ind <- 1
    bl_val <- round(c_min,1)
  }
  bu <- brks[brks>c_max]
  if (length(bu) > 0){
    bu_ind <- which(brks == bu[1])
    bu_val <- NULL
  } else {
    bu_ind <- length(brks)
    bu_val <- round(c_max,1)
  }
  
  cmap_out <- cmap[bl_ind:(bu_ind-1)] 
  brks_out <- brks[bl_ind:bu_ind]
  
  # If there is only one discrete bar i.e. bu_ind = bl_ind + 1, extend by one
  # bar either side
  if (bu_ind == (bl_ind+1)) {
    bl_ind_extra <- max(1,bl_ind-1)
    bu_ind_extra <- min(length(brks),bu_ind+1)
    cmap_out     <- cmap[bl_ind_extra:(bu_ind_extra-1)]
    brks_out     <- brks[bl_ind_extra:bu_ind_extra]
  }

  # If we are outside the limits defined by brks, add in the extremes
  if ((!is.null(bl_val)) & (score %in% c("bias","mean_bias"))) {
    if (bl_val != min(brks_out)) {
      brks_out <- c(bl_val,brks_out)
      cmap_out <- c("darkorchid3",cmap_out)
    }
  }
  if (!is.null(bu_val)){
    if (bu_val != max(brks_out)) {
      brks_out <- c(brks_out,bu_val)
      if (score %in% c("bias","mean_bias")) {
        up_col <- "hotpink2"
      } else {
        up_col <- "darkorchid3"
      }
      cmap_out <- c(cmap_out,up_col)
    }
  }
  
  } else {
    
  cb_title <- paste0("(",par_unit,")")
    
  if (score == "num_obs") {
    c_min <- c_min
    c_max <- c_max
    brks  <- pracma::linspace(c_min,c_max,5) %>% round() %>% unique()
    cb_title <- ""
  } else {
    c_min   <- c_min - 0.1
    c_max   <- c_max + 0.1
    c_min   <- round(c_min,1)
    c_max   <- round(c_max,1)
    brks    <- waiver()
  }
    
  if (grepl("bias",score)) {
    cmap_out <- ggplot2::scale_fill_gradient2(
      cb_title,
      guide    = ggplot2::guide_colourbar(title.position = "top"),
      low      = "blue4",
      mid      = "white",
      high     = "red4",
      n.breaks = 5,
      limits   = c(c_min,c_max))
  } else {
    cmap_out <- ggplot2::scale_fill_viridis_c(
      cb_title,
      option    = "H",
      direction = 1,
      begin     = 0.1,
      end       = 0.9,
      guide     = ggplot2::guide_colourbar(title.position = "top"),
      breaks    = brks,
      limits    = c(c_min,c_max))
  }
  
  brks_out <- NULL
    
  }
  
  return(list("cmap" = cmap_out,
              "brks" = brks_out))
  
}

#================================================#
# PLOTTING UA PROFILES
#================================================#

fn_plot_profile <- function(verif,
                            title_str,
                            subtitle_str,
                            plot_num_cases,
                            fxoption_list,
                            vroption_list){
  
  # Read options
  c_typ       <- vroption_list$c_typ
  c_ftyp      <- vroption_list$c_ftyp
  score       <- vroption_list$score
  xgroup      <- vroption_list$xgroup
  cycle       <- vroption_list$cycle
  station     <- vroption_list$station
  xg_str      <- vroption_list$xg_str
  line_size   <- fxoption_list$line_size
  stroke_size <- fxoption_list$stroke_size
  ptheme_l    <- fxoption_list$ptheme_l
  mcolors     <- fxoption_list$mcolors
  line_styles <- fxoption_list$line_styles
  par_unit    <- fxoption_list$par_unit
  png_archive <- fxoption_list$png_archive
  sdate       <- fxoption_list$sdate
  edate       <- fxoption_list$edate
  ptheme_nc   <- fxoption_list$ptheme_nc 
  fw          <- fxoption_list$fw
  fh          <- fxoption_list$fh
  param       <- fxoption_list$param
  num_models  <- fxoption_list$num_models
  point_size  <- fxoption_list$point_size
  score_sep   <- fxoption_list$score_sep
  df          <- verif[[paste0(c_ftyp,"_",c_typ,"_scores")]]
  
  # Split sscore into its individual parts
  all_scores   <- strsplit(score,score_sep)[[1]]
  num_scores   <- length(all_scores)
  # Remove "mbr" from the title
  title_scores <- gsub("mbr","",all_scores) 
  # Remove underscore from score names
  title_scores <- gsub("_"," ",stringr::str_to_title(title_scores)) 
  
  # Plot title
  ptitle <- paste0(paste0(title_scores,collapse = ", ")," : ",title_str)
  
  # A check on the type of p (in case of character type)
  if ("p" %in% names(df)){
    if (is.character(df[["p"]])){
      df[["p"]] <- as.numeric(df[["p"]])
    }
  }
  
  # Note: No member plotting considered here 
  add_linetype_lab <- F
  if (num_scores == 1) {
    p_out <- df %>% 
      ggplot2::ggplot(aes(y     = p,
                          color = forcats::fct_inorder(fcst_model))) +
      ggplot2::geom_path(aes(x    = get(all_scores)),
                        linewidth = line_size) +
      ggplot2::geom_point(aes(x  = get(all_scores)),
                          stroke = stroke_size,
                          size   = point_size)
  } else if (num_scores == 2) {
    add_linetype_lab <- T
    p_out <- df %>% 
      ggplot2::ggplot(aes(y     = p,
                          color = forcats::fct_inorder(fcst_model))) +
      ggplot2::geom_path(aes(x         = get(all_scores[1]),
                             linetype  = title_scores[1]),
                         linewidth     = line_size) +
      ggplot2::geom_point(aes(x  = get(all_scores[1])),
                          stroke = stroke_size,
                          size   = point_size) +
      ggplot2::geom_path(aes(x         = get(all_scores[2]),
                             linetype  = title_scores[2]),
                         linewidth     = line_size) +
      ggplot2::geom_point(aes(x  = get(all_scores[2])),
                          stroke = stroke_size,
                          size   = point_size)
  } else {
    stop("Number of scores=",num_scores," is not considered in plot_profile")
  }
  
  if (max(df$p) < 100) {
    p_label <- "Channel"
  } else {
    p_label <- "p (hPa)"
  }
  p_out <- p_out +
    ggplot2::scale_y_reverse() +
    ggplot2::labs(y        = p_label,
                  x        = par_unit,
                  color    = "") + 
    ptheme_l +
    ggplot2::scale_color_manual(values = mcolors)
  if (add_linetype_lab) {
    p_out <- p_out + ggplot2::labs(linetype = "")
  }
  
  # Add zero line if relevant
  cp_xlim <- ggplot2::layer_scales(p_out)$x$range$range
  if ((cp_xlim[1] < 0) && (cp_xlim[2] > 0)) {
    p_out <- p_out + ggplot2::geom_vline(xintercept = 0,
                                         linewidth  = line_size,
                                         color      = "black",
                                         linetype   = "dashed")
  }
  
  # Change the legend to multiple rows if required
  lh <- 1
  bh <- 9
  if (num_models > 2) {
    p_out <- p_out + ggplot2::guides(color = ggplot2::guide_legend(nrow = 2,
                                                                   byrow = TRUE))
    lh <- 1.5
    bh <- 8.5
  }
  
  # Combine plot and numcases grobs side-by-side. To do this, we want a common 
  # legend over the plot, which is obtained by usingfn_prof_legend
  mylegend <- fn_prof_legend(p_out)
  
  if (plot_num_cases) {
    ncy    <- "num_cases"
    ylabel <- "Num. cases"
    p_nc  <- df %>% 
      ggplot2::ggplot(aes(y     = p,
                          color = forcats::fct_inorder(fcst_model))) +
      ggplot2::geom_path(aes(x     = get(ncy)),
                         linewidth = line_size) +
      ggplot2::geom_point(aes(x  = get(ncy)),
                          stroke = stroke_size,
                          size   = point_size) +
      ggplot2::labs(y     = " ",
                    x     = ylabel,
                    color = " ") +
      ptheme_nc +
      ggplot2::scale_color_manual(values = mcolors) +
      ggplot2::scale_y_reverse() + 
      ggplot2::theme(axis.text.x = ggplot2::element_text(hjust = 0.75))

    p_xlim   <- ggplot2::layer_scales(p_nc)$x$range$range
    c_breaks <- unique(round(pracma::linspace(p_xlim[1],p_xlim[2],2),0))
    p_nc     <- p_nc + ggplot2::scale_x_continuous(breaks = c_breaks,
                                                   labels = as.character(c_breaks))
    p_tot    <- gridExtra::grid.arrange(
                  mylegend,
                  gridExtra::arrangeGrob(p_out + theme(legend.position = "none"),
                                         p_nc + theme(legend.position = "none"),
                                         ncol    = 2,
                                         nrow    = 1,
                                         widths  = c(4,1.0),
                                         heights = c(4)),
                  top = grid::textGrob(paste0(ptitle," \n",subtitle_str),
                                       x     = 0.1,
                                       hjust = 0,
                                       gp    = grid::gpar(fontsize = 8)),
                  nrow    = 2,
                  heights = c(lh,bh))
  } else {
    
    p_tot <- gridExtra::grid.arrange(
                  mylegend,
                  gridExtra::arrangeGrob(p_out + theme(legend.position = "none"),
                                         ncol    = 1, 
                                         nrow    = 1,
                                         widths  = c(4),
                                         heights = c(4)),
                  top = textGrob(paste0(ptitle," \n",subtitle_str),
                               x     = 0.1,
                               hjust = 0,
                               gp    = grid::gpar(fontsize = 8)),
                  nrow    = 2,
                  heights = c(lh,bh))
  }
  
  return(p_tot)
  
}

#================================================#
# LEGEND FOR UA PROFILES
#================================================#

fn_prof_legend <- function(a.gplot){
  tmp    <- ggplot2::ggplot_gtable(ggplot2::ggplot_build(a.gplot))
  leg    <- which(sapply(tmp$grobs, function(x) x$name) == "guide-box")
  legend <- tmp$grobs[[leg]]
  return(legend)
}

#================================================#
# HIGHLIGHT WHICH STATIONS HAVE LARGE RMSE
#================================================#

fn_sid_issue_table <- function(df,
                               fxoption_list,
                               vroption_list,
                               vlt="NA",
                               vth="NA"){
  
  # Read options
  c_ftyp      <- vroption_list$c_ftyp
  score       <- vroption_list$score;
  cycle       <- vroption_list$cycle;
  station     <- vroption_list$station;
  xg_str      <- vroption_list$xg_str
  png_archive <- fxoption_list$png_archive;
  sdate       <- fxoption_list$sdate;
  edate       <- fxoption_list$edate;
  param       <- fxoption_list$param
  
  mnames               <- unique(df[[1]][["fcst_model"]])
  num_stat             <- unique(df[[1]][["SID"]])
  stns_lrmse           <- df[[1]] %>% 
    dplyr::filter(fcst_model == mnames[1]) %>%
    dplyr::arrange(-rmse)
  ns_val               <- min(50,num_stat) # Info for 50 stations
  stns_lrmse           <- stns_lrmse[1:ns_val,] %>% 
    dplyr::select("fcst_model",
                  "valid_hour",
                  "fcst_cycle",
                  "SID",
                  "lat",
                  "lon",
                  "rmse",
                  "num_cases")
  stns_lrmse[["rmse"]] <- round(stns_lrmse[["rmse"]],2)
  
  # Get corresponding png name
  png_fname <- fn_png_name(c_ftyp,
                           score,
                           xg_str,
                           param,
                           cycle,
                           sdate,
                           edate,
                           station,
                           vlt,
                           vth)
  tab_fname <- paste0("SIDtable-",png_fname)
  tab_fname <- gsub(".png",".csv",tab_fname)
  
  # Save as a table
  write.table(stns_lrmse,
              file      = file.path(png_archive,tab_fname),
              sep       = ",",
              row.names = FALSE)
}

#================================================#
# A WRAPPER FUNCTION FOR CREATING ALL 
# AUXILIARY PLOTS
#================================================#
fn_aux <- function(fc,
                   title_str,
                   subtitle_str,
                   fxoption_list,
                   vroption_list,
                   rolling_verif,
                   plot_fd = FALSE,
                   use_parallel = FALSE,
                   plot_scat = TRUE){
  
  if (grepl("Mbr000",title_str)) {
    cprefix <- "ctrl"
  } else {
    cprefix <- ""
  }
  
  p_list <- list()
  
  if (!rolling_verif) {
    
    # Daily Var 
    group_vars           <- c("fcst_model","valid_hour")
    vroption_list$xgroup <- "valid_hour"
    vroption_list$score  <- paste0(cprefix,"dailyvar")
    vroption_list$xg_str <- "vh"
    p <- fn_dvar_ts(fc,
               group_vars,
               title_str,
               subtitle_str,
               fxoption_list,
               vroption_list,
               use_parallel = use_parallel)
    p_list[[length(p_list) + 1]] <- p
    
    # Frequency distribution 
    if (plot_fd) {
      vroption_list$xgroup <- "NA"
      vroption_list$score  <- paste0(cprefix,"freqdist")
      vroption_list$xg_str <- "NA";
      fn_freqdist(fc,
                  title_str,
                  subtitle_str,
                  fxoption_list,
                  vroption_list)
    }
    
    # Alternative freqhist method for freq dist plots
    vroption_list$xgroup <- "mids"
    vroption_list$xg_str <- "cls"
    p <- fn_freqhist(fc,
                title_str,
                subtitle_str,
                fxoption_list,
                vroption_list,
                use_parallel = use_parallel)
    if (length(p)>0){
      p_list[[length(p_list) + 1]] <- p[[1]]
      p_list[[length(p_list) + 1]] <- p[[2]]
    }
    
    # Quantile-quantile plots
    vroption_list$xgroup <- "qobs"
    vroption_list$score  <- paste0(cprefix,"quant")
    vroption_list$xg_str <- "qobs"
    p <- fn_quant(fc,
                  title_str,
                  subtitle_str,
                  fxoption_list,
                  vroption_list,
                  use_parallel = use_parallel)
    p_list[[length(p_list) + 1]] <- p
    vroption_list$score  <- paste0(cprefix,"qdiff")
    p <- fn_quant(fc,
                  title_str,
                  subtitle_str,
                  fxoption_list,
                  vroption_list,
                  use_parallel = use_parallel)
    p_list[[length(p_list) + 1]] <- p
    
  }
  
  # Timeseries 
  if ("valid_ymd" %in% names(fc)) {
    group_vars           <- c("fcst_model","valid_ymd")
    vroption_list$xgroup <- "valid_ymd"
  } else {
    group_vars           <- c("fcst_model","valid_dttm")
    vroption_list$xgroup <- "valid_dttm"
  }
  vroption_list$score  <- paste0(cprefix,"timeseries")
  vroption_list$xg_str <- "vd"
  p <- fn_dvar_ts(fc,
             group_vars,
             title_str,
             subtitle_str,
             fxoption_list,
             vroption_list,
             use_parallel = use_parallel)
  p_list[[length(p_list) + 1]] <- p
  
  # Scatter plots
  if (plot_scat) {
  vroption_list$xgroup <- "NA"
  vroption_list$score  <- paste0(cprefix,"scatterplot")
  vroption_list$xg_str <- "NA";
  fn_scatterplot(fc,
                 title_str,
                 subtitle_str,
                 fxoption_list,
                 vroption_list)
  # Individual hours for scatterplots
  if (!is.null(vroption_list$scat_lts)) {
    for (slt in vroption_list$scat_lts) {
      if (slt %in% unique(fc$lead_time)) {
        subtitle_1 <- strsplit(subtitle_str,"+",fixed=T)[[1]][1]
        subtitle_2 <- strsplit(subtitle_str,":",fixed=T)[[1]][2]
        subtitle_c <- paste0(subtitle_1,"+",slt," :",subtitle_2)
        vroption_list$lt_used <- slt
        fn_scatterplot(fc %>% filter(lead_time == slt),
                       title_str,
                       subtitle_c,
                       fxoption_list,
                       vroption_list)
      } else {
        cat("Did not plot scatterplot as leadtime",slt,"was not found in selection",subtitle_str,"\n")
      }
    }
  }
  }
  
  return(p_list)
}


#================================================#
# COMPUTE THE DAILY VARIATION/TIMESERIES
#================================================#

fn_dvar_ts <- function(fc,
                       group_vars,
                       title_str,
                       subtitle_str,
                       fxoption_list,
                       vroption_list,
                       use_parallel = FALSE){
  
  # Read options
  p_info     <- list()
  score      <- vroption_list$score
  station    <- vroption_list$station
  score_orig <- score
  if (grepl("mbr",score)) {
    score <- gsub("mbr","",score)
  }
  
  if (grepl("ctrl",score)) {
    score               <- gsub("ctrl","",score)
    vroption_list$score <- score
  }
  
  dv <- fc %>% 
    dplyr::group_by_at(group_vars) %>%
    dplyr::summarise(!!score  := mean(fcst),
                     mean_obs  = mean(OBS),
                     num_cases = n())
  
  # Replace mean_obs by "OBS" in fcst_model (or member)
  if (grepl("mbr",score_orig)) {
    dv_tmp <- dplyr::filter(dv,member == unique(dv[["member"]][1]))
    dv_tmp <- dplyr::mutate(dv_tmp,member = "OBS","{score}" := mean_obs)
  } else {
    dv_tmp <- dplyr::filter(dv,fcst_model == unique(dv[["fcst_model"]])[1])
    dv_tmp <- dplyr::mutate(dv_tmp,fcst_model = "OBS","{score}" := mean_obs)
  }
  dv <- dplyr::bind_rows(dv,dv_tmp)
  dv <- dplyr::select(dv,-mean_obs)
  
  # Call plotting
  if (!use_parallel) {
  p_c <- fn_plot_point(dv,
                       title_str,
                       subtitle_str,
                       fxoption_list,
                       vroption_list)
  
  if (fxoption_list$plot_num_cases & (!grepl("mbr",score_orig))) {
    p_nc  <- fn_plot_numcases(dv,
                              fxoption_list,
                              vroption_list)
    p_c   <- fn_nc_combine(p_c,p_nc)
  }
  
  fn_save_png(p_c           = p_c,
              fxoption_list = fxoption_list,
              vroption_list = vroption_list,
              fcst_type     = fxoption_list$c_ftyp,
              score         = score_orig,
              vlt           = vroption_list$lt_used)
  } else {
  p_info <- list("verif"     = dv,
                 "title"     = title_str,
                 "subtitle"  = subtitle_str,
                 "vroptions" = vroption_list,
                 "vlt"       = vroption_list$lt_used,
                 "vth"       = "NA",
                 "fcst_type" = fxoption_list$c_ftyp,
                 "score"     = score_orig,
                 "p_cases"   = (fxoption_list$plot_num_cases) & (!grepl("mbr",score_orig)),
                 "p_map"     = FALSE,
                 "p_prof"    = FALSE)
  }
  return(p_info)
}

#================================================#
# COMPUTE THE QUANTILE-QUANTILE PLOT
#================================================#

fn_quant <- function(fc,
                     title_str,
                     subtitle_str,
                     fxoption_list,
                     vroption_list,
                     use_parallel = FALSE){
  
  # Read options
  p_info     <- list()
  score      <- vroption_list$score
  station    <- vroption_list$station
  score_orig <- score
  if (grepl("mbr",score)) {
    score <- gsub("mbr","",score)
  }
  
  if (grepl("ctrl",score)) {
    score               <- gsub("ctrl","",score)
    vroption_list$score <- score
  }
  
  # Get quants for each fcst_model
  qq_inc  <- 0.01
  qq_vals <- c(seq(qq_inc/10,2*qq_inc,qq_inc/10),
               seq(2*qq_inc,1-2*qq_inc,qq_inc),
               seq(1-2*qq_inc,1-(qq_inc/10),qq_inc/10)) %>% unique()
  dv <- fc %>% 
    dplyr::group_by(fcst_model) %>%
    dplyr::reframe(quant = unname(quantile(fcst,qq_vals)))
  # Get obs quants
  dv_tmp <- fc %>% 
    dplyr::filter(fcst_model == unique(fc$fcst_model)[1]) %>%
    dplyr::group_by(fcst_model) %>%
    dplyr::reframe(qobs = unname(quantile(OBS,qq_vals)))
  dv$qobs <- rep(dv_tmp$qobs,length(unique(dv$fcst_model)))
  # Also compute the diff in forecast and observed quant
  dv <- dv %>%
    dplyr::mutate(qdiff = quant - qobs)
  
  # Call plotting
  if (!use_parallel) {
    p_c <- fn_plot_point(dv,
                         title_str,
                         subtitle_str,
                         fxoption_list,
                         vroption_list)
    
    fn_save_png(p_c           = p_c,
                fxoption_list = fxoption_list,
                vroption_list = vroption_list,
                fcst_type     = fxoption_list$c_ftyp,
                score         = score_orig,
                vlt           = vroption_list$lt_used)
  } else {
    p_info <- list("verif"     = dv,
                   "title"     = title_str,
                   "subtitle"  = subtitle_str,
                   "vroptions" = vroption_list,
                   "vlt"       = vroption_list$lt_used,
                   "vth"       = "NA",
                   "fcst_type" = fxoption_list$c_ftyp,
                   "score"     = score_orig,
                   "p_cases"   = FALSE,
                   "p_map"     = FALSE,
                   "p_prof"    = FALSE)
  }
  return(p_info)
}

#================================================#
# COMPUTE THE NORMALISED FORECAST ACTVITY
#================================================#

fn_nfa <- function(fc,
                   title_str,
                   subtitle_str,
                   fxoption_list,
                   vroption_list,
                   clim_name,
                   vc = NA_character_){
  
  # Read options
  score      <- vroption_list$score
  station    <- vroption_list$station
  param      <- fxoption_list$param
  score_orig <- score
  if (grepl("mbr",score)) {
    score <- gsub("mbr","",score)
  }
  if (grepl("ctrl",score)) {
    score               <- gsub("ctrl","",score)
    vroption_list$score <- score
  }
  
  # Grab climatology from the dataset
  clim_data  <- fc %>% 
    dplyr::filter(fcst_model == clim_name) %>%
    dplyr::mutate(clm = fcst) %>%
    dplyr::select(-fcst,-fcst_model)
  model_data <- fc %>% dplyr::filter(fcst_model != clim_name)
  
  # Merge climatology data into model data
  model_data <- dplyr::inner_join(
    model_data,
    clim_data,
    relationship = "many-to-one",
    by = setdiff(colnames(clim_data),"clm")
  )
  
  # Then compute the forecast activity. Need to be careful with vc
  cols_to_grp <- c("fcst_model","lead_time")
  ua_units    <- ""
  if (!is.na(vc)) {
    if (vc == "pressure") {
      cols_to_grp <- c(cols_to_grp,"p")
      ua_units    <- "hPa"
    } else if (vc == "height") {
      cols_to_grp <- c(cols_to_grp,"z")
      ua_units    <- "m" # ??? assumed!
    }
  }
  fc_act <- model_data %>% 
    dplyr::group_by_at(cols_to_grp) %>%
    dplyr::summarise(fcact = sd(fcst - clm),
                     num_cases = n())
  # And the observation activity (repeat over fcst_model for future merging)
  ob_act <- model_data %>% 
    dplyr::group_by_at(cols_to_grp) %>%
    dplyr::summarise(obact = sd(OBS - clm),
                     num_cases = n())
  # Then the NFA
  fc_act <- dplyr::inner_join(fc_act,
                              ob_act,
                              relationship="one-to-one",
                              by = setdiff(colnames(ob_act),c("fcact","obact"))) %>%
    dplyr::mutate(nfa = fcact/obact)

  subtitle_str <- paste0(subtitle_str," : Relative to ",clim_name)
  if ("p" %in% colnames(fc_act)) {
    fc_act$iter <- fc_act$p
  } else if ("z" %in% colnames(fc_act)) {
    fc_act$iter <- fc_act$z
  } else {
    fc_act$iter <- -99 # dummy
  }
  iter_lvls <- unique(fc_act$iter)
  
  # Call plotting
  for (iter_lvl in iter_lvls) {
    
    c_title_str <- title_str
    if (iter_lvl >= 0) {
      c_title_str  <- gsub(paste0(stringr::str_to_title(param)," : "),
                           paste0(stringr::str_to_title(param),iter_lvl,ua_units," : "),
                           c_title_str)
      iter_lvl_png <- iter_lvl
    } else {
      iter_lvl_png <- "NA"
    }
  
    p_c <- fn_plot_point(fc_act %>% dplyr::filter(iter == iter_lvl),
                         c_title_str,
                         subtitle_str,
                         fxoption_list,
                         vroption_list)
    p_nc <- fn_plot_numcases(fc_act %>% dplyr::filter(iter == iter_lvl),
                             fxoption_list,
                             vroption_list)
    p_c  <- fn_nc_combine(p_c,p_nc)
    
    fn_save_png(p_c           = p_c,
                fxoption_list = fxoption_list,
                vroption_list = vroption_list,
                fcst_type     = fxoption_list$c_ftyp,
                score         = score_orig,
                vlt           = iter_lvl_png)
    
  }
    
  return(fc_act)
  
}

#================================================#
# FREQUENCY DISTRIBUTION
#================================================#

fn_freqdist <- function(fc,
                        title_str,
                        subtitle_str,
                        fxoption_list,
                        vroption_list){
  
  # Remove "mbr/CTRL/_" from the title
  title_scores <- gsub("mbr","",vroption_list$score) 
  title_scores <- gsub("ctrl","",vroption_list$score) 
  title_scores <- gsub("_"," ",stringr::str_to_title(title_scores)) 
  ptitle       <- paste0(paste0(title_scores,collapse = ", ")," : ",title_str)
  param        <- fxoption_list$param
  num_models   <- fxoption_list$num_models
  
  # Add in filter for precipitation to only plot values > threshold
  if (grepl("AccPcp",param,fixed = TRUE)) {
    pcp_thr <- 0.1
    fc <- fc %>% dplyr::filter(fcst > pcp_thr,OBS > pcp_thr)
  }
  
  if (nrow(fc) == 0 ) {
    warning("No data for ",param," freqdist plot, skipping!")
  } else {
    if (grepl("mbr",vroption_list$score)) {
      
      fc_obs  <- fc %>% dplyr::filter(member == unique(fc[["member"]][1]))
      fc_obs  <- fc_obs %>% dplyr::mutate(member = "OBS",fcst = OBS)
      fc_mean <- fc %>% dplyr::filter(member == "mean")
      fc_ctrl <- fc %>% dplyr::filter(member == "mbr000")
      fc      <- fc %>% dplyr::filter(!(member %in% c("mean","spread","OBS")))
      
      p_out <- ggplot2::ggplot() +
        ggplot2::geom_density(data      = fc,
                              aes(x     = fcst,
                                  group = interaction(fcst_model,member)),
                              color     = "gray",
                              linewidth = fxoption_list$line_size,
                              adjust    = fxoption_list$fd_adjust,
                              alpha     = 0.5) +
        ggplot2::geom_density(data      = fc_ctrl,
                              aes(x     = fcst,
                                  group = fcst_model,
                                  color = "mbr000"),
                              linewidth = fxoption_list$line_size,
                              adjust    = fxoption_list$fd_adjust,
                              alpha     = 0.5) +
        ggplot2::geom_density(data      = fc_mean,
                              aes(x     = fcst,
                                  group = fcst_model,
                                  color = "mean"),
                              linewidth = fxoption_list$line_size,
                              adjust    = fxoption_list$fd_adjust,
                              alpha     = 0.5) +
        ggplot2::geom_density(data      = fc_obs,
                              aes(x     = fcst,
                                  group = fcst_model,
                                  color = "OBS"),
                              linewidth = fxoption_list$line_size,
                              adjust    = fxoption_list$fd_adjust,
                              alpha     = 0.5) +
        ggplot2::facet_wrap(vars(fcst_model),
                            ncol = min(fxoption_list$num_models,2)) +
        ggplot2::labs(x        = fxoption_list$par_unit,
                      y        = "Density",
                      color    = "",
                      title    = ptitle,
                      subtitle = subtitle_str) +
        fxoption_list$ptheme_l
      
    } else {
      
      fc_obs <- fc %>% dplyr::filter(
        fcst_model == unique(fc[["fcst_model"]][1]))
      
      p_out <- ggplot2::ggplot() +
        ggplot2::geom_density(data      = fc,
                              aes(x     = fcst,
                                  color = forcats::fct_inorder(fcst_model)),
                              linewidth = fxoption_list$line_size,
                              adjust    = fxoption_list$fd_adjust) +
        ggplot2::geom_density(data      = fc_obs,
                              aes(x     = OBS,
                                  color = "OBS"),
                              linewidth = fxoption_list$line_size,
                              adjust    = fxoption_list$fd_adjust) +
        ggplot2::labs(x        = fxoption_list$par_unit,
                      y        = "Density",
                      color    = "",
                      title    = ptitle,
                      subtitle = subtitle_str) +
        fxoption_list$ptheme_l + 
        ggplot2::scale_color_manual(values = fxoption_list$mcolors)
      
    }
    
    cp_xlim <- ggplot2::layer_scales(p_out)$x$range$range
    if ((cp_xlim[1] < 0) & (cp_xlim[2] > 0) &
        (!grepl("AccPcp",fxoption_list$param,fixed = TRUE))) {
      p_out <- p_out + ggplot2::geom_vline(xintercept = 0,
                                           linewidth  = fxoption_list$line_size,
                                           color      = "black",
                                           linetype   = "dashed")
    }  
    
    # Change to log axis for precip
    if (grepl("AccPcp",param,fixed = TRUE)) {
      p_out <- p_out + ggplot2::scale_x_continuous(trans = "log10")
    }
    
    # Change the legend to multiple rows if required
    if ((num_models == 3)) {
      p_out <- p_out + ggplot2::theme(
        legend.text = ggplot2::element_text(size = 8))
    } else if (num_models >= 4) {
      p_out <- p_out + ggplot2::guides(
        color = guide_legend(nrow = 2,byrow = TRUE))
      p_out <- p_out + ggplot2::theme(
        legend.text = ggplot2::element_text(size = 8))
    }
    
    fn_save_png(p_c           = p_out,
                fxoption_list = fxoption_list,
                vroption_list = vroption_list,
                fcst_type     = fxoption_list$c_ftyp,
                score         = vroption_list$score,
                vlt           = vroption_list$lt_used)
    
  }
  
}

#================================================#
# FREQUENCY HIST/BIAS USING CLASSES
#================================================#

fn_freqhist <- function(fc,
                        title_str,
                        subtitle_str,
                        fxoption_list,
                        vroption_list,
                        use_parallel = FALSE){
  
  p_info       <- list()
  title_scores <- gsub("mbr","",vroption_list$score) 
  title_scores <- gsub("ctrl","",vroption_list$score) 
  title_scores <- gsub("_"," ",str_to_title(title_scores)) 
  ptitle       <- paste0(paste0(title_scores,collapse = ", ")," : ",title_str)
  param        <- fxoption_list$param;
  par_unit     <- fxoption_list$par_unit
  if (grepl("Mbr000",title_str)) {
    cprefix <- "ctrl"
  } else {
    cprefix <- ""
  }
  
  # Define the breaks to be used in histogram plotting
  gpc      <- get_param_classes(param,par_unit,score = "freq")
  p_breaks <- gpc$brks
  plot_ind <- gpc$plot_ind
  log_ind  <- gpc$log_ind
  
  vroption_list$p_breaks <- p_breaks
  vroption_list$log_ind  <- log_ind
  
  if (plot_ind) {
    
    if (grepl("mbr",vroption_list$score)) {
      
      warning("Freq hist plot not implemented for ensemble scores yet")
      
    } else {
      
      # Get obs counts based on p_breaks
      fc_obs <- fc %>% dplyr::filter(
        fcst_model == unique(fc[["fcst_model"]][1]))
      o_hist <- ggplot2::ggplot() +
        ggplot2::geom_histogram(data   = fc_obs,
                                aes(x  = OBS),
                                breaks = p_breaks,
                                closed = "right")
      o_hist <- ggplot2::layer_data(o_hist)
      o_hist <- o_hist %>% dplyr::filter(count > 0)
      
      # Convert to a suitable tibble
      df_ob            <- NULL
      df_ob$mids       <- o_hist$x
      df_ob$freqhist   <- o_hist$count
      df_ob$obs_count  <- o_hist$count # For consistency with df_fh below
      df_ob$fcst_model <- "OBS"
      df_ob            <- tibble::as_tibble(df_ob)
      
      # Now do the same for the forecast data. Loop over models and get freq
      df_fh <- NULL
      for (mn in unique(fc[["fcst_model"]])) {
        fhp <- fc %>% dplyr::filter(fcst_model == mn) %>%
          ggplot2::ggplot() + 
          ggplot2::geom_histogram(aes(x  = fcst),
                                  breaks = p_breaks,
                                  closed = "right")
        f_hist            <- ggplot2::layer_data(fhp)
        f_hist            <- f_hist %>% dplyr::filter(x %in% df_ob$mids)
        df_tmp            <- NULL
        df_tmp$mids       <- f_hist$x
        df_tmp$freqhist   <- f_hist$count
        df_tmp$obs_count  <- df_ob$obs_count
        df_tmp$fcst_model <- mn
        df_tmp$freq_bias  <- df_tmp$freqhist/df_tmp$obs_count
        df_tmp            <- tibble::as_tibble(df_tmp)
        df_fh             <- dplyr::bind_rows(df_fh,df_tmp)
      }
      
      df_fb <- df_fh
      df_fh <- df_fh %>% dplyr::select(-freq_bias)
      df_fh <- dplyr::bind_rows(df_fh,df_ob)
      
    }
    
    if (nrow(df_fh) > 0) {
      
      # Plot histogram
      if (!use_parallel) {
      vroption_list$score <- "freqhist"
      p_c                 <- fn_plot_point(df_fh,
                                           title_str,
                                           subtitle_str,
                                           fxoption_list,
                                           vroption_list)
      score_ps            <- paste0(cprefix,"freqhist")
      
      fn_save_png(p_c           = p_c,
                  fxoption_list = fxoption_list,
                  vroption_list = vroption_list,
                  fcst_type     = fxoption_list$c_ftyp,
                  score         = score_ps,
                  vlt           = vroption_list$lt_used)
      
      # Plot associated freq_bias
      vroption_list$score <- "freq_bias"
      p_c                 <- fn_plot_point(df_fb,
                                           title_str,
                                           subtitle_str,
                                           fxoption_list,
                                           vroption_list)
      p_nc                <- fn_plot_numcases(df_fb,
                                              fxoption_list,
                                              vroption_list)
      p_c                 <- fn_nc_combine(p_c,p_nc,h1=3.75,h2=1.25)
      score_ps            <- paste0(cprefix,"freq_bias")
      
      fn_save_png(p_c           = p_c,
                  fxoption_list = fxoption_list,
                  vroption_list = vroption_list,
                  fcst_type     = fxoption_list$c_ftyp,
                  score         = score_ps,
                  vlt           = vroption_list$lt_used)
      } else {
      vroption_list$score <- "freqhist"
      score_ps            <- paste0(cprefix,"freqhist")
      p_info[[1]] <- list("verif"     = df_fh,
                          "title"     = title_str,
                          "subtitle"  = subtitle_str,
                          "vroptions" = vroption_list,
                          "vlt"       = vroption_list$lt_used,
                          "vth"       = "NA",
                          "fcst_type" = fxoption_list$c_ftyp,
                          "score"     = score_ps,
                          "p_cases"   = FALSE,
                          "p_map"     = FALSE,
                          "p_prof"    = FALSE)
      
      vroption_list$score <- "freq_bias"
      score_ps            <- paste0(cprefix,"freq_bias")
      p_info[[2]] <- list("verif"     = df_fb,
                          "title"     = title_str,
                          "subtitle"  = subtitle_str,
                          "vroptions" = vroption_list,
                          "vlt"       = vroption_list$lt_used,
                          "vth"       = "NA",
                          "fcst_type" = fxoption_list$c_ftyp,
                          "score"     = score_ps,
                          "p_cases"   = TRUE,
                          "p_map"     = FALSE,
                          "p_prof"    = FALSE,
                          "ncc_h1"    = 3.75,
                          "ncc_h2"    = 1.25)
      }
    }
  } # plot_ind
  
  return(p_info)
  
}

#================================================#
# DEFINE PARAMETER CLASESS/BREAKS
#================================================#

get_param_classes <- function(param,par_unit,score = "freq") {
  
  # A function to define all parameter breaks for bias/rmse maps and freq hist.
  # For bias/rmse breaks we largely following those in Monitor.
  
  # Set defaults
  brks        <- NULL
  scale_fac   <- NULL
  scale_mult  <- NULL
  scale_round <- NULL
  plot_ind    <- TRUE
  log_ind     <- FALSE
  par_unit    <- tolower(par_unit)
  
  # Do not need to run this if score is num_obs
  if (score == "num_obs") {
    return(list("brks"     = NULL,
                "plot_ind" = TRUE,
                "log_ind"  = FALSE))
  }
  
  if (param %in% c("Pmsl","msl")) {
    
    # Assuming hPa as default
    if (score %in% c("bias","mean_bias")) {
      brks <- seq(-5,-0.5,0.5)
      brks <- c(brks,-0.25,0.25,-rev(brks))
    } else if (score == "freq"){
      brks <- seq(900,1060,2.5)
    } else {
      brks <- seq(0,5,0.5)
    }
    
    if (par_unit %in% c("hpa")) {
      scale_fac   <- 1
      scale_mult  <- T
      scale_round <- 0
    } else if (par_unit %in% c("pa")) {
      scale_fac   <- 100
      scale_mult  <- T
      scale_round <- 0
    }
    
  } else if (param %in% c("Ps","sp")) {
    
    # Assuming hPa as default
    if (score %in% c("bias","mean_bias")) {
      brks <- seq(-20,-2,2)
      brks <- c(brks,-1,1,-rev(brks))
    } else if (score == "freq") {
      brks <- seq(600,1100,10)
    } else {
      brks <- seq(0,15,1)
    }
    
    if (par_unit %in% c("hpa")) {
      scale_fac   <- 1
      scale_mult  <- T
      scale_round <- 0
    } else if (par_unit %in% c("pa")) {
      scale_fac   <- 100
      scale_mult  <- T
      scale_round <- 0
    }
    
  } else if ((gsub('[0-9]+$','',param) == "Z") ||
             (gsub('[0-9]+$','',param) == "z")) {
    
    # Assuming m as default
    if (score %in% c("bias","mean_bias")) {
      brks <- seq(-30,-2.5,2.5)
      brks <- c(brks,-1,1,-rev(brks))
    } else if (score == "freq") {
      brks <- seq(0,25000,100)
    } else {
      brks <- seq(0,40,2.5)
    }
    
    if (par_unit %in% c("m")) {
      scale_fac   <- 1
      scale_mult  <- T
      scale_round <- 0
    }
    
  } else if ((param %in% c("T2m","Td2m","Tmax","Tmin","2t","2d","t2m","skt")) || 
             (grepl("T2m",param,fixed=TRUE)) || 
             (gsub('[0-9]+$','',param) == "T") ||
             (gsub('[0-9]+$','',param) == "Td") || 
             (gsub('[0-9]+$','',param) == "t")) {
    
    # Assuming degC as default
    if (score %in% c("bias","mean_bias")) {
      brks <- seq(-6,-1,1)
      brks <- c(brks,-0.5,0.5,-rev(brks))
    } else if (score == "freq") {
      brks <- seq(-50,50,2.5)
    } else {
      brks <- seq(0,10,1)
    }
    
    if (par_unit %in% c("degc","dc","c")) {
      scale_fac   <- 1
      scale_mult  <- T
      scale_round <- 0
    } else if (par_unit %in% c("k")) {
      # Only need to scale for freq plots
      if (score == "freq") {
        scale_fac   <- 273.15
        scale_mult  <- F
        scale_round <- 2
      } else {
        scale_fac   <- 1
        scale_mult  <- T
        scale_round <- 0
      }
    }
    
  } else if ((param %in% c("Q2m","q")) || 
             (gsub('[0-9]+$','',param) == "Q") || 
             (gsub('[0-9]+$','',param) == "q")) {
    
    # Assuming g/kg as default
    if (score %in% c("bias","mean_bias")) {
      brks <- seq(-6,-1,1)
      brks <- c(brks,-0.5,0.5,-rev(brks))
    } else if (score == "freq") {
      brks <- seq(0.5,20,0.5)
    } else {
      brks <- seq(0,10,1)
    }
    
    if (par_unit %in% c("g/kg","g kg-1","gkg-1")) {
      scale_fac   <- 1
      scale_mult  <- T
      scale_round <- 0
    } else if (par_unit %in% c("kg/kg","kg kg-1","kgkg-1")) {
      scale_fac   <- 1/1000
      scale_mult  <- T
      scale_round <- 4
    }
    
  } else if ((param %in% c("S10m","Gmax","Smax","G10m","10u","10v","ws10m")) ||
             (grepl("S10m",param,fixed=TRUE)) ||
             (gsub('[0-9]+$','',param) == "S") || 
             (gsub('[0-9]+$','',param) == "ws")) {
    
    # Assuming m/s as default
    if (score %in% c("bias","mean_bias")) {
      brks <- seq(-10,-1,1)
      brks <- c(brks,-0.5,0.5,-rev(brks))
    } else if (score == "freq") {
      brks <- c(1,2.5,5,7.5,10,12.5,15,17.5,20,22.5,25,30,35,40,50,60,70,80)
    } else {
      brks <- seq(0,15,1)
    }
    
    if (par_unit %in% c("m/s","m s-1","ms-1")) {
      scale_fac   <- 1
      scale_mult  <- T
      scale_round <- 0
    } else if (par_unit %in% c("km/h","km h-1","kmh-1")) {
      scale_fac   <- 3.6
      scale_mult  <- T
      scale_round <- 1
    } else if (par_unit %in% c("kts")) {
      scale_fac   <- 1.94384
      scale_mult  <- T
      scale_round <- 1
    }
    
  } else if ((param %in% c("D10m")) || (gsub('[0-9]+$','',param) == "D")){
    
    # Assuming degrees as default
    if (score %in% c("bias","mean_bias")){
      brks <- seq(-180,-30,30)
      brks <- c(brks,-15,15,-rev(brks))
    } else if (score == "freq") {
      brks <- seq(-10,350,20)
    } else {
      brks <- seq(0,180,30)
    }
    
    # No alternative units
    if (par_unit %in% c("degrees","deg")) {
      scale_fac   <- 1
      scale_mult  <- T
      scale_round <- 0
    }
    
  } else if ((param %in% c("RH2m")) || (gsub('[0-9]+$','',param) == "RH")){
    
    # Assuming percent as default
    if (score %in% c("bias","mean_bias")) {
      brks <- seq(-25,-5,5)
      brks <- c(brks,-2.5,2.5,-rev(brks))
    } else if (score == "freq") {
      brks <- seq(25,100,5)
    } else {
      brks <- seq(0,100,10)
    }
    
    # No alternative units
    if (par_unit %in% c("percent","%","per")) {
      scale_fac   <- 1
      scale_mult  <- T
      scale_round <- 0
    }
    
  } else if (param %in% c("Cbase")) {
    
    # Assuming ft is default
    if (score %in% c("bias","mean_bias")) {
      brks <- c(-40000,-30000,-20000,-10000,-5000,-2500,-1000)
      brks <- c(brks,-rev(brks))
    } else if (score == "freq") {
      brks <- c(0,100,500,1000,1500,2000,3000,5000,7000,10000,15000,20000)
      log_ind <- TRUE
    } else {
      brks <- c(0,2500,5000,10000,15000,20000,25000,30000,40000,50000)
    }
    
    if (par_unit %in% c("ft","feet")) {
      scale_fac   <- 1
      scale_mult  <- T
      scale_round <- 0
    } else if (par_unit %in% c("m")) {
      scale_fac   <- 0.3048
      scale_mult  <- T
      scale_round <- 0
    } else if (par_unit %in% c("km")) {
      scale_fac   <- 0.0003048
      scale_mult  <- T
      scale_round <- 2
    }
    
  } else if (param %in% c("vis")){
    
    # Assuming m is default
    if (score %in% c("bias","mean_bias")) {
      brks <- c(-40000,-30000,-20000,-10000,-5000,-2500,-1000)
      brks <- c(brks,-rev(brks))
    } else if (score == "freq") {
      brks <- c(0,1000,2000,3000,4000,5000,7500,10000,15000,20000,25000,30000,40000)
      log_ind <- TRUE
    } else {
      brks <- c(0,2500,5000,10000,15000,20000,25000,30000,40000,50000)
    }
    
    if (par_unit %in% c("m")) {
      scale_fac   <- 1
      scale_mult  <- T
      scale_round <- 0
    } else if (par_unit %in% c("km")) {
      scale_fac   <- 1/1000
      scale_mult  <- T
      scale_round <- 0
    } else if (par_unit %in% c("ft","feet")) {
      scale_fac   <- 3.28084
      scale_mult  <- T
      scale_round <- 0
    }
    
  } else if (param %in% c("CCtot","CClow","CCmed","CChigh","N75")){
    
    # Assuming default is oktas
    if (score %in% c("bias","mean_bias")) {
      brks <- seq(-8,-2,2)
      brks <- c(brks,-1,1,-rev(brks))
    } else if (score == "freq") {
      brks <- seq(-0.5,8.5,1)
    } else {
      brks <- seq(0,8,1)
    }
    
    if (par_unit %in% c("oktas","0-8")) {
      scale_fac   <- 1
      scale_mult  <- T
      scale_round <- 0
    } else if (par_unit %in% c("percent","%","per")) {
      scale_fac   <- 12.5
      scale_mult  <- T
      scale_round <- 2
    }
    
  } else if ((grepl("Pcp",param,fixed=T)) || (param %in% c("tp"))) {
    
    # Assuming mm/acc period (kg/m^2)
    if (score %in% c("bias","mean_bias")) {
      brks <- seq(-20,-2.5,2.5)
      brks <- c(brks,-1,1,-rev(brks))
    } else if (score == "freq") {
      brks <- c(0.1,0.25,0.5,1,2.5,5,7.5,10,12.5,15,17.5,20,25,30,40,50,75,100,125,150)
      log_ind <- TRUE
    } else {
      brks <- c(seq(0,10,2),12.5,15,17.5,20,25,30,35)
    }
    
    if (par_unit %in% c("kg/m^2","kg m-2","kgm-2")) {
      scale_fac   <- 1
      scale_mult  <- T
      scale_round <- 0
    }
    
  } else if (param == "sc_percentage") {
    
    brks         <- c(-100,-75,-50,-25,-10,-5,-1,1,5,10,25,50,75,100)
    scale_fac    <- 1
    scale_mult   <- T
    scale_round  <- 0

  } else {
    
    cat("Need to add this parameter",param,"in break definitions. Some plots will be skipped.\n")
    plot_ind <- F
    
  }
  
  # Then scale the breaks
  if ((is.null(brks)) || (is.null(scale_fac)) || (is.null(scale_mult)) || (is.null(scale_round))) {
    cat("Did not recognise parameter",param,"with units",par_unit,". Some plots will be skipped.\n")
    plot_ind <- F
  } else {
    brks <- scale_param_classes(brks,
                                scale_fac = scale_fac,
                                scale_mult = scale_mult,
                                scale_round = scale_round)
  }
  
  return(list("brks"     = brks,
              "plot_ind" = plot_ind,
              "log_ind"  = log_ind))
  
}

scale_param_classes <- function(brks,
                                scale_fac = 1,
                                scale_mult = T,
                                scale_round = 0) {

  if ((is.null(brks)) || (is.null(scale_fac)) || (is.null(scale_mult)) || (is.null(scale_round))) {
    stop("NULL passed to scale_param_classes")
  }
      
  # No need to scale in these cases
  if ((scale_fac == 1) & (scale_mult)) {
    return(brks)
  }
  if ((scale_fac == 0) & (!scale_mult)) {
    return(brks)
  }
  
  if (scale_mult) {
    nbrks <- brks*scale_fac
  } else {
    nbrks <- brks + scale_fac
  }
  nbrks <- unique(nbrks)
  
  if (scale_round > 0) {
    nbrks <- unique(round(nbrks,scale_round))
  }
  
  return(nbrks)
  
}

#================================================#
# SCATTERPLOT
# TODO: CAN MOVE OVER TO HARP'S PLOT_SCATTER?
#================================================#

fn_scatterplot <- function(fc,
                           title_str,
                           subtitle_str,
                           fxoption_list,
                           vroption_list){
  
  title_scores <- gsub("mbr","",vroption_list$score)
  title_scores <- gsub("ctrl","",vroption_list$score) 
  title_scores <- gsub("_"," ",str_to_title(title_scores))
  ptitle       <- paste0(paste0(title_scores,collapse = ", ")," : ",title_str)
  
  if ((length(unique(fc$OBS)) > 1) & (length(unique(fc$fcst)) > 1)) {
    
    p_scat    <- fc %>% ggplot2::ggplot(aes(x = OBS,
                                            y = fcst)) +
      ggplot2::geom_hex(bins = fxoption_list$scat_bins) +
      ggplot2::facet_wrap(vars((fcst_model)),
                          ncol = min(fxoption_list$num_models,3))
    max_count <- max(ggplot2::ggplot_build(p_scat)$data[[1]]$count)
    br1       <- unique(round(pracma::logseq(1,max_count,5),0))
    
    oto_col <- "black"
    if (fxoption_list$cmap_hex == "paired") {
      p_scat <- p_scat + ggplot2::scale_fill_gradientn(
        " ",
        colors = fxoption_list$cpal_hex,
        labels = br1,
        breaks = br1,
        trans  = "log")
    } else if (fxoption_list$cmap_hex %in% scico::scico_palette_names()) {
      p_scat <- p_scat + scico::scale_fill_scico(
        " ",
        palette = fxoption_list$cmap_hex,
        direction = -1,
        labels = br1,
        breaks = br1,
        trans  = "log")
      oto_col <- "red"
    } else {
      p_scat <- p_scat + ggplot2::scale_fill_viridis_c(
        " ",
        option = fxoption_list$cpal_hex,
        breaks = br1,
        labels = br1,
        trans  = "log")
    }
    
    p_scat    <- p_scat +
      ggplot2::geom_abline(intercept = 0,
                           slope     = 1,
                           color     = oto_col,
                           linewidth = 0.375) +
      ggplot2::labs(x        = paste0("OBS (",fxoption_list$par_unit,")"),
                    y        = paste0("Forecast (",fxoption_list$par_unit,")"),
                    title    = ptitle,
                    subtitle = subtitle_str) +
      fxoption_list$ptheme_l +
      ggplot2::theme(legend.key.width = unit(1.5,"cm"))
    
    fn_save_png(p_c           = p_scat,
                fxoption_list = fxoption_list,
                vroption_list = vroption_list,
                fcst_type     = fxoption_list$c_ftyp,
                score         = vroption_list$score,
                vlt           = vroption_list$lt_used)
  
  } else {
    message("Fringe case in scatter where all OBS/Forecast values are the same")
  }
  
}

#================================================#
# HELPER FUNCTION TO GET LEADTIMES USED IN PROFILE
# PLOTS
#================================================#

fn_get_lts_used <- function(vh,cyc,allcycles,alllts){
  
  allcycles <- setdiff(allcycles,"All")
  lts_avail <- setdiff(alllts,"All")
  lts_used  <- c()
  
  if (vh == "All") {
    vh = 100
    vh_add <- TRUE
  } else {
    vh_add <- FALSE
    vh = as.integer(vh)
  }
  
  if (cyc == "All") {
    cyc_vec <- allcycles
  } else {
    cyc_vec <- cyc
  }
    
  for (cc in cyc_vec) {
    for (lt in lts_avail) {
      vv <- as.integer(cc) + as.integer(lt)
      if (((vv %% 24) == vh) || (vh_add)) {
        if (is.null(lts_used)) {
          lts_used <- as.integer(lt)
        } else {
          lts_used <- c(lts_used,as.integer(lt))
        }
      }
    }
  }
  lts_used <- sort(unique(lts_used))
  
  if (is.null(lts_used)) {
    lts_used <- ""
  } else {
    if (length(lts_used) > 5) {
      lt_used_fig <- c(lts_used[1],
                       lts_used[2],
                       "... ",
                       lts_used[length(lts_used)-1],
                       lts_used[length(lts_used)])
      lt_used_fig <- paste0(lt_used_fig,collapse = ", ")
    } else {
      lt_used_fig <- paste0(lts_used,collapse = ", ")
    }
    lts_used <- paste("+",lt_used_fig)
  }
  return(lts_used)
  
}

#================================================#
# HELPER FUNCTION FOR DEFINING FIXED LINE COLOURS
# (SUPERSEEDS fn_gen_model_colors)
#================================================#

fn_populate_model_colors <- function(in_names,
                                     cmap,
                                     withobs=FALSE){
  
  # What models exist in cmap
  existing_models  <- intersect(in_names,names(cmap))
  existing_colors  <- cmap[existing_models]
  
  # Additional models to add 
  additional_models <- setdiff(in_names,names(cmap))
  if (length(additional_models) > 0) {
    for (ii in seq_along(additional_models)) {
      new_color <- fn_most_distinct_color(existing_colors)
      existing_colors <- c(existing_colors,new_color)
      names(existing_colors) <- c(setdiff(names(existing_colors),""),
                                  additional_models[ii])
    }
  }
  
  # Then output and add OBS if needed
  model_colors <- unname(existing_colors)
  am           <- names(existing_colors)
  if (withobs) {
    model_colors <- c(model_colors,'#4F4F4F')
    am           <- c(am,"OBS")
  }
  names(model_colors) <- am
  
  return(model_colors)
  
}

#================================================#
# HELPER FUNCTION FOR GENERATING DISTINCT COLORS
# USED BY fn_populate_model_colors
#================================================#

fn_most_distinct_color <- function(in_colors,n=51) {
  
  # Generate candidate colours
  candidates_hsv <- data.frame(
    h = seq(0, 359, length.out = n),
    s = 0.75,
    v = 0.7
  )
  
  candidates_lab <- farver::convert_colour(
    candidates_hsv,
    from = "hsv",
    to =  "lab"
  )
  
  existing <- farver::decode_colour(in_colors,to = "lab")
  
  distances <- farver::compare_colour(
    candidates_lab,
    existing,
    from_space = "lab",
    method = "euclidean"
  )
  
  score <- apply(distances, 1, min)
  best  <- candidates_hsv[which.max(score),,drop=FALSE]
  out   <- farver::encode_colour(best,from = "hsv") %>% unname()
  
  return(out)
  
}

#================================================#
# HELPER FUNCTION FOR DEFINING FIXED LINE COLOURS
# (DEPRECATED IN FAVOUR OF fn_populate_model_colors )
#================================================#

fn_gen_model_colors <- function(in_names,
                                cmap,
                                withobs=FALSE){
  
  # Some fixed model names which the verification scripts know about.
  # The default below considers 20 known models, corresponding to the number
  # available from "trubetskoy" in the pals packages (less last two colours).
  # The number of colours available in RColorBrewer is typically less, while
  # pals offers more options. 
  model_names  <- c("c1",
                    "c2",
                    "c3",
                    "c4",
                    "c5",
                    "c6",
                    "c7",
                    "c8",
                    "c9",
                    "c10",
                    "c11",
                    "c12",
                    "c13",
                    "c14",
                    "c15",
                    "c16",
                    "c17",
                    "c18",
                    "c19",
                    "c20")
  
  # am - names of all models
  # al - corresponding index
  il <- which(model_names %in% in_names)
  if (length(il) > 0) {
    im <- model_names[il]
    om <- setdiff(in_names,im)
    am <- im
    al <- il
    if (length(om) > 0) {
      ol <- which(!model_names %in% in_names)
      ol <- ol[1:length(om)]
      am <- c(am,om)
      al <- c(al,ol)
    }
  } else {
    am <- in_names
    al <- seq(1,length(in_names))
  }
  
  # Generate all of the available colours. 
  # Note that max(al) must be less than the length of the palette
  # Here assuming Rcolorbrewer type or something from pals
  model_colors <- NULL
  pal_length   <- max(al)
  bi           <- rownames(RColorBrewer::brewer.pal.info)
  if (cmap %in% bi) {
    if (RColorBrewer::brewer.pal.info[bi == cmap,]$maxcolors >= pal_length) {
      model_colors <- RColorBrewer::brewer.pal(
        RColorBrewer::brewer.pal.info[bi == cmap,]$maxcolors,
        cmap
        )
    } 
    # Use pals package
  } else if (cmap %in% ls("package:pals")) {
    tmap         <- unname(get(cmap)()) 
    if (cmap == "trubetskoy") {
      # Drop the last two colours (white,black)
      tmap       <- tmap[1:20]
    } 
    if (pal_length <= length(tmap)) {
      model_colors <- tmap
    }
  }
  
  # If not these, then go to the default. In this case the concept of
  # known models is pointless, and we return from here.
  if (is.null(model_colors)) {
    warning(cmap," does not have enough colours/is not in RColorBrewer or pals. As such known models will be ignored.")
    cat("Using R's default line colors\n")
    model_colors <- scales::hue_pal()(length(in_names))
    if (withobs) {
      model_colors <- c(model_colors,'#4F4F4F')
      am           <- c(am,"OBS")
    }
    names(model_colors) <- am
    return(model_colors)
  }
  
  # Now access only speicfic colours corresponding to known models.
  # Unknown models are just drawn from the remainder.
  model_colors <- model_colors[al]
  if (withobs) {
    model_colors <- c(model_colors,'#4F4F4F')
    am           <- c(am,"OBS")
  }
  names(model_colors) <- am
  
  return(model_colors)
}
