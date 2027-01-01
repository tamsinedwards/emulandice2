#' load_design_to_pred: construct design for emulator predictions
#'
#' @description
#' Construct requested design for emulator predictions by sampling inputs.
#'
#' @param design_name Requested design. One of:
#'
#' Sensitivity analysis (called by emulator_build.R)
#' - main effects (MEFFs), i.e. one-at-a-time design (GSAT uses FaIR trajectories)
#' - uniform temperatures over original ensemble ranges
#'
#' Prediction (called by main.R):
#' - fixed temperatures for calibrating ice parameters before final projections
#' - "AR6 prior": shorthand for final priors used in main sea level projections
#'
#' TODO: rename AR6_prior, e.g. to pred_priors
#'
#' @param N_samp   # Number of bins per axis for continuous parameters
#'
#' # Default is used for main effects; passed value is used for fixed_temp
#' For AR6_2LM sample size is set by number of FaIR samples

#' @returns `load_design_to_pred()` returns requested designs for each list
#' member (SSP, or input for main effects).
#'
#' @export

load_design_to_pred <- function(design_name, N_samp = NA) {

  # Prediction designs
  # Main_effects and unif_temps are used by emulator_build.R for emulator validation,
  # fixed_temp is used for calibrating ice sheet model parameters for fixed GSAT,
  # and AR6_2LM is used by main.R to predict
  stopifnot(design_name %in% c("main_effects", "unif_temps", "fixed_temp", "AR6_2LM"))

  # Must specify sample size, or else if FaIR prior cannot specify as read from climate netcdf
  stopifnot( !is.na(N_samp) || (design_name == "AR6_2LM" && is.na(N_samp)) )

  # Set this for calls from emulator_build.R; set in main.R for projections designs
  if ( design_name %in% c("main_effects", "unif_temps") ) prior_choices <- "uniform"

  if (design_name %in% c("main_effects", "unif_temps")) { logfile_design <- logfile_build
  } else logfile_design <- logfile_results

  # Input file for main effects: in inst/extdata
  if ( design_name == "main_effects") gsat_example_file <- "GSAT/FaIR_CMIP_scenario_medians.csv"

  cat("\n_________________________________\n",file = logfile_design, append = TRUE)
  cat(paste("load_design_to_pred:", design_name, "\n\n"), file = logfile_design, append = TRUE)

  # One matrix for each scenario (uniform GSAT, fixed temp and AR6 prior)
  # or each input (main effects)
  design_prior <- list()

  # Loop over design columns
  # This includes dummy variables i.e. expanded factors
  input_names <- colnames(ice_design)

  # Range of prior: mostly will be uniform
  prior_range <- list()
  for ( pp in ice_cont_list ) prior_range[[pp]] <- c(NA, NA)

  # Greenland retreat ----------------------------------------------------------

  # SET EMPIRICAL PRIOR FOR Greenland
  if (i_s == "GIS") {

    if ("retreat" %in% ice_cont_list) {

      cat("Prior for retreat: empirical (Slater et al.)\n", file = logfile_design, append = TRUE)

      # K-distribution from Donald Slater (N = 191)
      # Sample from kernel density estimate of this
      # using same bandwith as original study

      # This was called "data_for_tamsin.txt" in emulandice for IPCC AR6:
      #k_dist_file <- system.file("extdata", "data_for_tamsin.txt", package = "emulandice2", mustWork = TRUE )
      #k_dist_file <- paste0(inputs_ext, "GIS/retreat/GIS_retreat_prior.txt" )
      k_dist_file <- system.file("extdata", "/GIS/retreat/GIS_retreat_prior.txt", package = "emulandice2", mustWork = TRUE )
      cat(paste(k_dist_file, "\n"), file = logfile_design, append = TRUE)

      k_dist <- read.table(k_dist_file)
      retreat_prior_dens <- density(k_dist[,1], n = 10000, bw = 0.0703652)
      retreat_prior <- sample( retreat_prior_dens$x, 10000, replace = TRUE,
                               prob = retreat_prior_dens$y )

      prior_range[["retreat"]] <- range(retreat_prior)

      cat(sprintf("Empirical retreat prior range: [%.4f, %4.f]\n", min(retreat_prior), max(retreat_prior)), file = logfile_design, append = TRUE)

    }
  }

  # Other inputs ------------------------------------------------------------------------

  # USE RANGE FROM SIMULATIONS TO SET UNIFORM PRIORS
  for ( pp in ice_cont_list ) {

    # If not set yet
    if ( is.na(prior_range[[pp]][1])) {
      prior_range[[pp]][1] = min(ice_data[ , pp ])
      prior_range[[pp]][2] = max(ice_data[ , pp ])
    }
  }

  cat("\nInitial ice model input ranges:\n",
      file = logfile_design, append = TRUE)
  for (pp in ice_cont_list ) {
    cat(sprintf( "%s: [%.1e, %.1e]", pp, prior_range[[pp]][1], prior_range[[pp]][2]),"\n",file = logfile_design, append = TRUE)
  }

  # Customise priors ------------------------------------------------------------------------
  # Continuous here; factors will be harder

  # CUSTOMISE PRIORS FOR PROJECTIONS
  # N.B. this list doesn't include unif_temps or main_effects,
  # because these designs are for SA so should be wide and uniform
  if ( design_name %in% c("fixed_temp","AR6_2LM") && prior_choices == "custom" ) {

    # Greenland
    if ( i_s == "GIS" ) {

      # Fixed value at minimum resolution
      if ("resolution" %in% ice_all_list) {

        prior_range[["resolution"]][2] <- prior_range[["resolution"]][1]
        cat(sprintf("\nUsing resolution range: [%.4f, %4.f] km\n",
                    min(prior_range[["resolution"]]), max(prior_range[["resolution"]])),
            file = logfile_design, append = TRUE)

      }

      # Retreat empirical prior
      # 5-95% or 25-75% range of empirical distribution
      if ("retreat" %in% ice_all_list) { # should always be
        if (final_year > 2100) {
          retreat_prior <- retreat_prior[ retreat_prior >= -0.37 & retreat_prior <= -0.06 ]
        } else {
          retreat_prior <- retreat_prior[ retreat_prior >= -0.9705 & retreat_prior <= 0.0070 ]
        }

        # Get min and max of sample to use for main effects design
        prior_range[["retreat"]] <- range(retreat_prior)

        cat(sprintf("\nTRUNCATED RETREAT PRIOR: [%.4f, %4.f]\n",
                    min(retreat_prior),max(retreat_prior)), file = logfile_design, append = TRUE)
      }
    }

    # Antarctica heat flux
    if ( i_s == "AIS" ) {

      # Maximum = 8km
      if ("resolution" %in% ice_all_list) prior_range[["resolution"]][2] <- 8.0

      # Halve the range
      if ("heat_flux_ISMIP6_nonlocal" %in% ice_all_list) {
        prior_range[["heat_flux_ISMIP6_nonlocal"]][2] <-  prior_range[["heat_flux_ISMIP6_nonlocal"]][1] +
          0.5 * (prior_range[["heat_flux_ISMIP6_nonlocal"]][2] - prior_range[["heat_flux_ISMIP6_nonlocal"]][1])
      }
      if ("heat_flux_ISMIP6_nonlocal_slope" %in% ice_all_list) {
        prior_range[["heat_flux_ISMIP6_nonlocal_slope"]][2] <-  prior_range[["heat_flux_ISMIP6_nonlocal_slope"]][1] +
          0.5 * (prior_range[["heat_flux_ISMIP6_nonlocal_slope"]][2] - prior_range[["heat_flux_ISMIP6_nonlocal_slope"]][1])
      }
    }

    # Glaciers: restrict ranges
    if (i_s == "GLA" && "OGGM" %in% model_list ) {

      # Halve the max; should always be in list
      if ("prec_corr_factor" %in% ice_all_list) prior_range[["prec_corr_factor"]][2] <- prior_range[["prec_corr_factor"]][2] / 2.0

      # Halve the range, centred
      if ("temp_bias" %in% ice_all_list) {
        tb_range <- prior_range[["temp_bias"]][2] - prior_range[["temp_bias"]][1]
        prior_range[["temp_bias"]][1] <- prior_range[["temp_bias"]][1] + 0.25*tb_range
        prior_range[["temp_bias"]][2] <- prior_range[["temp_bias"]][2] - 0.25*tb_range
      }
    }

    cat("\nFinal input ranges for projection priors:\n",
        file = logfile_design, append = TRUE)
    for (pp in ice_cont_list ) {
      cat(sprintf( "%s: [%.1e, %.1e]", pp, prior_range[[pp]][1], prior_range[[pp]][2]),"\n",file = logfile_design, append = TRUE)
    }

  }

  # ______________ -------------------------------------------------------------
  # Main effects ---------------------------------------------------------------
  # Design for each parameter
  # Vary one while others fixed at nominals

  # MAIN EFFECTS DESIGN
  # Refactoring of code, and new SVD branch, by Cursor

  if (design_name == "main_effects") {

    # Get nominals for ice inputs

    # Continuous ice model inputs: usually mid-point of prior range above
    # Fixed for GIS retreat (median of retreat distribution)
    nom <- list()
    for (pp in ice_cont_list) {
      if (i_s == "GIS" && pp == "retreat") {
        nom[[pp]] <- -0.17
      } else nom[[pp]] <- mean( as.numeric(prior_range[[pp]]) )
    }
    nom_ice <- unlist(nom)

    # Nominals for factor ice model inputs: zeroes for all dummy columns
    if (length(ice_dummy_list) == 1L && is.na(ice_dummy_list[1L])) { # if no factors
      nom_dum <- numeric(0)
    } else {
      nom_dum <- setNames(numeric(length(ice_dummy_list)), ice_dummy_list)
    }

    # ---- GSAT ----
    # Use FaIR climate trajectories for mean temps or SVD

    # Mean temps (baseline or relative)
    if (temp_input == "mean") {

      # Get FaIR median projections (CMIP6+7 scenarios) from file
      medians_file <- system.file("extdata", gsat_example_file,
                                  package = "emulandice2", mustWork = TRUE)
      climate_prior <- read.csv(medians_file, check.names = FALSE)

      # Get nominal climate: one FaIR scenario median trajectory (M scenario)
      # so that MEFFs for non-GSAT inputs are easier to interpret
      i_nom <- which(climate_prior$expt == "CMIP7" & climate_prior$scenario == "M")
      stopifnot(length(i_nom) == 1L)

      # Keep numeric year columns only
      ycols <- grep("^y[0-9]+$", names(climate_prior), value = TRUE)
      climate_prior <- climate_prior[, ycols, drop = FALSE]

      # Calculate GSAT timeslices from FaIR scenario medians
      gsat_medians <- t(apply(climate_prior, 1, gsat_anom_row,
                              end_years = temps_list,
                              baseline_end = temps_baseline_end,
                              n_yrs = N_temp_yrs))
      gsat_medians <- matrix(gsat_medians, ncol = length(temps_list),
                             dimnames = list(NULL, temps_list_names))

      # Optionally convert to relative timeslices
      if (temp_type == "relative" && length(temps_list) > 1) {
        gsat_medians <- gsat_abs_to_relative(gsat_medians)
      }
      stopifnot( ncol(gsat_medians) == length(temps_list) )

      # Convert to matrix
      C_train <- as.matrix(gsat_medians)

      # Helper function orders GSAT medians by final value for sweeping MEFF
      meff_C <- meff_climate(C_train)

      # Get time slices for nominal
      nom_C <- C_train[i_nom, ]

      # Nice axis labels for plots: final GSAT timeslice
      xlab_climate <- paste0(temps_list_names[length(temps_list_names)],
                             " (FaIR scenario medians)")

    } else {

      # Check we are in the SVD path
      stopifnot(identical(temp_input, "svd"))

      # SVD helper uses previously calculated SVD scores
      meff_C <- meff_climate() # so no C_train argument needed

      # Nominal is median of these
      nom_C <- apply(meff_C$C, 2L, median)

      # Nice axis labels for plots: final year GSAT
      xlab_climate <- paste0(max(gsat_svd$years), " (FaIR scenario medians)")

    }

    # Print GSAT nominals to log file
    cat("MEFF nominal climate:",
        paste(sprintf("%s = %.3f", names(nom_C), nom_C), collapse = ", "), "\n",
        file = logfile_design, append = TRUE)

    # MEFF GSAT: fill GSAT values with ice input nominals
    design_prior[["GSAT"]] <- meff_fill_rows(meff_C$C, nom_ice, nom_dum)

    # Save final GSAT for plot (timeslice if mean; year if SVD)
    # and corresponding axis label
    attr(design_prior[["GSAT"]], "meff_x") <- meff_C$x
    attr(design_prior[["GSAT"]], "meff_xlab") <- xlab_climate

    # ---- Continuous ----

    stopifnot(N_samp >= 2L)

    # For each continuous ice input
    for (pp in ice_cont_list) {

      # Nominal GSATs (number of rows is number of samples of continuous)
      C <- matrix(nom_C, nrow = N_samp, ncol = length(nom_C), byrow = TRUE)
      colnames(C) <- names(nom_C)

      # Fill nominal GSATs and dummy variables
      meff_cont <- meff_fill_rows(C, nom_ice, nom_dum)

      # One special case: truncate extreme tails of retreat distribution
      # (equivalent to using data range; also max range for any projections)
      if (i_s == "GIS" && pp == "retreat") {
        prior_range[[pp]] <- c(-0.9705, 0.0070)
      }

      # MEFF: vary continuous input by row with one-at-a-time design
      # Sample from prior range
      meff_cont[, pp] <- seq(from = as.numeric(prior_range[[pp]][1L]),
                             to = as.numeric(prior_range[[pp]][2L]),
                             length.out = N_samp)


      # Put into main effects design
      design_prior[[pp]] <- meff_cont
    }

    # ---- Factors ----

    if (include_factors) {

      # For each factor
      for (ff in ice_factor_list) {

        if (is.na(ff)) next

        # Get factor levels
        levs <- ice_factor_values[[ff]]
        nlev <- length(levs)

        # Nominal GSATs (number of rows is number of factor levels)
        C <- matrix(nom_C, nrow = nlev, ncol = length(nom_C), byrow = TRUE)
        colnames(C) <- names(nom_C)

        # Initially fill design with nominals
        meff_fac <- meff_fill_rows(C, nom_ice, nom_dum)

        # MEFF: assign 1 to dummy column for each active level
        # as.character() and identical() are so TRUE matches "TRUE" for logicals
        ref <- as.character(ice_factor_values[[ff]][1L])

        for (ll in seq_len(nlev)) {

          lev <- as.character(levs[ll])

          if (!identical(lev, ref)) {
            nm <- paste(ff, lev, sep = ":")
            stopifnot(nm %in% colnames(meff_fac))
            meff_fac[ll, nm] <- 1
          }
        }

        # Put into main effects design; key by factor name ff
        design_prior[[ff]] <- meff_fac
        attr(design_prior[[ff]], "meff_factor") <- ff
        attr(design_prior[[ff]], "meff_levels") <- levs
      }
    }

  } # design_name == "main_effects"

  #____________________________________________________________________________


  # Uniform GSAT ------------------------------------------------------------------------

  # Uniform in GSAT (for SSP)
  if (design_name == "unif_temps") {

    cat("\nPrior for GSAT: uniform over simulation data range\n",
        file = logfile_design, append = TRUE)

    # Create for each SSP
    for (scen in scenario_list) {

      # GSAT means
      if (temp_input == "mean") {

        design_prior_gsat <- matrix(nrow = N_samp, ncol = length(temps_list))
        colnames(design_prior_gsat) <- temps_list_names

        # GET MIN AND MAX OF SIMULATED CLIMATES
        for ( cc in 1:length(temps_list)) {

          # TODO: use sample of real trajectories (as for SVD) instead?
          if (length(temps_list) == 1) {
            min_temps = min(temps[ ice_data$scenario == scen ])
            max_temps = max(temps[ ice_data$scenario == scen ])
          } else {
            min_temps = min(temps[ ice_data$scenario == scen, cc])
            max_temps = max(temps[ ice_data$scenario == scen, cc])
          }

          # Uniform over range of original GCM forcings for that SSP
          design_prior_gsat[,cc] <- runif( N_samp, min = min_temps,
                                           max = max_temps)

          cat(sprintf( "%s %s: [%.2f, %.2f] degC\n", scen, temps_list_names[cc], min_temps, max_temps),
              file = logfile_design, append = TRUE)

        }

      } else { # temp_inputs == SVD

        # Sample from the actual trajectories - should cover most of the range
        pick <- sample( which(ice_data$scenario == scen), N_samp, replace = TRUE)
        design_prior_gsat <- matrix(temps[pick, ], ncol = length(temps_list_names),
                                    dimnames = list(NULL, temps_list_names))

      }

      # Create holder for all ice model input columns, including dummy variables
      design_prior_param <- matrix(nrow = N_samp, ncol = length(ice_all_list))
      colnames(design_prior_param) <- ice_all_list

      # Continuous parameters: sample independently
      for (pp in ice_cont_list) {

        if (i_s == "GIS" && pp == "retreat") {
          # Empirical
          samp <- sample( unlist(retreat_prior), N_samp, replace = TRUE )
        } else {
          # Uniform
          samp <- runif( N_samp, min = as.numeric(prior_range[[pp]][1]),
                         max = as.numeric(prior_range[[pp]][2]) )
        }

        # Store column
        design_prior_param[, pp] <- samp

      } # cont

      # Loop over factors (i.e. not dummy variables, because dept columns)
      for (pp in ice_factor_list) {

        if (is.na(pp)) next

        # Number of dummy variables = number of factor levels - 1 for collinearity
        nd <- length( ice_factor_values[[pp]] ) - 1

        # Sample from [1, 0, ...] for each row (trailing are more zeroes)
        prior_factor <- t(replicate( N_samp, sample( c(1,rep(0,nd)), nd, replace = FALSE )  ))

        # Reconstruct dummy variable column names (factor:level)
        # and check in dummy variable name list
        colnames_dv <- paste(pp, ice_factor_values[[pp]][-1], sep = ":")
        stopifnot( length( setdiff(colnames_dv, ice_dummy_list )) == 0 )

        # Store
        design_prior_param[ , colnames_dv ] <- prior_factor

      }

      # Combine climate and ice model priors
      design_prior[[scen]] <- cbind( design_prior_gsat, design_prior_param )
      colnames(design_prior[[scen]]) <- colnames(ice_design)

    } # scenarios

  } # unif_temps

  # Fixed GSAT ------------------------------------------------------------------------
  # Fixed temperature designs for Bayesian calibration of ice model parameters
  # Called by main.R when predicting

  # Fixed GSAT value (multiple)
  if (design_name == "fixed_temp") {

    cat("\nPrior for GSAT: fixed value(s)\n",
        file = logfile_design, append = TRUE)
    fixed_temp_list <- c("mean_temp", "min_temp", "max_temp")

    # Create for each GSAT fixed value (call scen for consistency)
    for (scen in fixed_temp_list) {

      design_prior_gsat <- matrix(nrow = N_samp, ncol = length(temps_list))
      colnames(design_prior_gsat) <- temps_list_names

      # GSAT means
      if (temp_input == "mean") {

        # GET MIN AND MAX OF SIMULATED CLIMATES
        for (cc in 1:length(temps_list)) {

          tt <- if (length(temps_list) == 1) temps else temps[, cc]
          fixed_temp <- switch(scen, mean_temp = mean(tt), min_temp = min(tt),
                               max_temp  = max(tt))

          # Just use this value (repeats N_samp times)
          design_prior_gsat[, cc] <- fixed_temp

          cat(sprintf("%s %s: %.1f degC\n", scen, temps_list_names[cc], fixed_temp),
              file = logfile_design, append = TRUE)
        }
      } else {

        # GSAT SVD: one real score vector. Rank by PC1 (overall warming)
        # Written by Cursor
        stopifnot(ncol(temps) == length(temps_list_names))
        score_warm <- temps[, 1L]

        # Store PC scores for min, max and mean GSAT trajectories
        i <- switch(scen,
                    mean_temp = which.min(abs(score_warm - mean(score_warm))),
                    min_temp  = which.min(score_warm),
                    max_temp  = which.max(score_warm))
        design_prior_gsat[] <- matrix(temps[i, ], nrow = N_samp,
                                      ncol = ncol(temps), byrow = TRUE)
        cat(sprintf("%s SVD row %s PC scores: %s\n", scen, i,
                    paste(sprintf("%s=%.3f", temps_list_names, temps[i, ]),
                          collapse = ", ")),
            file = logfile_design, append = TRUE)
      }

      # Rest of this is duplicated from unif_temp code, except ensemble design prior

      # Create holder for all ice model input columns, including dummy variables
      design_prior_param <- matrix(nrow = N_samp, ncol = length(ice_all_list))
      colnames(design_prior_param) <- ice_all_list

      # Only sample from ensemble design
      if (prior_choices == "ensemble") {

        # Sample from full ensemble design, with replacement
        ensemble_shuffle <- sample(seq_len(nrow(ice_design)), N_samp, replace = TRUE)
        design_prior_param <- ice_design[ensemble_shuffle, ice_all_list, drop = FALSE]

      } else {

        # Continuous parameters: sample independently
        for (pp in ice_cont_list) {

          if (i_s == "GIS" && pp == "retreat") {
            # Empirical
            samp <- sample( unlist(retreat_prior), N_samp, replace = TRUE )
          } else {
            # Uniform
            samp <- runif( N_samp, min = as.numeric(prior_range[[pp]][1]),
                           max = as.numeric(prior_range[[pp]][2]) )
          }

          # Store column
          design_prior_param[, pp] <- samp

        } # cont

        # Loop over factors (i.e. not dummy variables, because dept columns)
        for (pp in ice_factor_list) {

          if (is.na(pp)) next

          # Number of dummy variables = number of factor levels - 1 for collinearity
          nd <- length( ice_factor_values[[pp]] ) - 1

          # Sample from [1, 0, ...] for each row (trailing are more zeroes)
          prior_factor <- t(replicate( N_samp, sample( c(1,rep(0,nd)), nd, replace = FALSE )  ))

          # Reconstruct dummy variable column names (factor:level)
          # and check in dummy variable name list
          colnames_dv <- paste(pp, ice_factor_values[[pp]][-1], sep = ":")
          stopifnot( length( setdiff(colnames_dv, ice_dummy_list )) == 0 )

          # Store
          design_prior_param[ , colnames_dv ] <- prior_factor

        }

      }

      # Combine climate and ice model priors
      design_prior[[scen]] <- cbind( design_prior_gsat, design_prior_param )
      colnames(design_prior[[scen]]) <- colnames(ice_design)

    } # fixed_temp_list

  } # fixed_temp


  # AR6 prior ------------------------------------------------------------------------


  # COMBINE WITH CLIMATE PRIOR: AR6
  # set up alternative or stopifnot
  if (design_name == "AR6_2LM") {

    cat("\nPrior for GSAT: AR6 two-layer model ensemble\n", file = logfile_design, append = TRUE)

    # Read simple climate model CSV file specified in main.R
    # cat(paste("Reading CSV file of GSAT projections:", climate_data_file, "\n"), file = logfile_design, append = TRUE)
    # climate_prior_all <- read.csv(paste0(inputs_preprocess, "GSAT/", climate_data_file))

    # Read simple climate model netcdf file specified as an arg
    cat(paste("Reading netcdf file of GSAT projections:", climate_data_file, "\n"), file = logfile_design, append = TRUE)

    # Open file and read into data frame
    ncin <- ncdf4::nc_open( climate_data_file )
    climate_prior_all <- as.data.frame(ncdf4::ncvar_get(ncin,paste0(facts_ssp,"/surface_temperature")))

    # Add years as column names
    year <- ncdf4::ncvar_get(ncin,"year")
    colnames(climate_prior_all) <- paste0("y", year)

    # Design for each SSP
    for (scen in scenario_list) {

      # GET CLIMATE PRIOR

      # Get all FaIR 2LM projections for this scenario
      # climate_prior <- climate_prior_all[ climate_prior_all$scenario == scen, ] # only needed when reading CSV
      climate_prior <- climate_prior_all

      if (temp_input == "mean") {

        # Code snippet from Cursor using helper function gsat_anom_row() in calc_temps_functions.R
        design_prior_gsat <- t(apply(climate_prior, 1, gsat_anom_row,
                                     end_years = temps_list,
                                     baseline_end = temps_baseline_end,
                                     n_yrs = N_temp_yrs))
        design_prior_gsat <- matrix(design_prior_gsat, ncol = length(temps_list),
                                    dimnames = list(NULL, paste0("y", temps_list)))
        # Optionally convert to relative timeslices
        if (temp_type == "relative" && length(temps_list) > 1) {
          design_prior_gsat <- gsat_abs_to_relative(design_prior_gsat)
        }

      } else { # or temp_input == SVD

        # Project FaIR trajectories onto basis for scores
        # (as in calc_temps_gcms.R)
        year_cols <- paste0("y", gsat_svd$years)
        stopifnot(all(year_cols %in% colnames(climate_prior)))
        mat <- as.matrix(climate_prior[, year_cols, drop = FALSE])
        storage.mode(mat) <- "numeric"
        design_prior_gsat <- t(apply(mat, 1, gsat_svd_scores,
                                     gsat_svd = gsat_svd, final_year = final_year))
        design_prior_gsat <- matrix(design_prior_gsat, ncol = length(temps_list_names),
                                    dimnames = list(NULL, temps_list_names))
      }

      N_temp <- nrow(design_prior_gsat)

      cat(paste("Got", N_temp, "GSAT samples from file for prior\n"), file = logfile_design, append = TRUE)

      # Dataset check: number of 2LM projections for each SSP
      if (length(temps_list) > 1) stopifnot( dim(design_prior_gsat)[2] == length(temps_list) )

      # COMBINE WITH ICE SHEET MODEL PARAMETER PRIOR __________

      # Get N_temp samples from parameter priors
      # Resamples for each SSP (unlike emulandice v1)

      # Create holder for all ice model input columns, including dummy variables
      design_prior_param <- matrix(nrow = N_temp, ncol = length(ice_all_list))
      colnames(design_prior_param) <- ice_all_list

      # Sample priors from ensemble design (e.g. for testing)
      if (prior_choices == "ensemble") {

        # Sample from full ensemble design, with replacement
        ensemble_shuffle <- sample(seq_len(nrow(ice_design)), N_temp, replace = TRUE)
        design_prior_param <- ice_design[ensemble_shuffle, ice_all_list, drop = FALSE]

      } else {

        # Continuous parameters
        for (pp in ice_cont_list) {

          if (i_s == "GIS" && pp == "retreat") {
            # Empirical
            samp <- sample( unlist(retreat_prior), N_temp, replace = TRUE )
          } else {
            # Uniform
            samp <- runif( N_temp, min = as.numeric(prior_range[[pp]][1]),
                           max = as.numeric(prior_range[[pp]][2]) )
          }

          # Store column
          design_prior_param[, pp] <- samp

        }

        # Loop over factors (i.e. not dummy variables, because dept columns)
        for (pp in ice_factor_list) {

          if (is.na(pp)) next

          # Number of dummy variables = number of factor levels - 1 for collinearity
          nd <- length( ice_factor_values[[pp]] ) - 1

          # Sample from [1, 0, ...] for each row (trailing are more zeroes)
          prior_factor <- t(replicate( N_temp, sample( c(1,rep(0,nd)), nd, replace = FALSE )  ))

          # Reconstruct dummy variable column names (factor:level)
          # and check in dummy variable name list
          colnames_dv <- paste(pp, ice_factor_values[[pp]][-1], sep = ":")
          stopifnot( length( setdiff(colnames_dv, ice_dummy_list )) == 0 )

          # Store
          design_prior_param[ , colnames_dv ] <- prior_factor

        }

      }

      # Merge into one design
      design_prior[[scen]] <- cbind( design_prior_gsat, design_prior_param )
      colnames(design_prior[[scen]]) <- colnames(ice_design)

    } # scenario_list

    # Print out and keep this N_temp value for writing CSV
    cat(paste("Loaded",N_temp,"samples for each scenario\n"), file = logfile_design, append = TRUE)

  } # AR6_2LM design

  # Return design  ------------------------------------------------------------------------

  cat(paste("\nload_design_to_pred: created prior designs for",paste(names(design_prior), collapse = " "),"\n"), file = logfile_design, append = TRUE)

  return(design_prior)

} # end of function


