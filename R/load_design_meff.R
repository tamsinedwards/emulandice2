#____________________________________________________________________________
# MEFF design helper functions
#
# meff_fill_rows(): return matrix of values, either
# - all initialised with nominals (for ice input MEFFs)
# - GSAT design and ice input nominals (for GSAT MEFF)
#
# meff_climate(): returns MEFF design for GSAT
#
# First draft by Cursor
#____________________________________________________________________________

# Initialise MEFF design
# either with all nominal values, or GSAT MEFF + ice input nominals
# - returns matrix with ice_design columns
# - args are GSAT, continuous and factor ice input values
meff_fill_rows <- function(C, ice_cont, dummies) {

  n <- nrow(C)
  mat <- matrix(NA_real_, nrow = n, ncol = length(colnames(ice_design)),
                dimnames = list(NULL, colnames(ice_design)))

  # Fill GSAT columns
  mat[, temps_list_names] <- C

  # Fill ice model input columns with nominals
  for (pp in names(ice_cont)) mat[, pp] <- ice_cont[[pp]]
  if (length(dummies)) {
    for (nm in names(dummies)) mat[, nm] <- dummies[[nm]]
  }
  mat
}

# Climate MEFF: uses medians of FaIR climate trajectories, ordered by final GSAT
# - absolute temps or SVD scores, depending on temp_input branch
meff_climate <- function(C_train = NULL) {

  # GSAT SVD: uses previously calculated SVD scores from FaIR scenario medians
  if (temp_input == "svd") {

    # Get SVD scores (calc_temps_svd.R)
    stopifnot(exists("gsat_svd", inherits = TRUE))
    C_path <- gsat_svd$U
    colnames(C_path) <- temps_list_names

    stopifnot(nrow(C_path) == nrow(gsat_svd$medians),
              ncol(C_path) == length(temps_list_names))

    end_col <- as.character(max(gsat_svd$years))
    stopifnot(end_col %in% colnames(gsat_svd$medians))

    # Get final year GSAT for ordering
    T_end <- as.numeric(gsat_svd$medians[, end_col])

  }

  # GSAT means: uses FaIR scenario medians directly (C_train)
  if (temp_input == "mean") {

    # Put GSAT trajectories into matrix
    stopifnot(!is.null(C_train), nrow(C_train) > 0L)
    C_path <- as.matrix(C_train)
    if (is.null(colnames(C_path))) colnames(C_path) <- temps_list_names

    # Get final GSAT timeslice for ordering
    T_end <- as.numeric(C_path[, ncol(C_path)])

    # Drop any duplicate GSAT timeslices
    key <- apply(C_path, 1L, paste, collapse = "\r")
    keep <- !duplicated(key)
    C_path <- C_path[keep, , drop = FALSE]
    T_end <- T_end[keep]

  }

  # Both branches: order by final GSAT (timeslice or year),
  # and keep these GSAT values for plot

  # Order by final GSAT
  T_order <- order(T_end)

  # Return GSAT design and final GSATs
  return(list( C = C_path[ T_order, , drop = FALSE],
               x = T_end[ T_order ] ))

}


