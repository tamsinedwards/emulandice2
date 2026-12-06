#______________________________________________________________________________
# GSAT calculations from FaIR projections used for SVD: basis and projection
#
# TODO: delete if removing SVD branch; use GSAT medians CSV in extdata if keeping
#
# Original draft by Cursor; incorporates some suggestions from Jonty Rougier
#
# gsat_svd_basis: calculates basis from FaIR median projections of CMIP6+7 scenarios
#
# gsat_svd_scores: called by calc_temps_gcms.R to project GCMs and by
#                  load_design_to_pred.R to project FaIR trajectories
#                  onto basis from gsat_svd_basis
#
# GSAT basis is calculated from FaIR medians relative to baseline.
# One row per scenario to final_year (set max of 2300).
# Same decomposition is used for every ice source, but refit for different final year.
#
# Input files (in ~/PROTECT/gsat/):
# CMIP6: AR6 Chapter 7 FaIR projections
#       twolayer_SSPs.h5
# CMIP7: indicative FaIR v2.2 (van Vuuren et al. 2026)
#        chrisroadmap-cmip7-scenariomip-ab9b226/data/fair-outputs/fair_run.nc
#
# PC1 is flipped so Vt[1, last year] is positive. make_emu() does
# not flip. The flip is so the warming score is positive for a rising curve.
#
# Default r = 3
#
#______________________________________________________________________________

gsat_svd_basis <- function(r = 3L, align_start, align_end, final_year = 2300L) {

  log_con <- if (exists("logfile_build", inherits = TRUE)) logfile_build else ""

  align_start <- as.integer(align_start)
  align_end <- as.integer(align_end)
  stopifnot(length(align_start) == 1L, length(align_end) == 1L, align_start < align_end)

  final_year <- as.integer(final_year)
  stopifnot(final_year >= align_end, final_year <= 2300L)
  align_years <- align_start:align_end
  svd_years <- align_start:final_year

  # GSAT forcing files: CMIP6 and CMIP7
  # TODO: if keeping SVD path, use FaIR medians CSV in inst/extdata instead
  fair6_file <- path.expand("~/PROTECT/gsat/twolayer_SSPs.h5")
  fair7_file <- path.expand("~/PROTECT/gsat/fair_run.nc")
  stopifnot(file.exists(fair6_file), file.exists(fair7_file))

  # CMIP6 and CMIP7 scenarios to use (excludes rarer SSPs)
  cmip6_scen <- c("ssp119", "ssp126", "ssp245", "ssp370", "ssp534-over", "ssp585")
  order7 <- c("VL", "LN", "L", "ML", "M", "HL", "H")

  r <- as.integer(r)
  stopifnot(r >= min_PCs)

  # Annual median relative to baseline mean
  # mat is members x years
  median_anom <- function(mat, years) {
    stopifnot(ncol(mat) == length(years))
    med <- apply(mat, 2, median, na.rm = TRUE)
    names(med) <- years
    med - mean(med[as.character(align_years)])
  }

  #___________________________________________________________________________
  # Open GSAT files

  nc6 <- ncdf4::nc_open(fair6_file)
  year6 <- ncdf4::ncvar_get(nc6, "year")
  rows6 <- lapply(cmip6_scen, function(s) {
    x <- ncdf4::ncvar_get(nc6, paste0(s, "/surface_temperature"))
    # ncdf4 reverses netCDF dimension order
    if (ncol(x) != length(year6)) x <- t(x)
    median_anom(x, year6)
  })
  ncdf4::nc_close(nc6)
  names(rows6) <- paste0("CMIP6 ", cmip6_scen)

  nc7 <- ncdf4::nc_open(fair7_file)
  # File order is (timebounds, scenario, config). ncdf4 returns
  # config x scenario x timebounds.
  temp7 <- ncdf4::ncvar_get(nc7, "temperature")
  scen7 <- ncdf4::ncvar_get(nc7, "scenario")
  year7 <- nc7$dim$timebounds$vals
  ncdf4::nc_close(nc7)
  stopifnot(length(year7) == dim(temp7)[3])

  stopifnot(all(order7 %in% scen7))
  rows7 <- lapply(order7, function(s) {
    slab <- temp7[, match(s, scen7), , drop = TRUE]
    median_anom(slab, year7)
  })
  names(rows7) <- paste0("CMIP7 ", order7)

  aligned <- do.call(rbind, lapply(c(rows6, rows7), function(v) {
    stopifnot(all(as.character(svd_years) %in% names(v)))
    v[as.character(svd_years)]
  }))
  colnames(aligned) <- as.character(svd_years)
  stopifnot(!anyNA(aligned), nrow(aligned) == 13L)

  #___________________________________________________________________________
  # SVD of median trajectories

  responseF <- aligned
  n_times <- ncol(responseF)
  stopifnot(r < n_times)

  cc <- colMeans(responseF)
  decomp <- svd(sweep(responseF, 2L, cc, "-"))
  dd2 <- decomp$d^2
  scree <- cumsum(dd2) / sum(dd2)

  U <- decomp$u[, 1L:r, drop = FALSE]
  v <- decomp$v[, 1L:r, drop = FALSE]
  d <- decomp$d[1L:r]
  Vt <- (decomp$d * t(decomp$v))[1L:r, , drop = FALSE]

  # Flip PC1 using last basis year so that positive score for overall warming
  if (Vt[1L, n_times] < 0) {
    U[, 1L] <- -U[, 1L]
    v[, 1L] <- -v[, 1L]
    Vt[1L, ] <- -Vt[1L, ]
  }
  stopifnot(Vt[1L, n_times] > 0)

  rownames(U) <- rownames(responseF)
  colnames(U) <- paste0("PC", seq_len(r))
  rownames(v) <- colnames(responseF)
  colnames(v) <- colnames(U)
  rownames(Vt) <- colnames(U)
  colnames(Vt) <- colnames(responseF)
  names(cc) <- colnames(responseF)
  names(d) <- colnames(U)

  # Check: score the basis medians - should recover U exactly
  X <- sweep(responseF, 2L, cc, "-")
  U_check <- sweep(X %*% v, 2L, d, "/")
  stopifnot(all.equal(U, U_check, check.attributes = FALSE))

  # Same reconstruction as in make_emu(): U %*% Vt, then add the column means.
  fit <- sweep(U %*% Vt, 2L, cc, "+")
  err <- responseF - fit
  cat(sprintf("GSAT SVD %d-PC reconstruction: RMS %.3f degC, max abs %.3f degC\n",
              r, sqrt(mean(err^2)), max(abs(err))),
      file = log_con, append = TRUE)

  #___________________________________________________________________________
  # Output details

  cat("_____________________________________\n", file = log_con, append = TRUE)
  cat("gsat_svd_basis: SVD of FaIR medians\n", file = log_con, append = TRUE)
  cat(sprintf("GSAT SVD r = %i, scree = %.3f%%\n", r, 100 * scree[r]),
      file = log_con, append = TRUE)
  cat(paste("GSAT SVD baseline:",min(align_years),"-",max(align_years),"\n"), file = log_con, append = TRUE)
  cat(paste0("GSAT SVD years:", min(svd_years),"to",max(svd_years),"\n"), file = log_con, append = TRUE)
  cat(paste("GSAT SVD scenarios:", paste(rownames(responseF), collapse = ", "), "\n"),
      file = log_con, append = TRUE)
  for (j in seq_len(min(6L, length(scree)))) {
    cat(sprintf("  PC%d  %6.2f%%  cumulative %6.2f%%\n",
                j, 100 * (scree[j] - if (j == 1L) 0 else scree[j - 1L]),
                100 * scree[j]),
        file = log_con, append = TRUE)
  }


  #___________________________________________________________________________
  # Write pdf of SVD

  if (exists("plot_level", inherits = TRUE) && plot_level >= 3 &&
      exists("plotdir", inherits = TRUE) && exists("out_name", inherits = TRUE)) {
    pdf(file = paste0(plotdir, out_name, "_SVD_GSAT.pdf"), width = 9, height = 5)
    plot(seq_along(scree), scree, type = "b",
         xlab = "Rank", ylab = "Total variance explained", pch = 20)
    abline(h = 1)
    for (j in 1L:r) {
      plot(svd_years, Vt[j, ], type = "l",
           xlab = "Time", ylab = paste("Singular value * right singular vector", j))
    }
    dev.off()
  }


  #___________________________________________________________________________
  # Save list for use in emulator build

  list( align_years = align_years,
    years = svd_years,
    scenarios = rownames(responseF),
    medians = responseF,
    cc = cc,
    U = U,
    d = d,
    v = v,
    Vt = Vt,
    scree = scree,
    fair6_file = fair6_file,
    fair7_file = fair7_file )
}

# Number of PCs: keep at least 3
min_PCs <- 3

# Project one annual series onto the saved components
# x: named numeric vector, names e.g. y1951, y1952, ...
# Scores are in same units as gsat_svd$U. For the full timeseries
# vector that is (anomaly - cc) %*% v / d, and U %*% Vt rebuilds the
# centred medians.
gsat_svd_scores <- function(x, gsat_svd, final_year = 2300L) {

  stopifnot(is.list(gsat_svd))

  # Number of PCs
  k <- ncol(gsat_svd$U)
  stopifnot(k >= min_PCs)

  # Years of GSAT
  yrs <- gsat_svd$years
  stopifnot(length(yrs) > k,
            yrs[1] == min(gsat_svd$align_years),
            max(yrs) >= max(gsat_svd$align_years))

  yy_list <- paste0("y", yrs)
  v <- as.numeric(unlist(x[yy_list]))

  # Return if incomplete series: cannot score
  if (length(v) != length(yy_list) || anyNA(v)) return(rep(NA_real_, k ))
  names(v) <- yy_list

  anom <- v[paste0("y", yrs)] - mean(v[paste0("y", gsat_svd$align_years)])
  ac <- anom - gsat_svd$cc[as.character(yrs)]
  V <- gsat_svd$v[as.character(yrs), , drop = FALSE]
  as.numeric(ac %*% V) / gsat_svd$d

}
