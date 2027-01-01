#' plot_ensemble_box: compare percentiles of ensemble and its emulation.
#'
#' @description Box plots by scenario for the simulations, and for emulator mean
#' and final (sampled uncertainty) predictions of the same ensemble design.
#' Scenarios include equivalent RCPs.
#'
#' @param years Year(s) to plot: one page each
#'
#' @export

plot_ensemble_box <- function(years) {

  # Box width
  ww <- 0.1

  # Rows must match: one prediction per simulation
  stopifnot( nrow(myem_ens$mean) == nrow(ice_data), nrow(proj_ens) == nrow(ice_data) )

  # Box plot: 50, 17-83, 5-95
  q_list <- c( 0.05, 0.17, 0.50, 0.83, 0.95 )

  for (yy in years) {

    yind <- paste0("y", yy)

    # Panel per scenario (setting this again starts a new page)
    par( mfrow = c( ceiling(length(scenario_list) / 3), min(3, length(scenario_list)) ),
         mar = c(3, 4, 3, 1), mgp = c(2.2, 0.7, 0) )

    for (scen in scenario_list) {

      # Get simulations for this scenario and equivalent RCPs
      ii <- which( ice_data$scenario %in% scen_match(scen) )
      if (length(ii) == 0) next

      # Simulations, emulator mean and final (sample)
      to_plot <- list( ice_data[ ii, yind ], myem_ens$mean[ ii, yind ], proj_ens[ ii, yind ] )

      plot( 1:3, 1:3, type = "n", xlim = c(0.5, 3.5), ylim = range(unlist(to_plot)),
            xaxt = "n", xlab = "", ylab = paste("Sea level contribution from",cal_start,"-",yy,"(cm SLE)"),
            main = paste0( ice_name, " ", reg, " ", yy, ": ", scen_name[[scen]], " (N = ", length(ii), ")"),
            cex.main = 0.9 )
      axis( side = 1, at = 1:3, labels = c("Simulated", "Emu mean", "Emu final") )
      abline( h = 0, lwd = 0.2, col = "darkgrey" )

      # Index on x axis
      for (xx in 1:3) {

        # All values, beside box
        points( rep(xx - 0.33, length(ii)), to_plot[[xx]], pch = 16, cex = 0.5,
                col = AR6_rgb_light[[scen]] )

        # Percentiles
        qq <- quantile( to_plot[[xx]], q_list )

        # 5-95%
        arrows( xx, qq[1], xx, qq[5], col = AR6_rgb[[scen]],
                lwd = 1.5, code = 3, length = 0.08, angle = 90)

        # 17-83%
        rect( xx - ww, qq[2], xx + ww, qq[4], col = "white", border = NA )
        rect( xx - ww, qq[2], xx + ww, qq[4], col = AR6_rgb_med[[scen]], border = AR6_rgb[[scen]] )

        # Median
        segments( xx - ww, qq[3], xx + ww, qq[3], lwd = 2, col = "black" )

      }

    } # scenario_list
  } # years

}
