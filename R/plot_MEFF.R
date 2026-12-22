#' plot_MEFF: plot MEFF figures
#'
#' @description Plot main effects.
#'
#' @export

plot_MEFF <- function() {

  # 2 panels per page, plot dim in inches, text sizes
  par(mfrow = c(1,2), pin = c(2.7,2.7), cex.main = 0.6, cex.axis = 0.7, cex.lab = 0.7)

  # * Main effects ------------------------------------------------------------

  # Loop through years to plot
  for (yy in yy_plot) {

    # SEA LEVEL VS TEMP
    # Mean projections

    # Climate MEFF panel
    # Get GSAT year/timeslice values and axis label from design
    stopifnot("GSAT" %in% names(design_sa))
    x <- attr(design_sa[["GSAT"]], "meff_x")
    xlab <- attr(design_sa[["GSAT"]], "meff_xlab")

    col_darker <- rgb( 1, 0, 0, alpha = 0.4, maxColorValue = 1)
    col_paler <- rgb( 1, 0, 0, alpha = 0.2, maxColorValue = 1)

    # * GSAT ------------------------------------------------------------

    # Y-scale
    yscale <- c(min( unlist(myem[["GSAT"]]$mean[, paste0("y", yy)]
                            - 2.0 * myem[["GSAT"]]$sd[, paste0("y", yy)]) ),
                max( unlist(myem[["GSAT"]]$mean[, paste0("y", yy)]
                            + 2.0 * myem[["GSAT"]]$sd[, paste0("y", yy)]) ) )

    plot(x, myem[["GSAT"]]$mean[, paste0("y", yy)], type = "l", lwd = 1.2,
         main = paste("Main effect: sea level at", yy, "vs GSAT"),
         xlab = xlab,
         ylab = paste("Sea level contribution at", yy, "(cm SLE)"),
         ylim = yscale)

    abline( h = 0 )
    if (i_s == "GLA") {
      abline( h = glacier_cap, col = "darkred", lwd = 0.5, lty = 5)
    }

    polygon(c(x, rev(x)),
            c(myem[["GSAT"]]$mean[, paste0("y", yy)] + myem[["GSAT"]]$sd[, paste0("y", yy)],
              rev(myem[["GSAT"]]$mean[, paste0("y", yy)] - myem[["GSAT"]]$sd[, paste0("y", yy)])),
            border = NA, col = col_darker)
    polygon(c(x, rev(x)),
            c(myem[["GSAT"]]$mean[, paste0("y", yy)] + 2 * myem[["GSAT"]]$sd[, paste0("y", yy)],
              rev(myem[["GSAT"]]$mean[, paste0("y", yy)] - 2 * myem[["GSAT"]]$sd[, paste0("y", yy)])),
            border = NA, col = col_paler)

    leg_x1 <- min(x)
    leg_x2 <- max(x)
    rect( leg_x1, 0.94*sle_lim[[yy]][2], leg_x1 + 0.1*(leg_x2 - leg_x1), 0.9*sle_lim[[yy]][2],
          col = col_darker, border = NA)
    text( leg_x1 + 0.1*(leg_x2 - leg_x1), 0.92*sle_lim[[yy]][2], pos = 4, "Mean +/- 1 s.d.")
    rect( leg_x1, 0.8*sle_lim[[yy]][2], leg_x1 + 0.1*(leg_x2 - leg_x1), 0.75*sle_lim[[yy]][2],
          col = col_paler, border = NA)
    text( leg_x1 + 0.1*(leg_x2 - leg_x1), 0.78*sle_lim[[yy]][2], pos = 4, "Mean +/- 2 s.d.")



    # * Ice inputs: continuous ------------------------------------------------------------

    # SEA LEVEL VS ICE MODEL PARAMETERS

    col_list <- hcl.colors(length(ice_cont_list), palette = "Dark 3")

    for (pp in ice_cont_list) {

      col_rgb <- col2rgb( col_list[ which(ice_all_list == pp, arr.ind = TRUE)] )
      col_darker <- rgb(col_rgb[1L], col_rgb[2L], col_rgb[3L], alpha = 0.4 * 255, maxColorValue = 255)
      col_paler <- rgb(col_rgb[1L], col_rgb[2L], col_rgb[3L], alpha = 0.2 * 255, maxColorValue = 255)

      # Y-scale
      yscale <- c(min( unlist(myem[[pp]]$mean[ , paste0("y", yy) ]
                              - 2.0 * myem[[pp]]$sd[ , paste0("y", yy) ] ) ),
                  max( unlist(myem[[pp]]$mean[ , paste0("y", yy) ]
                              + 2.0 * myem[[pp]]$sd[ , paste0("y", yy) ] ) ) )

      plot( design_sa[[pp]][,pp],
            myem[[pp]]$mean[,paste0("y",yy)],
            type = "l", lwd = 1.2,
            main = paste("Main effect: sea level at",yy,"vs", pp),
            ylab = paste("Sea level contribution at",yy,"(cm SLE)"),
            xlab = pp, ylim = yscale )
      abline( h = 0 )
      if (i_s == "GLA") {
        abline( h = glacier_cap, col = "darkred", lwd = 0.5, lty = 5)
      }

      polygon( c( design_sa[[pp]][,pp],
                  rev( design_sa[[pp]][,pp] ) ),
               c( myem[[pp]]$mean[ , paste0("y", yy) ] + myem[[pp]]$sd[ , paste0("y", yy) ],
                  rev( myem[[pp]]$mean[ , paste0("y", yy) ] - myem[[pp]]$sd[ , paste0("y", yy) ] ) ),
               border = NA,
               col = col_darker )
      polygon( c( design_sa[[pp]][,pp],
                  rev( design_sa[[pp]][,pp]) ),
               c( myem[[pp]]$mean[ , paste0("y", yy) ] + 2 * myem[[pp]]$sd[ , paste0("y", yy) ],
                  rev( myem[[pp]]$mean[ , paste0("y", yy) ] - 2 * myem[[pp]]$sd[ , paste0("y", yy) ] ) ),
               border = NA,
               col = col_paler )

      leg_x1 <- min(design_sa[[pp]][,pp])
      leg_x2 <- max(design_sa[[pp]][,pp])
      rect( leg_x1, 0.94*sle_lim[[yy]][2], leg_x1 + 0.1*(leg_x2 - leg_x1), 0.9*sle_lim[[yy]][2],
            col = col_darker, border = NA)
      text( leg_x1 + 0.1*(leg_x2 - leg_x1), 0.92*sle_lim[[yy]][2], pos = 4, "Mean +/- 1 s.d.")
      rect( leg_x1, 0.8*sle_lim[[yy]][2], leg_x1 + 0.1*(leg_x2 - leg_x1), 0.75*sle_lim[[yy]][2],
            col = col_paler, border = NA)
      text( leg_x1 + 0.1*(leg_x2 - leg_x1), 0.78*sle_lim[[yy]][2], pos = 4, "Mean +/- 2 s.d.")

    } # param list


    # * Ice inputs: factors ------------------------------------------------------------

    # SA design design_sa[[pp]] has one row per level (incl. reference),
    # with attributes meff_factor / meff_levels
    # Plot level i from row i of myem[[ff]]

    # Skip to next year plot if no factors
    if (length(ice_factor_list) == 1 && is.na(ice_factor_list)) next

    col_list <- hcl.colors(length(ice_factor_list), palette = "Dark 3")

    # Loop through factors
    for (pp in ice_factor_list) {

      if (is.na(pp)) next

      levs <- attr(design_sa[[pp]], "meff_levels")
      nlev <- length(levs)

      # Y-scale
      yscale <- c(min( unlist(myem[[pp]]$mean[, paste0("y", yy) ]
                              - 2.0 * myem[[pp]]$sd[, paste0("y", yy)] ) ),
                  max( unlist(myem[[pp]]$mean[, paste0("y", yy) ]
                              + 2.0 * myem[[pp]]$sd[, paste0("y", yy)] ) ) )

      plot(1:3, 1:3, type = "n", xaxt = "n",
           main = paste("Main effect: sea level at", yy, "vs", pp),
           ylab = paste("Sea level contribution at", yy, "(cm SLE)"),
           xlab = pp, xlim = c(0, nlev + 1), ylim = yscale, xaxs = "i")
      axis(side = 1, at = seq_len(nlev), labels = levs, cex.axis = 0.6, las = 3)
      abline(h = 0)

      col_rgb <- col2rgb(col_list[which(ice_factor_list == pp)])
      col_darker <- rgb(col_rgb[1L], col_rgb[2L], col_rgb[3L],
                        alpha = 0.4 * 255, maxColorValue = 255)
      ycol <- paste0("y", yy)

      for (ll in seq_len(nlev)) {

          # Row ll of myem[[pp]]: this factor level, climate+other ice nominal
          mu <- myem[[pp]]$mean[ll, ycol]
          sig <- myem[[pp]]$sd[ll, ycol]

        arrows(ll, mu - 2 * sig, ll, mu + 2 * sig,
               lwd = 1.2, angle = 90, length = 0.05, code = 3, col = col_darker)
        rect(ll - 0.1, mu - sig, ll + 0.1, mu + sig,
             col = "white", border = col_darker)
        lines(ll + 0.1 * c(-1, 1), rep(mu, 2), col = col_darker)
      }
    } # factor list

  } # Year loop

}
