rm(list = ls())
############################################################################
##  0.  SET-UP & HYPER-PARAMETERS                                         ##
############################################################################
library(ggplot2)
library(cowplot)
library(viridisLite)
library(showtext)

# Optional: make the custom font available to PDF devices -----------------
# install.packages("showtext")         # once per machine
showtext_opts(dpi = 200)                       # better hinting

# Viridis palette (skip first & last slot for nicer contrast)
col_scheme <- viridis(15)[-c(1, 15)]

hyper <- list(
  # Canvas
  canvas_xlim   = c(-0.025, 1.025),
  canvas_ylim   = c( .25 ,  .65 ),
  clip_global   = "off",

  # Panel geometry
  panel_width   = 0.27,
  panel_height  = 0.32,
  x_gap         = 0.23,
  base_y        = 0.29,
  y_drift       = -0.02,

  # Screen look
  screen_fill   = "grey45",
  screen_border = "white",
  screen_lwd    = 0.6,

  # Fixation cross
  cross_half    = 0.80,
  cross_col     = "white",
  cross_lwd     = 1.2,

  # Grid colours ----------------------------------------------------------
  col_L = col_scheme[1],
  col_R = col_scheme[length(col_scheme)],

  # Square feedback highlight
  hl_box_center = c( 3, 4.5),
  hl_box_side   = 4.75,
  hl_border_col = "white",
  hl_border_lwd = 1,

  # Two-line labels
  label_size    = 12,
  label_lineh   = 1,
  label_font    = "sans",
  label_face    = "plain",
  label_vshift  = 0.05,

  # Feedback text (points) ------------------------------------------------
  feedback_pts      = c("+0 pts", "+20 pts"),
  feedback_txt_size = 6
)

############################################################################
##  1.  PHASE META-DATA                                                   ##
############################################################################
phases <- data.frame(
  name     = c("Fixation", "Stimulus", "Fixation", "Feedback"),
  duration = c("0.5–2 s",  "2 s",      "0.5–2 s",  "1 s"),
  stringsAsFactors = FALSE
)
phases$y_off <- seq(hyper$base_y,
                    hyper$base_y + hyper$y_drift * (nrow(phases) - 1),
                    by = hyper$y_drift)

############################################################################
##  2.  GRID HELPERS                                                      ##
############################################################################
# full 16-cell outline (white strokes, transparent fill)
grid_outline_df <- function(cx, cy, side = 4) {
  expand.grid(i = 0:3, j = 0:3,
              KEEP.OUT.ATTRS = FALSE, stringsAsFactors = FALSE) |>
    transform(xmin = cx - side/2 +  i    * side/4,
              xmax = cx - side/2 + (i+1) * side/4,
              ymin = cy - side/2 + (3-j) * side/4,
              ymax = cy - side/2 + (4-j) * side/4)
}

# one coloured cell (choose 1–16), returns a 1-row data frame
grid_fill_df  <- function(cx, cy, side = 4, cell = 1) {
  i  <- (cell - 1) %% 4
  j  <- 3 - (cell - 1) %/% 4
  data.frame(xmin = cx - side/2 +  i    * side/4,
             xmax = cx - side/2 + (i+1) * side/4,
             ymin = cy - side/2 +  j    * side/4,
             ymax = cy - side/2 + (j+1) * side/4)
}

############################################################################
##  3.  PANEL FACTORY                                                     ##
############################################################################
make_screen <- function(add_cross  = TRUE,
                        add_grids  = FALSE,
                        feedback   = FALSE) {

  g <- ggplot() +
    geom_rect(aes(xmin = 0, xmax = 16, ymin = 0, ymax = 9),
              fill     = hyper$screen_fill,
              colour   = hyper$screen_border,
              linewidth = hyper$screen_lwd)

  ## fixation cross -------------------------------------------------------
  if (add_cross) {
    g <- g +
      annotate("segment",
               x = 8, xend = 8,
               y = 4.5 - hyper$cross_half,
               yend = 4.5 + hyper$cross_half,
               colour = hyper$cross_col,
               linewidth = hyper$cross_lwd) +
      annotate("segment",
               x = 8 - hyper$cross_half, xend = 8 + hyper$cross_half,
               y = 4.5, yend = 4.5,
               colour = hyper$cross_col,
               linewidth = hyper$cross_lwd)
  }

  ## 4×4 grids ------------------------------------------------------------
  if (add_grids) {
    # LEFT grid (centre 3,4.5) – colour cell 6
    g <- g +
      geom_rect(data = grid_outline_df( 3, 4.5),
                aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax),
                fill = NA, colour = hyper$col_L, linewidth = 0.5) +
      geom_rect(data = grid_fill_df( 3, 4.5, cell = 6),
                aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax),
                fill = hyper$col_L, colour = NA)

    # RIGHT grid (centre 13,4.5) – colour cell 11
    g <- g +
      geom_rect(data = grid_outline_df(13, 4.5),
                aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax),
                fill = NA, colour = hyper$col_R, linewidth = 0.5) +
      geom_rect(data = grid_fill_df(13, 4.5, cell = 11),
                aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax),
                fill = hyper$col_R, colour = NA)
  }

  ## feedback points text -------------------------------------------------
  if (feedback) {
    g <- g +
      annotate("text", x =  3, y = 1,
               label  = hyper$feedback_pts[1],
               fontfamily = hyper$label_font,
               size   = hyper$feedback_txt_size,
               colour = "white", hjust = 0.5)
  }

  ## square highlight (feedback) -----------------------------------------
  if (feedback) {
    cx <- hyper$hl_box_center[1]; cy <- hyper$hl_box_center[2]
    s  <- hyper$hl_box_side / 2
    g <- g +
      annotate("rect",
               xmin = cx - s, xmax = cx + s,
               ymin = cy - s, ymax = cy + s,
               colour    = hyper$hl_border_col,
               fill      = NA,
               linewidth = hyper$hl_border_lwd)
  }

  g +
    coord_fixed(expand = FALSE, clip = "off") +
    theme_void()
}

############################################################################
##  4.  BUILD PANELS                                                      ##
############################################################################
panel_list <- list(
  make_screen(add_cross = TRUE , add_grids = FALSE),        # Fix-1
  make_screen(add_cross = TRUE , add_grids = TRUE ),        # Stimulus
  make_screen(add_cross = TRUE , add_grids = FALSE),        # Fix-2
  make_screen(add_cross = TRUE , add_grids = TRUE ,
              feedback  = TRUE)                             # Feedback
)

############################################################################
##  5.  COMPOSE TIMELINE                                                  ##
############################################################################
g <- ggdraw(xlim = hyper$canvas_xlim,
            ylim = hyper$canvas_ylim,
            clip = hyper$clip_global)

for (i in seq_along(panel_list)) {

  x_left <- (i - 1) * hyper$x_gap
  y_base <- phases$y_off[i]

  g <- g + draw_plot(panel_list[[i]],
                     x      = x_left,
                     y      = y_base,
                     width  = hyper$panel_width,
                     height = hyper$panel_height)

  g <- g + draw_label(paste0(phases$name[i], "\n", phases$duration[i]),
                      x = x_left + hyper$panel_width / 2,
                      y = y_base + hyper$panel_height + hyper$label_vshift,
                      size      = hyper$label_size,
                      lineheight= hyper$label_lineh,
                      fontface  = hyper$label_face,
                      fontfamily    = hyper$label_font,
                      hjust = 0.5, vjust = 0)
}

print(g)

## ——— SAVE (Cairo or ragg to embed Agathodaimon) ————————————————
ggsave("../../Paper/figs/grids_design.pdf", g, width = 9, height = 3, limitsize = FALSE)

