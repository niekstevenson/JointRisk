rm(list = ls())

library(showtext)          # modern, Ghostscript-free
showtext_opts(dpi = 200, text_rendering = "auto")

font_add("Agathodaimon", "/Library/Fonts/AGATHODA.TTF")  # alias  path/to/font
showtext_auto()
################################ 0. HYPER-PARAMETERS #####################
N <- 15
col_scheme <- viridisLite::viridis(N)[-c(1,N)]
# pick two distinct viridis colours

hyper <- list(
  # Canvas
  canvas_xlim   = c(-0.025, 1.025),
  canvas_ylim   = c(.25, .65),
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
  cross_half    = 0.8,          # 20 % bigger than before
  cross_col     = "white",
  cross_lwd     = 1.2,

  # Stimulus icons
  icon_left     = "D",      # ☸
  icon_right    = "N",      # ⊘
  icon_size     = 16,
  icon_colour   = "white",

  # Square feedback highlight
  hl_box_center = c(3, 4.5),     # (x , y) centre
  hl_box_side   = 4.75,             # side length
  hl_border_col = "white",
  hl_border_lwd = 1,

  # Two-line labels
  label_size    = 16,            # <- text size knob
  label_lineh   = 1,
  label_font    = "sans",
  label_fontface= "plain",
  label_vshift  = -.05,          # <- vertical gap knob

  # Feedback text ---------------------------------------------------------
  feedback_pts      = c("+80 pts", "+20 pts"),   # left, right  (any text)
  feedback_txt_size = 6,                          # size for the points text
  col_L = col_scheme[1],
  col_R = col_scheme[length(col_scheme)]
)

############################### 1. PHASE META-DATA #######################
phases <- data.frame(
  name     = c("Fixation", "Stimulus", "Fixation", "Feedback"),
  duration = c("0.5-2 s",    "2 s",      "0.5-2 s",    "1 s"),
  stringsAsFactors = FALSE
)
phases$y_off <- seq(hyper$base_y,
                    hyper$base_y + hyper$y_drift * (nrow(phases) - 1),
                    by = hyper$y_drift)

############################### 2. PANEL FACTORIES #######################
library(ggplot2)
library(cowplot)

make_screen <- function(add_cross = TRUE,
                        add_icons = FALSE,
                        square_box = FALSE) {

  g <- ggplot() +
    geom_rect(aes(xmin = 0, xmax = 16, ymin = 0, ymax = 9),
              fill     = hyper$screen_fill,
              colour   = hyper$screen_border,
              linewidth = hyper$screen_lwd)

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

  if (add_icons) {

    g <- g +
      annotate("text", x =  3, y = 4.5,                  # left icon
               label  = hyper$icon_left,
               family = "Agathodaimon",    # <-- here
               size   = hyper$icon_size,
               colour = hyper$col_L) +
      annotate("text", x = 13, y = 4.5,                  # right icon
               label  = hyper$icon_right,
               family = "Agathodaimon",    # <-- here
               size   = hyper$icon_size,
               colour = hyper$col_R)

    # add feedback text only in the panel that has the square box
    if (square_box) {
      g <- g +
        annotate("text", x =  3, y = 1,
                 label  = hyper$feedback_pts[1],
                 size   = hyper$feedback_txt_size,
                 colour = hyper$icon_colour, hjust = 0.5)
    }
  }

  if (square_box) {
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

panel_list <- list(
  make_screen(add_cross = TRUE , add_icons = FALSE),          # Fix-1
  make_screen(add_cross = TRUE , add_icons = TRUE ),          # Stimulus
  make_screen(add_cross = TRUE , add_icons = FALSE),          # Fix-2
  make_screen(add_cross = TRUE , add_icons = TRUE ,
              square_box = TRUE)                             # Feedback
)

############################### 3. COMPOSE ###############################
g <- ggdraw(xlim = hyper$canvas_xlim,
            ylim = hyper$canvas_ylim,
            clip = hyper$clip_global)

for (i in seq_along(panel_list)) {

  x_left <- (i - 1) * hyper$x_gap
  y_base <- phases$y_off[i]

  g <- g + draw_plot(panel_list[[i]],
                     x = x_left,
                     y = y_base,
                     width  = hyper$panel_width,
                     height = hyper$panel_height)

  g <- g + draw_label(paste0(phases$name[i], "\n", phases$duration[i]),
                      x = x_left + hyper$panel_width/2,
                      y = y_base + hyper$panel_height + hyper$label_vshift,
                      size      = hyper$label_size,
                      lineheight= hyper$label_lineh,
                      fontface  = hyper$label_fontface,
                      fontfamily    = hyper$label_font,
                      hjust = 0.5, vjust = 0)
}

print(g)                       # live preview
ggsave("../../Paper/figs/symbols_design.pdf", g, width = 9, height = 3, limitsize = FALSE)

cairo_pdf("../../Paper/figs/symbols_design.pdf", g, width = 9, height = 3)
print(g)
dev.off()

