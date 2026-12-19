## Purpose: draw the theory tree of the omission effect (the paper's figure).
## Input:   none.
## Output:  output/figures/omission_effect_theory_paper.png  (with the argument "paper")
##          output/figures/omission_effect_theory.png        (without it; working-note wording)
## Run:     Rscript --vanilla script/omission_effect/03_theory_figure.R paper   (from the project root)
## Packages: grid, here, ragg.

library(grid)
# Without an argument the figure of the working note is drawn ("inferred party",
# omission_effect_theory.png). With "paper" the left group reads "imagined party",
# as in the journal draft, and the file is omission_effect_theory_paper.png.
here::i_am("script/omission_effect/03_theory_figure.R")
args <- commandArgs(trailingOnly = TRUE)
paper <- length(args) >= 1 && args[1] == "paper"
stopifnot(length(args) == 0 || paper)
out <- here::here("output", "figures",
                  if (paper) "omission_effect_theory_paper.png" else "omission_effect_theory.png")
dir.create(dirname(out), recursive = TRUE, showWarnings = FALSE)
left_group <- if (paper) "Effects of the\nimagined party" else "Effects of the\ninferred party"

W <- 3000; H <- 1475   # canvas in pixels (300 dpi)
ragg::agg_png(out, width = W, height = H, res = 300, background = "white")
pushViewport(viewport())

fam   <- "Helvetica"
slate <- "#475569"
nat   <- function(v) unit(v / W, "npc")   # pixels -> npc (x and widths)
naty  <- function(v) unit(v / H, "npc")   # pixels -> npc (y and heights)
Y     <- function(ytop) H - ytop          # convert y-down pixel to native y

# Box described by centre x, top y, width, height (pixels, y down)
box <- function(cx, top, w, h, label, fill, border, col, face, fs) {
  grid.roundrect(nat(cx), naty(Y(top + h / 2)), nat(w), naty(h),
                 r = unit(34 * 72 / 300, "points"),
                 gp = gpar(fill = fill, col = border, lwd = 2))
  grid.text(label, nat(cx), naty(Y(top + h / 2)),
            gp = gpar(fontfamily = fam, fontface = face, fontsize = fs, col = col, lineheight = 0.9))
}

# Elbow connector with rounded corners: parent bottom -> child tops
connect <- function(px_, y0, kids_x, y1, ybar, r = 40, ah = 38) {
  for (kx in kids_x) {
    ytip <- y1
    if (abs(kx - px_) < 1) {
      xs <- c(px_, kx); ys <- c(y0, ytip)
    } else {
      s <- sign(kx - px_)
      t <- seq(0, pi / 2, length.out = 12)
      # corner 1: from (px_, ybar - r) curving to (px_ + s*r, ybar)
      k1x <- px_ + s * r * (1 - cos(t)); k1y <- (ybar - r) + r * sin(t)
      # corner 2: from (kx - s*r, ybar) curving to (kx, ybar + r)
      k2x <- (kx - s * r) + s * r * sin(t); k2y <- ybar + r * (1 - cos(t))
      xs <- c(px_, k1x, k2x, kx); ys <- c(y0, k1y, k2y, ytip)
    }
    grid.lines(nat(xs), naty(Y(ys)), arrow = arrow(angle = 25, length = unit(ah * 72 / 300, "points"), type = "closed"),
               gp = gpar(col = slate, fill = slate, lwd = 1.6, lineend = "butt", linejoin = "mitre"))
  }
}

# Layout (pixels, y down)
h1 <- 200; h2 <- 250; h3 <- 200; h4 <- 200
t1 <- 45;  t2 <- 440; t3 <- 860; t4 <- 1230
gap <- 6   # space between connector tip and box top

# Level 3 / 4 centres
x_ind <- 500;  w_ind <- 880
x_ref <- 1530; w_ref <- 940
x_comp <- x_ref - 640; x_dom <- x_ref + 640; w4 <- 1180
x_inf <- (x_ind + x_ref) / 2; w_inf <- 900   # left group box
x_rew <- 2470; w_rew <- 700; w_grp2 <- 900   # Reweighting box and right group box
x_top <- (x_inf + x_rew) / 2;  w_top <- 1080

# Connectors first (boxes drawn over their ends)
connect(x_top, t1 + h1, c(x_inf, x_rew), t2 - gap, t1 + h1 + (t2 - t1 - h1) / 2)
connect(x_inf, t2 + h2, c(x_ind, x_ref), t3 - gap, t2 + h2 + (t3 - t2 - h2) / 2)
connect(x_rew, t2 + h2, x_rew, t3 - gap, 0)
connect(x_ref, t3 + h3, c(x_comp, x_dom), t4 - gap, t3 + h3 + (t4 - t3 - h3) / 2)

# Boxes
box(x_top, t1, w_top, h1, "Omission effect", "#1A365D", "#1A365D", "white", "bold", 27)
box(x_inf, t2, w_inf, h2, left_group, "#4472C4", "#4472C4", "white", "bold", 23)
box(x_rew, t2, w_grp2, h2, "Effect of the\nshown label", "#8064A2", "#8064A2", "white", "bold", 23)
box(x_rew, t3, w_rew, h3, "Reweighting", "#E8E0F0", "#8064A2", "#1A2540", "plain", 21)
box(x_ind, t3, w_ind, h3, "Indirect effect",        "#DCE6F1", "#4472C4", "#1A2540", "plain", 21)
box(x_ref, t3, w_ref, h3, "Reference interaction",  "#DCE6F1", "#4472C4", "#1A2540", "plain", 21)
box(x_comp, t4, w4, h4, "Imagined compensation", "#ECF0F9", "#4472C4", "#1A2540", "plain", 21)
box(x_dom,  t4, w4, h4, "Imagined dominance",    "#ECF0F9", "#4472C4", "#1A2540", "plain", 21)

invisible(dev.off())
message("Wrote ", out)
