# ============================================================
#  Edfors Lab – PhD Student Poster
#  Human Protein Atlas, KTH / Karolinska
#
#  Packages needed:
#    tidyverse, readxl, ggforce, magick, showtext, patchwork, glue, png
#
#  Files needed (same directory as this script):
#    lab_members.xlsx        – student data (see column spec below)
#    logo_hpa.png            – HPA logo for footer
#    protein_images/         – folder containing one PNG per protein
#                              named exactly as the protein column value,
#                              e.g. protein_images/EGFR.png
#
#  Excel columns:
#    name           – Full name
#    protein        – Protein symbol; must match filename in protein_images/
#    role           – "phd" or "postdoc"  (controls arc colour)
#    pct_completed  – 0–100  (e.g. 65 means 65% done)
#    start_year     – e.g. 2021  (displayed on poster)
#    end_year       – e.g. 2025  (displayed on poster)
#    position       – Integer layout order (left→right, top→bottom)
#
#  Output: edfors_lab_poster.pdf  (A2 portrait)
# ============================================================

library(tidyverse)
library(readxl)
library(ggforce)
library(magick)
library(showtext)
library(patchwork)
library(glue)
library(png)
library(qrcode)   # install.packages("qrcode") if needed

# ── 1. Fonts ──────────────────────────────────────────────────
font_add_google("Montserrat", "montserrat")
font_add_google("Lato",       "lato")
showtext_auto()
showtext_opts(dpi = 300)

# ── 2. Palette ────────────────────────────────────────────────
pal <- list(
  bg          = "#0A1628",
  panel_bg    = "#111E30",
  arc_phd     = "#E63946",   # red  – PhD arc
  arc_postdoc = "#7ECECA",   # teal – postdoc arc
  arc_empty   = "#1E2F42",   # dark – remaining
  phd_text    = "#FF8A8A",   # soft salmon – PhD name text (more readable than arc red)
  postdoc_text= "#7ECECA",   # teal – postdoc name text
  firstname   = "#FFFFFF",   # white – first name
  surname     = "#7ECECA",   # teal  – surname
  protein_col = "#7ECECA",
  year_col    = "#5A7A96",
  pct_col     = "#FFFFFF",
  title_col   = "#FFFFFF",
  sub_col     = "#7ECECA",
  accent      = "#E63946"
)

# ── 3. Circular image helper ──────────────────────────────────
# Looks for protein_images/<protein>.png (or .jpg/.jpeg/.tif).
# Falls back to a dark placeholder if the file is missing.
make_circle_img <- function(protein_name, size_px = 500L) {

  img_dir    <- "protein_images"
  extensions <- c("png", "jpg", "jpeg", "tif", "tiff")
  candidates <- file.path(img_dir, paste0(protein_name, ".", extensions))
  found      <- candidates[file.exists(candidates)]
  src        <- if (length(found) > 0) found[1] else NULL

  img <- if (!is.null(src)) {
    tryCatch(
      magick::image_read(src),
      error = function(e) {
        message("  ⚠ Could not read: ", src, " – using placeholder")
        NULL
      }
    )
  } else {
    message("  ⚠ No image found for protein '", protein_name,
            "' in ", img_dir, "/ – using placeholder")
    NULL
  }

  if (is.null(img)) {
    # coloured placeholder so the ring still looks nice
    img <- magick::image_blank(size_px, size_px, color = "#1E3550")
  }

  # 1. Resize to exact square
  img <- magick::image_resize(img, glue("{size_px}x{size_px}^"))
  img <- magick::image_extent(img, glue("{size_px}x{size_px}"), gravity = "Center")

  # 2. Apply circular crop using ImageMagick's -distort and alpha channel
  #    This is the most reliable cross-platform approach with magick.
  img <- magick::image_convert(img, colorspace = "sRGB", matte = TRUE)

  # Draw a white circle on a black canvas → use as alpha mask
  mask <- magick::image_blank(size_px, size_px, color = "black")
  mask <- magick::image_draw(mask)
  r    <- size_px / 2L
  graphics::symbols(r, r, circles = r - 2L,
                    bg = "white", fg = NA,
                    inches = FALSE, add = TRUE)
  grDevices::dev.off()
  mask <- magick::image_convert(mask, colorspace = "Gray", matte = FALSE)

  # Composite: use mask as the alpha channel of the protein image
  img <- magick::image_composite(img, mask, operator = "CopyOpacity")

  img
}

# ── 4. One person panel ───────────────────────────────────────
make_panel <- function(name, protein, role,
                       pct_completed, start_yr, end_yr) {

  role       <- tolower(trimws(role))
  arc_colour  <- if (role == "postdoc") pal$arc_postdoc else pal$arc_phd
  name_colour <- if (role == "postdoc") pal$postdoc_text else pal$phd_text

  pct     <- max(0, min(100, pct_completed)) / 100   # clamp 0–100 → 0–1
  pct_lbl <- glue("{round(pct_completed)}%")

  # Arc geometry
  arc_r_out  <- 1.00
  arc_r_in   <- 0.76        # was 0.70 → thinner ring
  gap_rad    <- 0.05

  angle_start <- -pi / 2
  angle_done  <- angle_start + pct * 2 * pi - gap_rad / 2
  angle_rem_s <- angle_done + gap_rad
  angle_end   <- angle_start + 2 * pi - gap_rad / 2

  arc_done_df <- tibble(x0=0, y0=0, r0=arc_r_in, r=arc_r_out,
                        start=angle_start, end=angle_done)
  arc_rem_df  <- tibble(x0=0, y0=0, r0=arc_r_in, r=arc_r_out,
                        start=angle_rem_s,  end=angle_end)

  # Protein image
  circ <- make_circle_img(protein, size_px = 600L)
  tmp  <- tempfile(fileext = ".png")
  magick::image_write(magick::image_background(circ, "none"), tmp, format = "png")
  rast <- png::readPNG(tmp)
  unlink(tmp)

  img_r <- arc_r_in * 0.97
  pct_r <- (arc_r_in + arc_r_out) / 2
  pct_y <- pct_r

  ggplot() +
    # panel background
    annotate("rect",
             xmin = -1.55, xmax = 1.55, ymin = -2.20, ymax = 1.55,
             fill = pal$panel_bg, colour = NA) +

    # remaining arc
    geom_arc_bar(data = arc_rem_df,
                 aes(x0=x0, y0=y0, r0=r0, r=r, start=start, end=end),
                 fill = pal$arc_empty, colour = NA) +

    # completed arc (colour by role)
    geom_arc_bar(data = arc_done_df,
                 aes(x0=x0, y0=y0, r0=r0, r=r, start=start, end=end),
                 fill = arc_colour, colour = NA) +

    # protein image
    annotation_raster(rast,
                      xmin = -img_r, xmax = img_r,
                      ymin = -img_r, ymax = img_r,
                      interpolate = TRUE) +

    # % label
    annotate("text",
             x = 0, y = pct_y,
             label = pct_lbl,
             colour = pal$pct_col, size = 6.5,
             fontface = "bold", family = "montserrat",
             hjust = 0.5, vjust = 0.5) +

    # name: first name (white) and surname (teal) — moved down, tighter together
    annotate("text",
             x = 0, y = -1.28,
             label = word(name, 1),
             colour = pal$firstname, size = 7.5,
             fontface = "bold", family = "barlow",
             hjust = 0.5, vjust = 1) +
    annotate("text",
             x = 0, y = -1.56,
             label = word(name, 2, -1),
             colour = pal$surname, size = 7.5,
             fontface = "bold", family = "barlow",
             hjust = 0.5, vjust = 1) +

    # protein
    annotate("text",
             x = 0, y = -1.82,
             label = protein,
             colour = pal$protein_col, size = 6.0,
             fontface = "italic", family = "lato",
             hjust = 0.5, vjust = 1) +

    # years
    annotate("text",
             x = 0, y = -2.07,
             label = glue("{start_yr}\u2013{end_yr}"),
             colour = pal$year_col, size = 5.0,
             family = "lato",
             hjust = 0.5, vjust = 1) +

    coord_fixed(xlim = c(-1.55, 1.55), ylim = c(-2.25, 1.55),
                expand = FALSE, clip = "off") +
    theme_void() +
    theme(
      plot.background  = element_rect(fill = "transparent", colour = NA),
      panel.background = element_rect(fill = "transparent", colour = NA),
      plot.margin      = margin(12, 12, 12, 12)
    )
}

# ── 5. Read Excel ─────────────────────────────────────────────
excel_path <- "lab_members.xlsx"     # ← adjust path if needed

students <- read_excel(excel_path) |>
  arrange(position)

cat(glue("Loaded {nrow(students)} student(s) from '{excel_path}'\n"))

# ── 6. Student panels ─────────────────────────────────────────
panels <- pmap(
  list(name          = students$name,
       protein       = students$protein,
       role          = students$role,
       pct_completed = students$pct_completed,
       start_yr      = students$start_year,
       end_yr        = students$end_year),
  make_panel
)

# ── 7. Grid layout ────────────────────────────────────────────
# Vertical (portrait) poster → favour more rows than columns
n      <- length(panels)
n_cols <- if (n <= 3) 1L else if (n <= 8) 2L else 3L
n_rows <- ceiling(n / n_cols)

blank  <- ggplot() + theme_void() +
  theme(plot.background  = element_rect(fill = "transparent", colour = NA),
        plot.margin = margin(12, 12, 12, 12))

while (length(panels) < n_rows * n_cols) panels <- c(panels, list(blank))

grid_plot <- wrap_plots(panels, ncol = n_cols, nrow = n_rows)

# ── 8. Title block ────────────────────────────────────────────
# Barlow Condensed gives a bold, narrow, modern poster feel
font_add_google("Barlow Condensed", "barlow")

title_plot <- ggplot() +
  # main title – condensed bold
  annotate("text",
           x = 0.5, y = 0.65,
           label = "EDFORS LAB",
           colour = pal$title_col,
           size = 28, fontface = "bold", family = "barlow",
           hjust = 0.5, vjust = 0.5, lineheight = 0.9) +
  # "members" tag – small caps feel via uppercase lato
  annotate("text",
           x = 0.5, y = 0.28,
           label = "MEMBERS",
           colour = pal$sub_col,
           size = 7, family = "lato", fontface = "plain",
           hjust = 0.5, vjust = 0.5, lineheight = 1,
           # letter-spacing trick: add spaces between chars
           label = paste(strsplit("MEMBERS", "")[[1]], collapse = " ")) +
  # accent line
  annotate("segment",
           x = 0.30, xend = 0.70, y = 0.12, yend = 0.12,
           colour = pal$accent, linewidth = 1.5) +
  xlim(0, 1) + ylim(0, 1) +
  theme_void() +
  theme(plot.background  = element_rect(fill = "transparent", colour = NA),
        panel.background = element_rect(fill = "transparent", colour = NA),
        plot.margin = margin(30, 20, 10, 20))

# ── 9. Footer: legend | logo | QR code ───────────────────────
logo_path <- "logo_hpa.png"
has_logo  <- file.exists(logo_path)

if (has_logo) {
  logo_img <- png::readPNG(logo_path)
  logo_ar  <- dim(logo_img)[2] / dim(logo_img)[1]
} else {
  message("  ⚠ logo_hpa.png not found – footer will skip logo")
}

# ── Legend (two arc swatches) ─────────────────────────────────
make_swatch <- function(colour, pct = 0.70,
                        r0 = 0.50, r1 = 0.82, gap = 0.05) {
  done <- tibble(x0=0,y0=0,r0=r0,r=r1,
                 start = -pi/2,
                 end   = -pi/2 + pct*2*pi - gap/2)
  rem  <- tibble(x0=0,y0=0,r0=r0,r=r1,
                 start = -pi/2 + pct*2*pi - gap/2 + gap,
                 end   = -pi/2 + 2*pi - gap/2)
  list(done=done, rem=rem)
}

phd_sw     <- make_swatch(pal$arc_phd)
postdoc_sw <- make_swatch(pal$arc_postdoc)

legend_p <- ggplot() +
  geom_arc_bar(data=phd_sw$rem,  aes(x0=x0,y0=y0,r0=r0,r=r,start=start,end=end),
               fill=pal$arc_empty, colour=NA) +
  geom_arc_bar(data=phd_sw$done, aes(x0=x0,y0=y0,r0=r0,r=r,start=start,end=end),
               fill=pal$arc_phd, colour=NA) +
  annotate("text", x=1.15, y=0.22,
           label="PhD \u2013 completed time",
           colour=pal$arc_phd, size=4.0, family="lato", fontface="bold", hjust=0) +
  annotate("text", x=1.15, y=-0.22,
           label="remaining",
           colour=pal$year_col, size=3.5, family="lato", hjust=0) +
  geom_arc_bar(data=postdoc_sw$rem  |> mutate(x0=6.5),
               aes(x0=x0,y0=y0,r0=r0,r=r,start=start,end=end),
               fill=pal$arc_empty, colour=NA) +
  geom_arc_bar(data=postdoc_sw$done |> mutate(x0=6.5),
               aes(x0=x0,y0=y0,r0=r0,r=r,start=start,end=end),
               fill=pal$arc_postdoc, colour=NA) +
  annotate("text", x=7.8, y=0.22,
           label="Postdoc \u2013 completed time",
           colour=pal$arc_postdoc, size=4.0, family="lato", fontface="bold", hjust=0) +
  annotate("text", x=7.8, y=-0.22,
           label="remaining",
           colour=pal$year_col, size=3.5, family="lato", hjust=0) +
  coord_fixed(xlim=c(-1.2, 14), ylim=c(-1.1, 1.1)) +
  theme_void() +
  theme(plot.background  = element_rect(fill="transparent", colour=NA),
        panel.background = element_rect(fill="transparent", colour=NA))

# ── HPA logo panel ────────────────────────────────────────────
if (has_logo) {
  logo_p <- ggplot() +
    annotation_raster(logo_img,
                      xmin = 0, xmax = logo_ar,
                      ymin = 0, ymax = 1,
                      interpolate = TRUE) +
    coord_fixed(xlim = c(0, logo_ar), ylim = c(0, 1), expand = FALSE) +
    theme_void() +
    theme(plot.background  = element_rect(fill="transparent", colour=NA),
          panel.background = element_rect(fill="transparent", colour=NA))
}

# ── QR code panel ─────────────────────────────────────────────
github_url <- "https://github.com/buenoalvezm"

qr_matrix  <- qrcode::qr_code(github_url)   # logical matrix: TRUE = dark module

# Convert to RGB array: dark modules = accent red, background = panel_bg
hex2rgb <- function(h) as.numeric(col2rgb(h)) / 255
col_on  <- hex2rgb("#E0E8F0")    # light grey-white – QR modules
col_off <- hex2rgb(pal$panel_bg)  # navy – background

n      <- nrow(qr_matrix)
qr_rgb <- array(0, dim = c(n, n, 3))
for (ch in 1:3) {
  qr_rgb[,,ch] <- ifelse(qr_matrix, col_on[ch], col_off[ch])
}

qr_p <- ggplot() +
  annotation_raster(qr_rgb,
                    xmin = 0, xmax = 1, ymin = 0, ymax = 1,
                    interpolate = FALSE) +
  # label under QR
  annotate("text", x = 0.5, y = -0.10,
           label = "GitHub",
           colour = pal$year_col, size = 3.5,
           family = "lato", hjust = 0.5, vjust = 1) +
  coord_fixed(xlim = c(0, 1), ylim = c(-0.18, 1), expand = FALSE) +
  theme_void() +
  theme(plot.background  = element_rect(fill="transparent", colour=NA),
        panel.background = element_rect(fill="transparent", colour=NA))

# ── Assemble footer ───────────────────────────────────────────
if (has_logo) {
  footer_plot <- legend_p + logo_p + qr_p +
    plot_layout(widths = c(1, 0.35, 0.18))
} else {
  footer_plot <- legend_p + qr_p +
    plot_layout(widths = c(1, 0.18))
}

# ── 10. Assemble poster (portrait) ────────────────────────────
full_poster <- (title_plot / grid_plot / footer_plot) +
  plot_layout(heights = c(0.10, 1, 0.08)) &
  theme(
    plot.background  = element_rect(fill = pal$bg, colour = NA),
    panel.background = element_rect(fill = pal$bg, colour = NA)
  )

# ── 11. Save (A2 portrait: 16.5 × 23.4 in) ───────────────────
out_file <- "edfors_lab_poster.pdf"

ggsave(
  filename = out_file,
  plot     = full_poster,
  width    = 16.54,
  height   = 23.39,
  units    = "in",
  dpi      = 300
)

cat(glue("✔  Poster saved → '{out_file}'  (A2 portrait, 300 dpi)\n"))