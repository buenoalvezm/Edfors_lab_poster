# 🧬 Edfors Lab — Member Poster

A self-updating A1 poster for the Edfors Lab.  
Each member gets a card with a circular protein image, a progress arc, and their study period.

---

## 🖼️ Preview

> See `edfors_lab_poster.pdf` for the latest rendered output.

---

## 📁 Repository structure

```
.
├── hpa_lab_poster.R          # Main script — run this
├── lab_members.xlsx          # Member data (edit this every year)
├── logo_hpa.png              # HPA logo shown in the footer
├── protein_images/           # One image per protein (PNG/JPG)
│   ├── LTA4H.png
│   ├── ALB.png
│   └── ...
└── edfors_lab_poster.pdf     # Output (regenerated on each run)
```

---

## ⚙️ Requirements

Install R packages once:

```r
install.packages(c(
  "tidyverse", "readxl", "ggforce", "magick",
  "showtext", "patchwork", "glue", "png", "qrcode"
))
```
---

## 🚀 Generating the poster

```r
source("hpa_lab_poster.R")
```

Output: **`edfors_lab_poster.pdf`** (A1 portrait, 300 dpi)

---

## ✏️ Updating for a new year

Everything lives in **`lab_members.xlsx`**. Open it and edit the rows — no R knowledge needed.

| Column | Description | Example |
|---|---|---|
| `name` | Full name | `María Bueno Álvez` |
| `protein` | Protein symbol — must match a file in `protein_images/` | `LTA4H` |
| `role` | `phd` → red arc · `postdoc` → teal arc | `phd` |
| `pct_completed` | Progress 0–100 | `60` |
| `start_year` | Year they joined | `2020` |
| `end_year` | Expected end year, or `present` | `2025` |
| `position` | Display order (left → right, top → bottom) | `1` |

**Adding a new member:**
1. Add a row to `lab_members.xlsx`
2. Drop their protein image (PNG or JPG) into `protein_images/` — filename must match the `protein` column exactly
3. Re-run the script

**Removing a member:** delete their row and re-run.

> The grid auto-sizes: up to 3 members → 1 column · 4–8 → 2 columns · 9+ → 3 columns.  
> Any unfilled slot at the end shows a *Coming Soon* placeholder automatically.

---

## 🎨 Customisation

| What | Where in script |
|---|---|
| Colours | `pal` list near the top |
| Arc thickness | `arc_r_out` / `arc_r_in` in `make_panel()` |
| Font sizes | `size =` arguments inside `make_panel()` |
| QR code URL | `github_url` variable |
| Poster title | `label = "EDFORS LAB"` in the title block |

---

*Made with R · ggplot2 · magick · showtext*
