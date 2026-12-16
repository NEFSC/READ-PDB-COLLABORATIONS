# NOAA Beamer Presentation Template

An R Markdown template for building PDF slide decks styled with official NOAA colors and branding.

**Author:** Liz Brooks  
**Created:** October 16, 2024

## Features
- **Interactive Navigation:** Generates a top navigation bar with clickable slide bullets grouped under section headers for quick jumping between topics.
- **Assessment Ready:** Provides a clean skeleton designed for scientific assessments (such as "TOR1", "TOR2", etc.).
- **Data & Plot Integration:** Demonstrates how to load external data files and generated graphics directly into slides.

## Repository Structure
- `presentation/Presentation_code.Rmd` — Main R Markdown template containing slide layouts and section headers.
- `code/make_fake_figures.R` — Script for generating sample plots used in the deck.
- `figures/` — Output directory holding sample `.png` charts.
- `rds/` — Sample `.rds` data directory demonstrating direct R object loading.
- `tables/` — Sample `.csv` files showing how to import tabular data into slides.

## Getting Started
1. **Prerequisites:** Ensure you have R, RStudio (or `rmarkdown`), and a LaTeX distribution (such as TinyTeX) installed to compile Beamer PDFs.
2. **Generate Sample Figures (Optional):** Run `code/make_fake_figures.R` if you want to recreate the placeholder plots.
3. **Customize & Knit:** Open `presentation/Presentation_code.Rmd`, update the section headers and slide content for your project, and knit to PDF.

---

## Disclaimer
This repository is a scientific product and does not represent official communication from NOAA or the U.S. Department of Commerce. All code is provided "as is," and users assume full responsibility for its use. Mention of specific commercial products or services does not imply government endorsement, and agency seals or logos may not be used to suggest endorsement.
