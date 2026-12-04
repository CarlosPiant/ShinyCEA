# Home page of the pkgdown site, generated from the user guide.
#
# What it does: renders vignettes/user-guide.Rmd to GitHub-flavoured Markdown
#   as index.md (pkgdown uses index.md, not README.md, as the home page when
#   it exists) and copies the guide's screenshots to pkgdown/assets/figures/,
#   which pkgdown copies to the site root before building the home page.
# Inputs : vignettes/user-guide.Rmd, vignettes/figures/guide-*.png
# Outputs: index.md, pkgdown/assets/figures/guide-*.png (both overwritten;
#   listed in .Rbuildignore so they do not enter the package tarball)
# Usage  : Rscript scripts/R/build_pkgdown_index.R   (from the repository root),
#   then pkgdown::build_site(). Rerun after editing the guide.

# --- 1. Render the guide to Markdown ---------------------------------------
md <- rmarkdown::render(
  "vignettes/user-guide.Rmd",
  output_format = rmarkdown::md_document(variant = "gfm", preserve_yaml = FALSE),
  output_file = "user-guide.md", output_dir = tempdir(), quiet = TRUE
)
lines <- readLines(md)

# --- 2. Image paths: "figures/guide-*.png" already match the site layout ----
# (pkgdown/assets/figures/ is served at <site>/figures/), so nothing to change.

# --- 3. Add the title and a one-line note for site visitors ----------------
header <- c(
  "# ShinyCEA user guide",
  "",
  "Interactive cost-effectiveness analysis in R. This page is the user guide;",
  "the other articles in the menu cover each analysis in depth, and *Reference*",
  "documents every function. Source: [github.com/CarlosPiant/ShinyCEA](https://github.com/CarlosPiant/ShinyCEA).",
  ""
)
writeLines(c(header, lines), "index.md")

# --- 4. Copy the screenshots ----------------------------------------------
dir.create("pkgdown/assets/figures", recursive = TRUE, showWarnings = FALSE)
pngs <- list.files("vignettes/figures", pattern = "^guide-.*\\.png$", full.names = TRUE)
ok <- file.copy(pngs, file.path("pkgdown/assets/figures", basename(pngs)), overwrite = TRUE)
message("index.md written; ", sum(ok), " figure(s) copied to pkgdown/assets/figures/")
