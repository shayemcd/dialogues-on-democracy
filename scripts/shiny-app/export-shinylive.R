# Export the conversation explorer as a static Shinylive site (runs in the browser; no server needed).
# Run from the repo root:  Rscript scripts/shiny-app/export-shinylive.R
# Output: 5-disseminate/shinylive-site/  (git-ignored). Upload that folder's contents to GitHub Pages or any static host.
# Needs: install.packages("shinylive"). Uses the bundled cache df_app.RData, so the repo data are not needed.

out <- "5-disseminate/shinylive-site"
src <- tempfile("shinylive-src"); dir.create(src)

app <- readLines("scripts/shiny-app/2.3.app.R")
a <- grep("^if \\(!is.na\\(clean_file\\)\\) \\{", app)
b <- grep("^\\} else if \\(!is.na\\(cache_file\\)\\) \\{", app)
app <- c(app[seq_len(a - 1)], "if (!is.na(cache_file)) {", app[(b + 1):length(app)])  # drop the rebuild branch (needs readxl)
writeLines(app, file.path(src, "app.R"))
file.copy("scripts/shiny-app/df_app.RData", src)

unlink(out, recursive = TRUE)
shinylive::export(src, out)
cat("Exported to", out, "-", round(sum(file.size(list.files(out, recursive = TRUE, full.names = TRUE))) / 1e6), "MB\n")
