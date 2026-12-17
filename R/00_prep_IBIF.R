# This automatically downloads the IBIF (Intactness-based biodiversity impact factors) to the right location
# Source: Marques, A., van der Marel, M., & Schipper, A. M. (2025). IBIF: Intactness-based biodiversity impact factors [Dataset]. In Scientific Data (Vol. 12, p. 1660). Zenodo. https://doi.org/10.5281/zenodo.16234138

# Insert link to current IBIF version
doi <- "10.5281/zenodo.16234138"
dest_dir <- path.expand("~/forbio/input/biodiversity")

# Retrieve record metadata
api_url <- paste0(
  "https://zenodo.org/api/records/",
  sub(".*zenodo\\.", "", doi)
)
metadata <- jsonlite::fromJSON(api_url)

# Inspect available files
metadata$files$key

# Assign the matching file to be downloaded
xlsx_file <- metadata$files[
  grepl("\\.xlsx$", metadata$files$key, ignore.case = TRUE),
]

# Download the file
download.file(
  xlsx_file$links$self[1],
  destfile = file.path(dest_dir, xlsx_file$key[1]),
  mode = "wb"
)