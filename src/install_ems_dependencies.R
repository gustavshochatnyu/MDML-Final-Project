# Run from the repository root or any directory inside it.
find_repository_root <- function(start = getwd()) {
  path <- normalizePath(start, mustWork = TRUE)
  repeat {
    if (all(dir.exists(file.path(path, c("src", "data", "EMS"))))) return(path)
    parent <- dirname(path)
    if (identical(parent, path)) stop("Run from inside the MDML-Final-Project repository.")
    path <- parent
  }
}
project_directory <- find_repository_root()
required <- c("data.table", "sf", "ranger", "ragg", "knitr", "rmarkdown")
missing <- required[!vapply(required, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) install.packages(missing, repos = "https://cloud.r-project.org")
stopifnot(all(vapply(required, requireNamespace, logical(1), quietly = TRUE)))
recorded <- read.csv(file.path(project_directory, "EMS", "package-versions.csv"), stringsAsFactors = FALSE)
for (package in required) {
  current <- packageVersion(package)
  expected <- package_version(recorded$Version[recorded$Package == package])
  message(package, ": ", current,
    if (current == expected) " (recorded version)" else paste0(" (recorded: ", expected, ")"))
}
message("Required EMS packages are available. Quarto must also be installed to render QMDs.")
# For exact recorded versions, see the optional renv restore command in EMS/README.md.
