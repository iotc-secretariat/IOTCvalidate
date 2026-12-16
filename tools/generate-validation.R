# Run from the package root after editing models or catalogue definitions.
source("R/model.R")
for (path in list.files("inst/models", "-form.yaml$", full.names = TRUE, recursive = TRUE)) {
  version <- basename(dirname(path))
  name <- sub("-form.yaml$", "", basename(path))
  model <- read_iotc_model("inst", name, version)
  directory <- file.path("inst", "rules", version)
  dir.create(directory, recursive = TRUE, showWarnings = FALSE)
  form.validation::write_validation_rules(
    model, file.path(directory, paste0(name, "-generated-validation.yaml")),
    version = "1.0.0", overwrite = TRUE
  )
}
