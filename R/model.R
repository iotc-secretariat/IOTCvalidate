read_iotc_model <- function(root, name, version) {
  model <- form.model::read_form_model(
    file.path(root, "models", version, paste0(name, "-form.yaml"))
  )
  config <- form.model::read_catalogues_configuration(
    file.path(root, "catalogues-configuration.yaml")
  )
  form.model::resolve_form_catalogue_lookups(model, config)
}
