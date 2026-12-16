references_3da <- function(headers = FALSE) {
  pkg <- "iotc.data.reference.codelists"
  version <- paste0(pkg, "@", read.dcf(file.path(find.package(pkg), "DESCRIPTION"))[1L, "Version"])
  ref <- function(dataset, column = "CODE", exclude = character()) {
    env <- new.env(parent = emptyenv())
    utils::data(list = dataset, package = pkg, envir = env)
    values <- as.character(env[[dataset]][[column]])
    values <- setdiff(values[!is.na(values) & nzchar(values)], exclude)
    if (!length(values)) stop("Empty reference: ", dataset, "/", column)
    list(values = values, version = version)
  }
  if (headers) return(list(
    species = ref("SPECIES"), fate = ref("FATE_TYPES"),
    raising = ref("DATA_RAISINGS"), unit = ref("CATCH_UNITS")
  ))
  list(
    "iotc-codelists/current-cpcs/CODE" = ref("CURRENT_CPCS"),
    "iotc-codelists/countries/CODE" = ref("COUNTRIES"),
    "iotc-codelists/countries/NAME_EN" = ref("COUNTRIES", "NAME_EN"),
    "iotc-codelists/data-types/CODE" = ref("DATA_TYPES"),
    "iotc-codelists/vessel-types/CODE" = ref("VESSEL_TYPES"),
    "iotc-codelists/logical-responses-3da/CODE" =
      ref("LOGICAL_RESPONSES", exclude = c("NAV", "UNK")),
    "iotc-codelists/buoy-activity-types/CODE" = ref("BUOY_ACTIVITY_TYPES"),
    "iotc-codelists/dfob-types/CODE" = ref("DFOB_TYPES"),
    "iotc-codelists/dfob-activity-types/CODE" = ref("DFOB_ACTIVITY_TYPES"),
    "iotc-codelists/logical-responses-no-nav/CODE" =
      ref("LOGICAL_RESPONSES", exclude = "NAV")
  )
}
