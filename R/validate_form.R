#' Validate an IOTC Form 3DA workbook
#'
#' Validates the workbook structure, metadata, data fields, catch headers,
#' catch values and contextual relationships for a supported Form 3DA version.
#'
#' @param file Path to the Excel workbook.
#' @param form Expected form code. Currently only `"3DA"` is supported.
#' @param version Form version to validate. Use `"current"` for the current
#'   supported version, or provide a supported version explicitly.
#' @param clean If `TRUE`, clean numeric fields before validation.
#' @param plot If `TRUE`, plot positions failing contextual position checks.
#'
#' @return A list containing the file, form, version, validity flag, summary
#'   counts and detailed findings.
#' @export
validate_form_3DA <- function(file, form = "3DA", version = "current", clean = T, plot = T){
# dat1 := first part of data workbook sheet, containing no catch data
# dat2 := catch data of data workbook sheet
# metadata := metadata workbook sheet
# format_meta_3DA := metadata validator
# meta_validation_fails := object containing validation fails of the metadata workbook sheet
# empty_cols := names empty catch columns

	wb <- wb_load(file)
	form_type <- wb_to_df(wb, sheet = "Metadata", dims = "D4", col_names = FALSE)
	form_version <- wb_to_df(wb, sheet = "Metadata", dims = "G4", col_names = FALSE)
	form_type_value <- as.character(form_type[1, 1])
	form_version_value <- as.character(form_version[1, 1])

	if (form_type_value != form) {
		stop(
			"This is not the correct form; expected form ", form,
			" but found ", form_type_value, ".",
			call. = FALSE
		)
	}

	supported_versions <- c("1.0.0", "1.1.0")
	requested_version <- if (identical(version, "current")) {
		unname(.current_form_versions[[form]])
	} else {
		as.character(version)
	}

	if (!requested_version %in% supported_versions) {
		stop(
			"Unsupported ", form, " version ", requested_version,
			". Supported versions are: ",
			paste(supported_versions, collapse = ", "), ".",
			call. = FALSE
		)
	}

	if (form_version_value != requested_version) {
		stop(
			"The uploaded form is ", form, " version ", form_version_value,
			", but version ", requested_version, " was requested.",
			if (identical(version, "current")) {
				paste0(
					"\nDownload the current form at ",
					"https://data.iotc.org/reference/form-descriptions/"
				)
			} else {
				""
			},
			call. = FALSE
		)
	}

	version_root <- system.file("extdata", form, paste0("v", form_version_value), package = "iotcFormValidator")

	if (!nzchar(version_root)) {
    	stop("Validation resources were not found for ", form, " version ", form_version_value, ".",call. = FALSE)
	}



	map_path <- file.path(version_root, "map", "metadata_3DA.csv")
	metadata_json <- file.path(
		version_root, "json", paste0(form, "_v", form_version_value, "_metadata.json")
	)
	dat1_json <- file.path(
		version_root, "json", paste0(form, "_v", form_version_value, "_dat1.json")
	)
	header_json <- file.path(
		version_root, "json", paste0(form, "_v", form_version_value, "_dat_header.json")
	)

	if (form_version_value == "1.0.0") {
		dat1_cols <- 2:28
		catch_start_col <- 29L
		dat1_names <- c(
			"vessel_IOTC_number", "vessel_name", "day_of_month", "utc_time",
			"latitude", "longitude", "buoy_present", "buoy_id",
			"buoy_position", "buoy_activity", "df_id", "df_type",
			"df_activity", "df_raft_plastic", "df_raft_metal",
			"df_raft_length", "df_raft_width", "df_raft_height",
			"df_raft_mesh", "df_raft_meshsize", "df_tail_plastic",
			"df_tail_metal", "df_tail_length", "df_tail_width",
			"df_tail_height", "df_tail_mesh", "df_tail_meshsize"
		)
	} else {
		dat1_cols <- 2:27
		catch_start_col <- 28L
		dat1_names <- c(
			"vessel_IOTC_number", "vessel_name", "vessel_type",
			"day_of_month", "date_time", "latitude", "longitude",
			"buoy_present", "buoy_id", "buoy_position", "buoy_activity",
			"df_id", "df_type", "df_activity", "df_raft_plastic",
			"df_raft_metal", "df_raft_length", "df_raft_width",
			"df_raft_height", "df_raft_mesh", "df_tail_plastic",
			"df_tail_metal", "df_tail_length", "df_tail_width",
			"df_tail_height", "df_tail_mesh"
		)
	}
	catch_col_offset <- catch_start_col - 1L

	map <- fread(map_path)
	meta_values <- lapply(map$cell, function(cell) {
		wb_to_df(wb, sheet = "Metadata", dims = cell, col_names = FALSE)[[1, 1]]
	})
	metadata <- data.table(
		field = map$field,
		value = unlist(meta_values, use.names = FALSE),
		stringsAsFactors = FALSE
	)
	metadata[
		field %in% c("finalisation_date", "submission_date"),
		value := as.character(as.Date(as.numeric(value), origin = "1970-01-01"))
	]
	metadata <- metadata[!field %in% c("form", "version", "type_of_data")]

	format_meta_3DA <- vrule::format_spec$new(
		json = jsonlite::read_json(metadata_json)
	)
	metadata_wide <- as.data.table(as.list(setNames(metadata$value, metadata$field)))
	aa <- format_meta_3DA$validate(as.data.frame(metadata_wide))

	if (nrow(aa) > 0) meta_validation_fails <- aa

############### load data sheet
	### find the spp names of catch data
	dat_name <- as.data.table(read_xlsx(
		file,
		sheet = "Data",
		start_col = catch_start_col,
		rows = 4:7,
		col_names = FALSE,
		skip_empty_rows = FALSE
	))
	dat_name <- transpose(dat_name)
	setnames(dat_name, c("spp", "fate", "raising", "unit"))
	dat_name <- dat_name[!is.na(spp)]


	format_dat_header_3DA <- vrule::format_spec$new(
		json = jsonlite::read_json(
			header_json
		)
	)
	cc <- format_dat_header_3DA$validate(as.data.frame(dat_name))
	### column names of the catch data
	dn <- c(dat_name[, .(names = paste(spp, fate, raising, unit, sep = "_"))])$names

		### check duplicate catch headings
	duplicate_dn <- unique(dn[duplicated(dn)])
	duplicate_dn_cols <- which(dn %in% duplicate_dn)

	### load catch data
	dat2 <- as.data.table(read_xlsx(
		file,
		sheet = "Data",
		cols = catch_col_offset + seq_along(dn),
		start_row = 8,
		col_names = FALSE,
		skip_empty_rows = FALSE,
		na.strings = c("NA", "", "N/A", "NULL", "NaN")
	))
	setnames(dat2, dn)

	### build one catch-value rule for every dynamic catch column
	dat2_spec <- list(
		name = "3da_catch_validator",
		urn = "urn:iotc:3da:catch",
		title = "3DA Catch Validator",
		type = "default",
		column_specs = lapply(dn, function(column_name) {
			list(
				name = column_name,
				urn = paste0("urn:iotc:catch:", column_name),
				aliases = NULL,
				required = FALSE,
				dimension = FALSE,
				rules = list(
					list(
						vrule = "if",
						args = list(
							if_condition = "!is.na(value)",
							then_apply = list(
								list(
									vrule = "min",
									args = list(minValue = 0)
								)
							)
						)
					)
				)
			)
		})
	)

	format_dat2_3DA <- vrule::format_spec$new(obj = dat2_spec)

	used_rows <- which(rowSums(!is.na(dat2)) > 0)

	dd <- format_dat2_3DA$validate(
		as.data.frame(dat2[used_rows]),
		mode = "pair"
	)

	### map validation rows back to workbook rows
	if (nrow(dd)) {
		dd$excel_row <- used_rows[dd$i] + 7L
	}

	### validate for empty cols
	empty_cols <- vapply(dat2, function(col) all(is.na(col)), logical(1))
	if (any(empty_cols)) {
		empty_cols_val <- names(empty_cols)[empty_cols]
	}


	dat1 <- as.data.table(read_xlsx(
		file,
		sheet = "Data",
		cols = dat1_cols,
		start_row = 7,
		col_names = TRUE
	))
	setnames(dat1, dat1_names)

	
	if (clean) {dat1 <- clean_numerics(dat1)}
	dat1$vessel_name <- toupper(dat1$vessel_name)
	

	format_dat1_3DA = vrule::format_spec$new(
        json = jsonlite::read_json(dat1_json))
    bb <- format_dat1_3DA$validate(as.data.frame(dat1))


	############### contextual validation
	max_speed_knots <- 25
	max_sets_per_day <- 2L

	context_n <- min(nrow(dat1), nrow(dat2))
	context_dat1 <- copy(dat1[seq_len(context_n)])
	context_dat2 <- dat2[seq_len(context_n)]

	excel_row <- seq_len(context_n) + 7L
	latitude <- suppressWarnings(as.numeric(context_dat1$latitude))
	longitude <- suppressWarnings(as.numeric(context_dat1$longitude))
	day_of_month <- suppressWarnings(as.integer(context_dat1$day_of_month))
	finalisation_date <- suppressWarnings(as.Date(
		metadata[field == "finalisation_date", value][1L]
	))

	if (form_version_value == "1.0.0") {
		utc_time <- as.character(context_dat1$utc_time)
		utc_time[nchar(utc_time) == 5L] <- paste0(
			utc_time[nchar(utc_time) == 5L], ":00"
		)
		reporting_year <- suppressWarnings(as.integer(
			metadata[field == "reporting_year", value][1L]
		))
		reporting_month <- suppressWarnings(as.integer(
			metadata[field == "reporting_month", value][1L]
		))
		event_date <- suppressWarnings(as.Date(sprintf(
			"%04d-%02d-%02d",
			reporting_year,
			reporting_month,
			day_of_month
		)))
		event_datetime <- suppressWarnings(as.POSIXct(
			paste(event_date, utc_time),
			format = "%Y-%m-%d %H:%M:%S",
			tz = "UTC"
		))
		date_field <- "day_of_month"
		datetime_field <- "utc_time"
	} else {
		event_datetime <- suppressWarnings(as.POSIXct(
			as.character(context_dat1$date_time),
			format = "%Y-%m-%dT%H:%M:%SZ",
			tz = "UTC"
		))
		event_date <- as.Date(event_datetime, tz = "UTC")
		date_field <- "date_time"
		datetime_field <- "date_time"
	}

	valid_coordinates <- !is.na(latitude) & !is.na(longitude) &
		abs(latitude) < 90 & abs(longitude) < 180
	in_iotc_area <- valid_coordinates & latitude < 35 &
		longitude >= 20 & longitude <= 150

	cwp_grid <- rep(NA_character_, context_n)
	grid_rows <- which(valid_coordinates)
	if (length(grid_rows)) {
		quadrant <- ifelse(
			latitude[grid_rows] > 0,
			ifelse(longitude[grid_rows] > 0, "1", "4"),
			ifelse(longitude[grid_rows] > 0, "2", "3")
		)
		cwp_grid[grid_rows] <- sprintf(
			"5%s%02d%03d",
			quadrant,
			as.integer(floor(abs(latitude[grid_rows]))),
			as.integer(floor(abs(longitude[grid_rows])))
		)
	}

	dat2_numeric <- context_dat2[, lapply(.SD, function(x) {
		suppressWarnings(as.numeric(x))
	})]
	has_catch <- rowSums(dat2_numeric > 0, na.rm = TRUE) > 0
	df_activity <- toupper(trimws(as.character(context_dat1$df_activity)))
	buoy_present <- toupper(trimws(as.character(context_dat1$buoy_present)))
	buoy_position <- toupper(trimws(as.character(context_dat1$buoy_position)))
	vessel <- trimws(as.character(context_dat1$vessel_IOTC_number))

	ee <- data.table(
		i = integer(0),
		j = integer(0),
		row = character(0),
		col = character(0),
		col_alias = character(0),
		category = character(0),
		rule = character(0),
		type = character(0),
		message = character(0),
		excel_row = integer(0)
	)

	### CTX_POS_02: coordinates outside the IOTC area
	idx <- which(valid_coordinates & !in_iotc_area)
	if (length(idx)) {
		ee <- rbind(ee, data.table(
			i = idx,
			j = NA_integer_,
			row = paste("Row", idx),
			col = "latitude, longitude",
			col_alias = NA_character_,
			category = "Context",
			rule = "CTX_POS_02",
			type = "ERROR",
			message = "Coordinates are outside the IOTC area of competence",
			excel_row = excel_row[idx]
		))
	}

	### CTX_DATE_02: event date later than finalisation date
	idx <- which(!is.na(event_date) & !is.na(finalisation_date) &
		event_date > finalisation_date)
	if (length(idx)) {
		ee <- rbind(ee, data.table(
			i = idx,
			j = NA_integer_,
			row = paste("Row", idx),
			col = date_field,
			col_alias = NA_character_,
			category = "Context",
			rule = "CTX_DATE_02",
			type = "ERROR",
			message = paste0(
				"Event date ", event_date[idx],
				" is later than finalisation date ", finalisation_date
			),
			excel_row = excel_row[idx]
		))
	}

	### CTX_POS_03: coordinates appear to be on land
	idx <- which(in_iotc_area & !cwp_grid %in% IO_GRIDS_01x01$CODE)
	if (length(idx)) {
		ee <- rbind(ee, data.table(
			i = idx,
			j = NA_integer_,
			row = paste("Row", idx),
			col = "latitude, longitude",
			col_alias = NA_character_,
			category = "Context",
			rule = "CTX_POS_03",
			type = "ERROR",
			message = "Coordinates appear to identify a point on land",
			excel_row = excel_row[idx]
		))
	}

	### CTX_POS_05: consecutive positions imply excessive vessel speed
	position_track <- data.table(
		i = seq_len(context_n),
		vessel = vessel,
		event_datetime = event_datetime,
		latitude = latitude,
		longitude = longitude
	)
	position_track <- position_track[
		valid_coordinates & !is.na(event_datetime) &
			!is.na(vessel) & nzchar(vessel)
	]
	setorder(position_track, vessel, event_datetime, i)
	position_track[, c("previous_i", "previous_datetime", "previous_latitude", "previous_longitude") := .(
		shift(i),
		shift(event_datetime),
		shift(latitude),
		shift(longitude)
	), by = vessel]

	if (nrow(position_track)) {
		lat1 <- position_track$previous_latitude * pi / 180
		lat2 <- position_track$latitude * pi / 180
		dlat <- (position_track$latitude - position_track$previous_latitude) * pi / 180
		dlon <- (position_track$longitude - position_track$previous_longitude) * pi / 180
		haversine_a <- sin(dlat / 2)^2 +
			cos(lat1) * cos(lat2) * sin(dlon / 2)^2
		haversine_a <- pmin(1, pmax(0, haversine_a))
		position_track[, distance_nm := 3440.065 * 2 * atan2(
			sqrt(haversine_a),
			sqrt(1 - haversine_a)
		)]
		position_track[, hours := as.numeric(difftime(
			event_datetime,
			previous_datetime,
			units = "hours"
		))]
		position_track[, speed_knots := NA_real_]
		position_track[hours > 0, speed_knots := distance_nm / hours]
		position_track[hours == 0 & distance_nm > 0, speed_knots := Inf]

		speed_fails <- position_track[speed_knots > max_speed_knots]
		if (nrow(speed_fails)) {
			ee <- rbind(ee, data.table(
				i = speed_fails$i,
				j = NA_integer_,
				row = paste("Row", speed_fails$i),
				col = paste("latitude, longitude", datetime_field, sep = ", "),
				col_alias = NA_character_,
				category = "Context",
				rule = "CTX_POS_05",
				type = "WARNING",
				message = ifelse(
					is.infinite(speed_fails$speed_knots),
					paste0(
						"Different positions have the same event time; previous Excel row ",
						speed_fails$previous_i + 7L
					),
					paste0(
						"Position implies a vessel speed of ",
						round(speed_fails$speed_knots, 1),
						" knots since Excel row ",
						speed_fails$previous_i + 7L
					)
				),
				excel_row = excel_row[speed_fails$i]
			))
		}
	}

	### CTX_SET_01: more than two fishing sets per vessel and day
	fishing_sets <- data.table(
		i = seq_len(context_n),
		vessel = vessel,
		event_date = event_date,
		event_datetime = event_datetime,
		df_activity = df_activity
	)[
		df_activity == "VF" & !is.na(event_date) &
			!is.na(vessel) & nzchar(vessel)
	]
	setorder(fishing_sets, vessel, event_date, event_datetime, i)
	fishing_sets[, c("set_number", "sets_per_day") := .(
		seq_len(.N),
		.N
	), by = .(vessel, event_date)]
	set_fails <- fishing_sets[set_number > max_sets_per_day]
	if (nrow(set_fails)) {
		ee <- rbind(ee, data.table(
			i = set_fails$i,
			j = NA_integer_,
			row = paste("Row", set_fails$i),
			col = "df_activity",
			col_alias = NA_character_,
			category = "Context",
			rule = "CTX_SET_01",
			type = "WARNING",
			message = paste0(
				set_fails$sets_per_day,
				" fishing sets were reported for this vessel and date"
			),
			excel_row = excel_row[set_fails$i]
		))
	}

	### CTX_CATCH_01: fishing activity without positive catch
	idx <- which(df_activity == "VF" & !has_catch)
	if (length(idx)) {
		ee <- rbind(ee, data.table(
			i = idx,
			j = NA_integer_,
			row = paste("Row", idx),
			col = "df_activity, catch",
			col_alias = NA_character_,
			category = "Context",
			rule = "CTX_CATCH_01",
			type = "WARNING",
			message = "Fishing activity is reported without positive catch",
			excel_row = excel_row[idx]
		))
	}

	### CTX_BUOY_03: buoy position reported when no buoy is present
	idx <- which(buoy_present == "FALSE" & buoy_position == "TRUE")
	if (length(idx)) {
		ee <- rbind(ee, data.table(
			i = idx,
			j = NA_integer_,
			row = paste("Row", idx),
			col = "buoy_present, buoy_position",
			col_alias = NA_character_,
			category = "Context",
			rule = "CTX_BUOY_03",
			type = "ERROR",
			message = "Buoy position cannot be known when no buoy is present",
			excel_row = excel_row[idx]
		))
	}

	### CTX_DFAD_04: positive catch without fishing activity
	idx <- which(has_catch & (is.na(df_activity) | df_activity != "VF"))
	if (length(idx)) {
		ee <- rbind(ee, data.table(
			i = idx,
			j = NA_integer_,
			row = paste("Row", idx),
			col = "df_activity, catch",
			col_alias = NA_character_,
			category = "Context",
			rule = "CTX_DFAD_04",
			type = "ERROR",
			message = "Positive catch is reported without a fishing activity (VF)",
			excel_row = excel_row[idx]
		))
	}

	setorder(ee, excel_row, rule)






	############### assemble validation result
	metadata_findings <- as.data.table(copy(aa))
	metadata_cells <- map$cell[match(metadata_findings$col, map$field)]
	metadata_findings[, `:=`(
		section = "metadata",
		sheet = "Metadata",
		field = col,
		excel_row = NA_integer_,
		excel_col = NA_integer_,
		excel_cell = metadata_cells
	)]

	dat1_findings <- as.data.table(copy(bb))
	dat1_excel_row <- ifelse(is.na(dat1_findings$i), NA_integer_, dat1_findings$i + 7L)
	dat1_excel_col <- match(dat1_findings$col, dat1_names) + 1L
	dat1_cells <- rep(NA_character_, nrow(dat1_findings))
	idx <- which(!is.na(dat1_excel_row) & !is.na(dat1_excel_col))
	if (length(idx)) {
		dat1_cells[idx] <- paste0(
			openxlsx2::int2col(dat1_excel_col[idx]),
			dat1_excel_row[idx]
		)
	}
	dat1_findings[, `:=`(
		section = "dat1",
		sheet = "Data",
		field = col,
		excel_row = dat1_excel_row,
		excel_col = dat1_excel_col,
		excel_cell = dat1_cells
	)]

	header_findings <- as.data.table(copy(cc))
	header_excel_row <- unname(c(
		spp = 4L,
		fate = 5L,
		raising = 6L,
		unit = 7L
	)[header_findings$col])
	header_excel_col <- ifelse(is.na(header_findings$i), NA_integer_, header_findings$i + catch_col_offset)
	header_cells <- rep(NA_character_, nrow(header_findings))
	idx <- which(!is.na(header_excel_row) & !is.na(header_excel_col))
	if (length(idx)) {
		header_cells[idx] <- paste0(
			openxlsx2::int2col(header_excel_col[idx]),
			header_excel_row[idx]
		)
	}
	header_findings[, `:=`(
		section = "header",
		sheet = "Data",
		field = col,
		excel_row = header_excel_row,
		excel_col = header_excel_col,
		excel_cell = header_cells
	)]

	catch_findings <- as.data.table(copy(dd))
	catch_excel_row <- if (nrow(catch_findings)) {
		used_rows[catch_findings$i] + 7L
	} else {
		integer(0)
	}
	catch_excel_col <- match(catch_findings$col, dn) + catch_col_offset
	catch_cells <- rep(NA_character_, nrow(catch_findings))
	idx <- which(!is.na(catch_excel_row) & !is.na(catch_excel_col))
	if (length(idx)) {
		catch_cells[idx] <- paste0(
			openxlsx2::int2col(catch_excel_col[idx]),
			catch_excel_row[idx]
		)
	}
	catch_findings[, `:=`(
		section = "dat2",
		sheet = "Data",
		field = col,
		excel_row = catch_excel_row,
		excel_col = catch_excel_col,
		excel_cell = catch_cells
	)]

	context_findings <- as.data.table(copy(ee))
	context_findings[, `:=`(
		section = "context",
		sheet = "Data",
		field = col,
		excel_col = NA_integer_,
		excel_cell = NA_character_
	)]

	duplicate_findings <- data.table(
		section = "header",
		sheet = "Data",
		type = "ERROR",
		rule = "DUPLICATE_CATCH_HEADER",
		category = "Duplicates",
		field = dn[duplicate_dn_cols],
		excel_row = NA_integer_,
		excel_col = duplicate_dn_cols + catch_col_offset,
		excel_cell = paste0(
			openxlsx2::int2col(duplicate_dn_cols + catch_col_offset),
			"4:",
			openxlsx2::int2col(duplicate_dn_cols + catch_col_offset),
			"7"
		),
		message = paste0(
			"Duplicate catch header '",
			dn[duplicate_dn_cols],
			"'"
		)
	)

	empty_col_idx <- which(empty_cols)
	empty_column_findings <- data.table(
		section = "dat2",
		sheet = "Data",
		type = "ERROR",
		rule = "EMPTY_CATCH_COLUMN",
		category = "Data content",
		field = names(empty_cols)[empty_col_idx],
		excel_row = NA_integer_,
		excel_col = empty_col_idx + catch_col_offset,
		excel_cell = paste0(
			openxlsx2::int2col(empty_col_idx + catch_col_offset),
			"8:",
			openxlsx2::int2col(empty_col_idx + catch_col_offset),
			nrow(dat2) + 7L
		),
		message = "Catch column contains no reported values"
	)

		duplicate_data <- cbind(
		copy(context_dat1),
		copy(context_dat2)
	)
	setnames(
		duplicate_data,
		make.unique(names(duplicate_data), sep = "__")
	)
		duplicate_columns <- copy(names(duplicate_data))
	duplicate_data[, validation_i := .I]
	duplicate_data[, duplicate_group := .GRP, by = duplicate_columns]
	duplicate_row_pairs <- duplicate_data[, {
		if (.N > 1L) {
			.(
				original_i = validation_i[1L],
				duplicate_i = validation_i[-1L]
			)
		} else {
			NULL
		}
	}, by = duplicate_group]

	duplicate_row_findings <- data.table(
		section = "data",
		sheet = "Data",
		type = "ERROR",
		rule = "DUPLICATE_DATA_ROW",
		category = "Duplicates",
		field = "entire row",
		excel_row = duplicate_row_pairs$duplicate_i + 7L,
		excel_col = NA_integer_,
		excel_cell = paste0(
			"B",
			duplicate_row_pairs$duplicate_i + 7L,
			":",
			openxlsx2::int2col(catch_col_offset + ncol(context_dat2)),
			duplicate_row_pairs$duplicate_i + 7L
		),
		message = paste0(
			"Excel row ",
			duplicate_row_pairs$duplicate_i + 7L,
			" duplicates Excel row ",
			duplicate_row_pairs$original_i + 7L
		)
	)

	finding_columns <- c(
		"section",
		"sheet",
		"type",
		"rule",
		"category",
		"field",
		"excel_row",
		"excel_col",
		"excel_cell",
		"message"
	)
	
	findings <- rbindlist(
		list(
			metadata_findings[, ..finding_columns],
			dat1_findings[, ..finding_columns],
			header_findings[, ..finding_columns],
			catch_findings[, ..finding_columns],
			context_findings[, ..finding_columns],
			duplicate_findings[, ..finding_columns],
			empty_column_findings[, ..finding_columns],
						duplicate_row_findings[, ..finding_columns]
		),
		use.names = TRUE,
		fill = TRUE
	)

	findings[, type := toupper(type)]
	findings[, severity_order := match(type, c("ERROR", "WARNING", "NOTE"))]
	setorder(findings, severity_order, section, excel_row, excel_col)
	findings[, severity_order := NULL]

	validation_summary <- data.table(
		type = c("ERROR", "WARNING", "NOTE")
	)
	validation_summary[, n := vapply(
		type,
		function(severity) sum(findings$type == severity),
		integer(1)
	)]

	result <- list(
		file = basename(file),
		form = as.character(form_type[1, 1]),
		version = as.character(form_version[1, 1]),
		valid = !any(findings$type == "ERROR"),
		summary = validation_summary,
		findings = findings
	)

	if (plot && any(context_findings$rule == "CTX_POS_02")) {
		print(validator_catch_map(dat = context_dat1,	
							error_rows = context_dat1[context_findings[rule == "CTX_POS_02", i]]))
	}

	return(result)

}


