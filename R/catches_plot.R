validator_catch_map <- function(dat, error_rows){
	
	world <- ggplot2::map_data("world")
	
ggplot(data = world, aes(x = long, y = lat, group = group)) +
	geom_polygon(fill = "grey90", colour = "grey60", linewidth = 0.15) +
	geom_point(data = dat, aes(x = longitude, y = latitude), 
		colour = "grey30", size = 1, inherit.aes = FALSE) +
	geom_point(data = error_rows,aes(x = longitude, y = latitude),
		colour = "red",	size = 2.5,	inherit.aes = FALSE) + 
	labs(x = "Longitude", y = "Latitude", 
		title = "Reported fishing positions",	subtitle = "Red points fall outside the IOTC area") +
	theme_minimal()

}

