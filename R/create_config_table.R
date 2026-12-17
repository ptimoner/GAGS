cities_hulls <- st_read("/UGA/data/inputs/cities_iso.gpkg")
# Number of cities per task
cities_per_task <- 10

# Create task_id
cities_hulls$task_id <- ceiling(seq_len(nrow(cities_hulls)) / cities_per_task)

head(cities_hulls)
tail(cities_hulls)
length(unique(cities_hulls$task_id))
st_write(cities_hulls, "/UGA/data/inputs/cities_iso_task.gpkg", append = FALSE, delete_dsn = TRUE)
