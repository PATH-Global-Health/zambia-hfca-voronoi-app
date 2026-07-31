source("R/voronoi.R")

district <- sf::st_sf(
  geo_province = "P", geo_district = "D",
  geometry = sf::st_sfc(sf::st_polygon(list(rbind(
    c(28, -16), c(30, -16), c(30, -14), c(28, -14), c(28, -16)
  ))), crs = 4326)
)
facilities <- data.frame(
  org_unit_uid = letters[1:4],
  x = c(28.1, 28.1001, 28.5, 28.8),
  y = c(-15.5, -15.5001, -15.5, -15.2),
  total_cases = 10, catchment_pop = 1000,
  geo_province = "P", geo_district = "D"
)

result <- create_voronoi(facilities, district)
district_m <- sf::st_transform(district, 3857)
result_m <- sf::st_transform(result, 3857)
uncovered <- suppressWarnings(sf::st_difference(
  sf::st_geometry(district_m), sf::st_union(sf::st_geometry(result_m))))
gap <- as.numeric(sum(sf::st_area(uncovered)) / sf::st_area(district_m))
owns_cell <- vapply(seq_len(nrow(result_m)), function(i) {
  uid <- result_m$org_unit_uid[[i]][1]
  j <- match(uid, facilities$org_unit_uid)
  point <- sf::st_sfc(sf::st_point(c(facilities$x[j], facilities$y[j])), crs = 4326) |>
    sf::st_transform(3857)
  lengths(sf::st_covered_by(point, result_m[i, ])) == 1
}, logical(1))

stopifnot(gap < 1e-8, all(owns_cell))
message("Voronoi coverage regression passed.")
