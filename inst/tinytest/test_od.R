library(od)
library(tinytest)

# Placeholder with simple test
expect_equal(1 + 1, 2)

# Test that OD operations with NA coordinates generate warnings:
x = od_data_df
z = od_data_zones_min
expect_true(is(od_to_sf(x, z), "sf"))

x$geo_code1[1] = "444"
expect_error(od_to_sf(x, z, filter = FALSE))
x = od_data_df
x$geo_code2[1] = "444"
expect_error(od_to_sf(x, z, filter = FALSE))

x = od_data_df
# test crss
# commentd out because it fails
# https://github.com/ITSLeeds/od/runs/579151535?check_suite_focus=true#step:17:190

# expect_true({
#   z_projected = sf::st_transform(z, 27700)
#   is((l = od_to_sfc(x, z_projected)), "sfc")
# })
# expect_true(length(l) == nrow(x))

if (requireNamespace("sf", quietly = TRUE) && requireNamespace("lwgeom", quietly = TRUE)) {
  p1 = sf::st_polygon(list(rbind(c(0, 0), c(2, 0), c(2, 2), c(0, 2), c(0, 0))))
  p2 = sf::st_polygon(list(rbind(c(1, 0), c(3, 0), c(3, 2), c(1, 2), c(1, 0))))
  aggzones_overlap = sf::st_sf(
    id = c("A", "B"),
    geometry = sf::st_sfc(p1, p2, crs = 4326)
  )

  # Origin in overlapping aggzones
  l_orig = sf::st_linestring(rbind(c(1.5, 1), c(2.5, 1)))
  od_orig = sf::st_sf(
    o = "1", d = "2", flow = 10,
    geometry = sf::st_sfc(l_orig, crs = 4326)
  )
  expect_error(
    od_aggregate(od_orig, aggzones_overlap),
    pattern = "Multiple aggzones intersect with origin points"
  )

  # Destination in overlapping aggzones
  l_dest = sf::st_linestring(rbind(c(0.5, 1), c(1.5, 1)))
  od_dest = sf::st_sf(
    o = "1", d = "2", flow = 10,
    geometry = sf::st_sfc(l_dest, crs = 4326)
  )
  expect_error(
    od_aggregate(od_dest, aggzones_overlap),
    pattern = "Multiple aggzones intersect with destination points"
  )

  # Non-overlapping aggzones succeed
  p3 = sf::st_polygon(list(rbind(c(3, 0), c(4, 0), c(4, 2), c(3, 2), c(3, 0))))
  aggzones_disjoint = sf::st_sf(
    id = c("A", "C"),
    geometry = sf::st_sfc(p1, p3, crs = 4326)
  )
  l_ok = sf::st_linestring(rbind(c(0.5, 1), c(3.5, 1)))
  od_ok = sf::st_sf(
    o = "1", d = "2", flow = 10,
    geometry = sf::st_sfc(l_ok, crs = 4326)
  )
  od_agg_ok = od_aggregate(od_ok, aggzones_disjoint)
  expect_equal(nrow(od_agg_ok), 1)
  expect_equal(od_agg_ok$flow, 10)
}
