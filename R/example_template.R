# R/example_template.R
#
# Synthetic example facility list with canonical headers, offered as a download
# so trainees see the exact expected format. NOT real facility data — 25
# illustrative facilities all within a SINGLE district (Lusaka), with incidence
# spanning every zone, so the upload produces a meaningful within-district Voronoi
# tessellation. A copy is bundled at inst/extdata/example_facilities.csv.
#
# Coordinates were sampled inside the bundled Lusaka district polygon (seeded), so
# they all fall within the boundary.

make_example_template <- function() {
  lon <- c(28.46503, 28.47143, 28.28437, 28.35132, 28.24085, 28.40476, 28.33369,
           28.27555, 28.33499, 28.23591, 28.33865, 28.24201, 28.34991, 28.33059,
           28.41411, 28.31368, 28.39904, 28.26182, 28.37795, 28.31122, 28.32622,
           28.45726, 28.38605, 28.37998, 28.26455)
  lat <- c(-15.46733, -15.46407, -15.45138, -15.36552, -15.50709, -15.42296,
           -15.38345, -15.41020, -15.34080, -15.34607, -15.37914, -15.51464,
           -15.37273, -15.42296, -15.40649, -15.46105, -15.39080, -15.52703,
           -15.47425, -15.38546, -15.32219, -15.46742, -15.42280, -15.39729,
           -15.45372)
  n <- length(lon)

  catchment_pop <- round(seq(4000, 16000, length.out = n))
  # Target incidence (cases per 1,000) chosen to span all five zones.
  rate <- c(0, 0, 6, 15, 28, 44, 55, 80, 120, 160, 195, 210, 260, 330, 420,
            495, 520, 640, 780, 12, 72, 150, 310, 560, 33)
  total_cases <- ceiling(rate / 1000 * catchment_pop)

  tibble::tibble(
    org_unit_uid  = sprintf("EXAMPLE%04d", seq_len(n)),
    name          = sprintf("Example Health Facility %02d", seq_len(n)),
    lon           = lon,
    lat           = lat,
    total_cases   = total_cases,
    catchment_pop = catchment_pop,
    province      = "Lusaka",
    district      = "Lusaka",
    type          = rep(c("Health Post", "Rural Health Centre", "Urban Health Centre"),
                        length.out = n)
  )
}
