context("test grab")

## generate ssm obj as quickly as possible
## have to do this to avoid error when calling st_transform on platforms running
##  older GDAL versions (ellie is highly sub-sampled for this purpose)
xs <- fit_ssm(ellie, spdf=FALSE, model = "rw", time.step=72, 
              control = ssm_control(verbose = 0))

p <- grab(xs, what = "fitted", as_sf = TRUE)
test_that("p has s3 classes `sf`, `tbl_df`, `tbl`, `data.frame`", {
  expect_s3_class(p, c("sf","tbl_df","tbl","data.frame"))
})

p <- grab(xs, what = "predicted", as_sf = TRUE)
test_that("p has s3 classes `tbl_df`, `tbl`, `data.frame`", {
  expect_s3_class(p, c("sf","tbl_df","tbl","data.frame"))
})

p <- grab(xs, what = "predicted")
test_that("p has s3 classes `tbl_df`, `tbl`, `data.frame`", {
  expect_s3_class(p, c("tbl_df","tbl","data.frame"))
})

p <- grab(xs, what = "fitted")
test_that("p has s3 classes `tbl_df`, `tbl`, `data.frame`", {
  expect_s3_class(p, c("tbl_df","tbl","data.frame"))
})
## projected data supplied in m are returned in m; the SSM is fitted in km
prj.m <- "+proj=stere +lat_0=-90 +lat_ts=-71 +lon_0=0 +datum=WGS84 +units=m +no_defs"
e.m <- sf::st_transform(sf::st_as_sf(ellie, coords = c("lon", "lat"), crs = 4326), prj.m)
fm <- suppressMessages(fit_ssm(e.m, model = "crw", time.step = 24,
                               map = list(psi = factor(NA)),
                               control = ssm_control(verbose = 0)))

test_that("grab returns fits to projected data in m in the input crs, in m", {
  for (w in c("fitted", "predicted")) {
    p.m <- grab(fm, w, as_sf = TRUE)
    p.km <- grab(fm, w, as_sf = TRUE, units = "km")
    expect_equal(sf::st_crs(p.m), sf::st_crs(e.m))
    expect_true(grepl("+units=km", sf::st_crs(p.km)$proj4string, fixed = TRUE))
    expect_equal(unname(sf::st_coordinates(p.m)), 1000 * unname(sf::st_coordinates(p.km)),
                 tolerance = 1e-6)
    expect_equal(p.m$x.se, 1000 * p.km$x.se)
    expect_equal(p.m$u, 1000 * p.km$u)
    expect_equal(p.m$s, 1000 * p.km$s)
    t.m <- grab(fm, w)
    t.km <- grab(fm, w, units = "km")
    expect_equal(t.m$x, 1000 * t.km$x)
    expect_equal(t.m$lon, t.km$lon)
  }
  d.m <- grab(fm, "data", as_sf = TRUE)
  expect_equal(sf::st_crs(d.m), sf::st_crs(e.m))
})

test_that("grab output for longlat input stays in km", {
  p <- grab(xs, what = "predicted", as_sf = TRUE)
  expect_true(grepl("+units=km", sf::st_crs(p)$proj4string, fixed = TRUE))
  expect_equal(p, grab(xs, what = "predicted", as_sf = TRUE, units = "km"))
})

test_that("sim_post and map work on fits to projected data in m", {
  skip_on_cran()
  ps <- sim_post(fm, what = "predicted", reps = 2)
  expect_s3_class(ps, "sim_post")
  expect_s3_class(map(fm, what = "predicted", silent = TRUE), "ggplot")
})
