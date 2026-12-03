stics_version <- get_stics_versions_compat()$latest_version

workspace <- get_examples_path(file_type = "sti", stics_version = stics_version)
situations <- SticsRFiles::get_usms_list(file = file.path(
  workspace,
  "usms.xml"
))
sim <- SticsRFiles::get_sim(workspace = workspace, usm = situations)

test_that("cropr_simulation attribute is kept", {
  expect_s3_class(sim, "cropr_simulation")
})

test_that("cropr_simulation attribute is kept when subsetting", {
  expect_s3_class(sim[1], "cropr_simulation")
})

obs_path <- file.path(get_examples_path(file_type = "obs"), "mixed")
obs <- SticsRFiles::get_obs(obs_path, verbose = FALSE)

test_that("cropr_observation attribute is set and kept when subsetting", {
  expect_s3_class(obs, "cropr_observation")
  expect_s3_class(obs[1], "cropr_observation")
  expect_s3_class(obs[[1]], "data.frame")
})
