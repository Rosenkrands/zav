set.seed(1)
instance <- generate_2d_instance(no_of_points = 50)
solution <- solve_wkmeans(instance, no_of_centers = 4, nrep = 20)

test_that("weighted k-means gives every demand point a base", {
  expect_equal(nrow(solution$clusters), 4)
  expect_equal(nrow(solution$instance), 50)
  expect_false(anyNA(solution$instance$x.centroid))
})

test_that("the simulation runs with zones and with free flight", {
  for (flight in c("zoned", "free")) {
    result <- simulation(solution, flight = flight, LOS = 300)
    expect_gt(nrow(result$metrics[[1]]$distances), 0)
  }
})

test_that("the experiment results can be loaded", {
  results <- experiment_results()
  expect_equal(nrow(results$simulation), 1200)
})
