test_that("register_cluster and unregister_cluster stop workers and reset foreach backend", {
  before_conns <- nrow(showConnections())

  cl <- register_cluster(2)
  expect_s3_class(cl, "cluster")
  expect_gt(nrow(showConnections()), before_conns)

  expect_invisible(unregister_cluster(cl))
  expect_equal(nrow(showConnections()), before_conns)
  expect_identical(foreach::getDoParName(), "doSEQ")
})

test_that("unregister_cluster warns when the cluster cannot be stopped", {
  cl <- register_cluster(2)
  parallel::stopCluster(cl)

  expect_warning(
    unregister_cluster(cl),
    "could not be stopped"
  )
  expect_identical(foreach::getDoParName(), "doSEQ")
})

test_that("unregister_cluster(NULL) resets foreach backend cleanly without error", {
  expect_no_error(unregister_cluster(NULL))
  expect_identical(foreach::getDoParName(), "doSEQ")
})
