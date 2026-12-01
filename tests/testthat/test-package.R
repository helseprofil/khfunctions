testthat::test_that("khfunctions kan lastes", {
  testthat::expect_true(
    utils::packageVersion("khfunctions") >= "2.0.10.9000"
  )
  
  testthat::expect_true(
    is.function(khfunctions::LagFilgruppe)
  )
  
  testthat::expect_true(
    is.function(khfunctions::LagKUBE)
  )
})
