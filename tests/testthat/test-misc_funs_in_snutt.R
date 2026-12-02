# ungdata_reshape_questions ----
testthat::test_that("ungdata_reshape_questions reshaper spørsmål og fjerner NA-svar", {
  
  data <- data.table::data.table(
    ID = 1:3,
    Q1 = c(1, NA, 3),
    Q2 = c(NA, 2, 4),
    ANNEN = c("A", "B", "C")
  )
  
  fd <- list(
    TAB1 = "SVAR",
    TAB3 = "SPORSMAL"
  )
  
  resultat <- ungdata_reshape_questions(
    data = data,
    questions = c("Q1", "Q2"),
    fd = fd
  )
  
  forventet <- data.table::data.table(
    ID = c(1L, 3L, 2L, 3L),
    ANNEN = c("A", "C", "B", "C"),
    SPORSMAL = c("Q1", "Q1", "Q2", "Q2"),
    SVAR = c(1, 3, 2, 4)
  )
  
  testthat::expect_equal(resultat, forventet)
  
  # Ingen rader med manglende svar skal beholdes
  testthat::expect_false(anyNA(resultat[["SVAR"]]))
  
  # Spørsmålene skal være omformet til TAB3
  testthat::expect_setequal(
    unique(resultat[["SPORSMAL"]]),
    c("Q1", "Q2")
  )
  
  # Øvrige kolonner skal beholdes
  testthat::expect_true(
    all(c("ID", "ANNEN") %in% names(resultat))
  )
})


testthat::test_that("ungdata_reshape_questions bruker filedescription fra parent.frame", {
  
  data <- data.table::data.table(
    ID = 1:3,
    Q1 = c(1, NA, 3),
    Q2 = c(NA, 2, 4)
  )
  
  filedescription <- list(
    TAB1 = "SVAR",
    TAB3 = "SPORSMAL"
  )
  
  resultat <- ungdata_reshape_questions(
    data = data,
    questions = c("Q1", "Q2")
  )
  
  testthat::expect_identical(
    nrow(resultat),
    4L
  )
  
  testthat::expect_false(
    anyNA(resultat[["SVAR"]])
  )
  
  testthat::expect_true(
    all(c("SVAR", "SPORSMAL") %in% names(resultat))
  )
})


testthat::test_that("ungdata_reshape_questions reshaper bare angitte spørsmål", {
  data <- data.table::data.table(ID = 1:2,
                                 Q1 = c(1, NA),
                                 Q2 = c(3, 4),
                                 Q3 = c(5, 6))
  
  fd <- list(TAB1 = "SVAR",TAB3 = "SPORSMAL")
  
  resultat <- ungdata_reshape_questions(data = data,
                                        questions = c("Q1", "Q2"),
                                        fd = fd)
  
  # Q3 skal ikke reshapes
  testthat::expect_true("Q3" %in% names(resultat))
  testthat::expect_false("Q1" %in% names(resultat))
  testthat::expect_false("Q2" %in% names(resultat))
  testthat::expect_setequal(unique(resultat[["SPORSMAL"]]),
                            c("Q1", "Q2"))
  testthat::expect_identical(nrow(resultat), 3L)
  testthat::expect_false(anyNA(resultat[["SVAR"]]))
})
