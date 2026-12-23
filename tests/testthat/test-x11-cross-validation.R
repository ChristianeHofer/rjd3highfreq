test_that("CV defaults return ordered selection metadata", {
    series <- rjd3toolkit::ABS$X0.2.09.10.M
    result <- x11plus(series, 12, seas_s1 = "CrossValidation")
    cv <- result$cross_validation

    expect_named(cv, c("cvTable", "cvSelectedFilter", "cvFilterCandidates", "RMSE", "criterion"))
    expect_identical(cv$cvTable, "B3")
    expect_identical(cv$cvFilterCandidates, c("S3X3", "S3X5", "S3X9", "S3X15"))
    expect_type(cv$RMSE, "double")
    expect_length(cv$RMSE, 4)
    expect_true(all(is.finite(cv$RMSE)))
    expect_identical(cv$cvSelectedFilter, cv$cvFilterCandidates[which.min(cv$RMSE)])
    expect_identical(cv$criterion, "RMSE")
    expect_identical(result$parameters$cvFilterCandidates, "Default")
    expect_false("scoredArrayLength" %in% names(cv))
    expect_equal(nrow(result$decomposition), length(series))
})

test_that("CV defaults match decomposition and metadata reference values", {
    series <- rjd3toolkit::ABS$X0.2.09.10.M
    result <- x11plus(series, 12, seas_s1 = "CrossValidation")

    expect_equal(result$decomposition$series, as.numeric(series))
    expect_equal(tail(result$decomposition$sa, 5), c(
        1648.9019483279174, 1565.6240154724701, 1541.8790941052785,
        1524.5437391428582, 1547.9311234275449
    ), tolerance = 1e-9)
    expect_equal(tail(result$decomposition$t, 5), c(
        1543.1402517865274, 1544.9210603063843, 1545.4519055026528,
        1544.3425212599568, 1541.5393349318233
    ), tolerance = 1e-9)
    expect_equal(tail(result$decomposition$s, 5), c(
        0.92340239002325464, 0.92768122208555825, 1.0099365157445188,
        0.94815252779346371, 0.84183332208902062
    ), tolerance = 1e-9)
    expect_equal(tail(result$decomposition$i, 5), c(
        1.0685366715170233, 1.0134006556697337, 0.99768817691145661,
        0.98717979862333538, 1.0041463674334359
    ), tolerance = 1e-9)

    cv <- result$cross_validation
    expect_identical(cv$cvTable, "B3")
    expect_identical(cv$cvSelectedFilter, "S3X3")
    expect_identical(cv$cvFilterCandidates, c("S3X3", "S3X5", "S3X9", "S3X15"))
    expect_equal(cv$RMSE, c(
        0.036027295958101412, 0.036974863925475519,
        0.038877093887761768, 0.038239588388321151
    ), tolerance = 1e-9)
    expect_identical(cv$criterion, "RMSE")
})

test_that("Daily births with period 7 match CV reference values", {
    series <- as.numeric(rjd3toolkit::Births$births)
    result <- x11plus(series, period = 7, seas_s1 = "CrossValidation")

    expect_equal(result$decomposition$series, series)
    expect_equal(tail(result$decomposition$sa, 5), c(
        1711.007065814181, 1694.69431366292, 1762.6414908436473,
        1689.9565455546915, 1656.1270604152116
    ), tolerance = 1e-9)
    expect_equal(tail(result$decomposition$t, 5), c(
        1627.7805418459398, 1663.5594711996212, 1689.2044116253496,
        1702.648913696491, 1706.1318093396192
    ), tolerance = 1e-9)
    expect_equal(tail(result$decomposition$s, 5), c(
        1.060778787103567, 0.91225891745542509, 0.87198673580771713,
        0.99588359501136869, 1.0524554798126469
    ), tolerance = 1e-9)
    expect_equal(tail(result$decomposition$i, 5), c(
        1.0511288357543951, 1.0187157976629757, 1.0434743591201237,
        0.99254551655382428, 0.9706911572419703
    ), tolerance = 1e-9)

    cv <- result$cross_validation
    expect_identical(cv$cvTable, "B3")
    expect_identical(cv$cvSelectedFilter, "S3X15")
    expect_identical(cv$cvFilterCandidates, c("S3X3", "S3X5", "S3X9", "S3X15"))
    expect_equal(cv$RMSE, c(
        0.040871946763619764, 0.040331229949477417,
        0.039821855470309808, 0.039064866987049862
    ), tolerance = 1e-9)
    expect_identical(cv$criterion, "RMSE")
})

test_that("All CV tables and candidate groups work in the standard path", {
    groups <- list(
        Default = c("S3X3", "S3X5", "S3X9", "S3X15"),
        All = c("S3X1", "S3X3", "S3X5", "S3X9", "S3X15"),
        Short = c("S3X3", "S3X5", "S3X9")
    )
    for (table in c("B3", "B4", "B8", "C4", "C9", "D4", "D8", "D9")) {
        for (group in names(groups)) {
            result <- x11plus(
                rjd3toolkit::ABS$X0.2.09.10.M, 12, multiplicative = FALSE,
                seas_s0 = "CrossValidation", seas_s1 = "CrossValidation",
                cvTable = table, cvFilterCandidates = group
            )
            cv <- result$cross_validation
            expect_identical(cv$cvTable, table)
            expect_identical(cv$cvFilterCandidates, groups[[group]])
            expect_length(cv$RMSE, length(groups[[group]]))
            expect_true(all(is.finite(cv$RMSE)))
            expect_identical(cv$cvSelectedFilter, cv$cvFilterCandidates[which.min(cv$RMSE)])
        }
    }
})

test_that("Fixed filters retain their output and explicit initial filters are preserved", {
    series <- rjd3toolkit::ABS$X0.2.09.10.M
    fixed <- x11plus(series, 12)
    expect_false("cross_validation" %in% names(fixed))
    configured <- x11plus(series, 12, seas_s0 = "S3X1", seas_s1 = "CrossValidation")
    expect_identical(configured$parameters$seas_s0, "S3X1")
    expect_true("cross_validation" %in% names(configured))
})

test_that("Invalid CV settings are rejected", {
    series <- rjd3toolkit::ABS$X0.2.09.10.M
    expect_error(x11plus(series, 12.5, seas_s1 = "CrossValidation"), "integer period")
    expect_error(x11plus(series, Inf, seas_s1 = "CrossValidation"), "integer period")
    expect_error(x11plus(series, 12, seas_s0 = "CrossValidation"), "seas_s1 must be")
    expect_error(x11plus(series, 12, seas_s1 = "CrossValidation", cvTable = "B5"), "B3")
    expect_error(x11plus(series, 12, seas_s1 = "CrossValidation", cvFilterCandidates = "invalid"), "Default")
    expect_error(x11plus(series, 12, trend_coefs = list(1), cvTable = "B3"), "not supported with trend_coefs")
})
