test_that("numbers are written the way the manifest reader expects", {
    j <- volumr:::json_number
    expect_identical(j(-6), "-6.0")
    expect_identical(j(0), "0.0")
    expect_identical(j(250), "250.0")
    expect_identical(j(12.5), "12.5")
    expect_identical(j(36.29166793823242), "36.29166793823242")
    expect_identical(j(0.27051437096206454), "0.27051437096206454")
    expect_identical(j(1e-5), "1e-05")
    expect_identical(j(1e-4), "0.0001")
    expect_identical(j(1e16), "1e+16")
    expect_identical(j(1e15), "1000000000000000.0")
    expect_identical(j(15L), "15")
})

test_that("a double that reads back as itself is written with the fewest digits", {
    set.seed(4)
    for (x in c(runif(50, -1e3, 1e3), rnorm(50) * 1e-3))
        expect_identical(as.numeric(volumr:::json_number(x)), x)
})

test_that("the two layouts differ only in their spacing", {
    x <- list(a = 1L, b = c(1, 2), c = list(d = "s"))
    expect_identical(volumr:::to_json(x),
                     "{\"a\":1,\"b\":[1.0,2.0],\"c\":{\"d\":\"s\"}}")
    expect_identical(volumr:::to_json(x, indent = 1L),
                     "{\n \"a\": 1,\n \"b\": [\n  1.0,\n  2.0\n ],\n \"c\": {\n  \"d\": \"s\"\n }\n}")
})

test_that("a string with a quote or a backslash survives", {
    expect_identical(volumr:::json_string('a"b\\c'), "\"a\\\"b\\\\c\"")
})
