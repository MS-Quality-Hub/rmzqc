##
## Author: Chris Bielow
##

test_that("readMZQC and writeMZQC", {
  fp = system.file("testdata", "test.mzQC", package="rmzqc")
  fp
  mq = readMZQC(fp)
  f.mq = tempfile(pattern = "tmp", fileext = ".mzQC");
  writeMZQC(f.mq, mq)
  mq2 = readMZQC(f.mq)
  ## cannot compare mqQC objects. But JSON can...
  j.mq = jsonlite::toJSON(mq)
  j.mq2 = jsonlite::toJSON(mq2)

  expect_true(j.mq == j.mq2)
})


test_that("readMZQC and writeMZQC - 'unit' as single cvParameter or array survives a round-trip", {
  fp = system.file("testdata", "test.mzQC", package="rmzqc")
  u1 = list(accession = "UO:0000189", name = "count unit")
  u2 = list(accession = "UO:0000187", name = "percent")

  roundtrip = function(unit) {
    json_raw = jsonlite::read_json(fp)
    json_raw$mzQC$runQualities[[1]]$qualityMetrics[[1]]$unit = unit
    f.in = tempfile(pattern = "tmp", fileext = ".mzQC")
    writeLines(jsonlite::toJSON(json_raw, pretty = TRUE, auto_unbox = TRUE), f.in)
    f.out = tempfile(pattern = "tmp", fileext = ".mzQC")
    writeMZQC(f.out, readMZQC(f.in))
    expect_true(validateFromFile(f.out))
    out_json = jsonlite::read_json(f.out)
    ## a second read must give back the same units
    unit_obj = expect_no_warning(readMZQC(f.out))$runQualities[[1]]$qualityMetrics[[1]]$unit
    list(json = out_json$mzQC$runQualities[[1]]$qualityMetrics[[1]]$unit,
         accessions = sapply(unit_obj, function(u) u$accession))
  }

  ## single object: stays a single object
  r = roundtrip(u1)
  expect_equal(r$json, u1)
  expect_equal(r$accessions, "UO:0000189")

  ## 1-element array (as written by rmzqc <= 0.7.0): readable, written back as single object
  r = roundtrip(list(u1))
  expect_equal(r$json, u1)
  expect_equal(r$accessions, "UO:0000189")

  ## multi-element array: stays an array
  r = roundtrip(list(u1, u2))
  expect_equal(r$json, list(u1, u2))
  expect_equal(r$accessions, c("UO:0000189", "UO:0000187"))
})


test_that("readMZQC and writeMZQC - check for extra data in mzQC file and warn", {
  fp = system.file("testdata", "test.mzQC", package="rmzqc")
  fp
  json_raw = jsonlite::read_json(fp)
  ## add extra data, which is out-of-spec
  json_raw$mzQC$newData = list("one", 2)
  json_raw$mzQC$runQualities[[1]]$metadata$stuff = 1:5
  ## test the warning messages(see tests/thestthat/output_snaps/io_warns.md)
  testthat::verify_output(
    # Finds a path to tests/testthat
    testthat::test_path("output_snaps/io_warns.md"),
    readMZQCFromJSON(json_raw))
})
