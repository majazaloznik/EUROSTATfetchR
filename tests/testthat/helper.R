library(dittodb)
# if you ever want to re-record the toc for the tests, but then you'l
# have to fix a bunch of tests as well, so maybe just leave it be and this
# is just here for the record.
# saveRDS(eurostat::get_eurostat_toc(), "tests/testthat/testdata/toc.rds")

test_toc <- function() readRDS(testthat::test_path("testdata", "toc.rds"))
