test_that("id conversion works", {
  bigid="9223372036854775806"
  big.json="[9223372036854775806]"
  big.json2="[9223372036854775806,9223372036854775806]"

  medid="223372036854775806"
  med.json="[223372036854775806]"

  expect_equal(as.character(id2json(bigid)),
               big.json)
  expect_equal(as.character(id2json(bit64::as.integer64(bigid))),
               big.json)
  expect_error(id2json(as.numeric(bigid)))
  expect_error(id2json(NA))
  expect_equal(as.character(id2json(medid)),
               med.json)
  expect_equal(as.character(id2json(bit64::as.integer64(medid))),
               med.json)
  expect_equal(as.character(id2json(as.factor(medid))),
               med.json)

  expect_equal(as.character(id2json(c(bigid, bigid))),
               big.json2)
  expect_equal(as.character(id2json(c(bigid, bigid), uniqueids=TRUE)),
               big.json)
  expect_equal(as.character(id2json(list(bigid, bigid))),
               big.json2)

  df=data.frame(bodyId=bigid)
  expect_equal(as.character(id2json(df)),
               big.json)
  expect_error(id2bit64(data.frame(id=bigid)))

  toobigid="9223372036854775807"
  expect_error(id2bit64(toobigid))
  # bit64 >= 4.8.0 turns this into NA
  expect_error(id2bit64("9223372036854775808"), "cope")
  expect_error(id2bit64(2^53), "character or bit64")
  expect_error(id2bit64(1.5), "whole number")
  expect_error(id2bit64(TRUE))
  expect_silent(expect_equal(id2char("DNp01"), NA_character_))
  expect_equal(id2char(c(1e5, 3e9)), c("100000", "3000000000"))
  expect_error(id2bit64(-1))
  expect_equal(id2bit64(c(1,NA)), bit64::as.integer64(c("1", NA)))
  expect_equal(id2bit64(c(1, NA, "")), bit64::as.integer64(c("1", NA, NA)))

  expect_equal(id2char(NULL), character(0))
  expect_equal(id2char(character(0)), character(0))
  expect_equal(id2char(logical(0)), character(0))
  expect_equal(id2char(numeric(0)), character(0))
  expect_equal(id2char(factor()), character(0))
  expect_equal(id2char(""), NA_character_)
  expect_equal(id2char(NA), NA_character_)

  expect_equal(neuprint_ids(bigid), bigid)
  expect_equal(neuprint_ids(1:4), as.character(1:4))
  expect_equal(neuprint_ids(factor(1:4)), as.character(1:4))
  expect_error(neuprint_ids(toobigid), 'cope')
  expect_error(neuprint_ids(-1))
  expect_error(neuprint_ids(numeric()))
  expect_equal(neuprint_ids(numeric(), mustWork = FALSE), character())
  expect_error(neuprint_ids(NA))
  expect_equal(neuprint_ids(NA, mustWork = F), NA_character_)
})

test_that("looks_like_bodyid handles non-id strings quietly", {
  expect_no_warning(expect_false(looks_like_bodyid("DNp01")))
  expect_no_warning(expect_false(looks_like_bodyid("type:DNp01")))
})

test_that("valid_id works", {
  expect_true(valid_id(1))
  expect_false(valid_id(NA))
  expect_false(valid_id(NULL))
  expect_false(valid_id(logical()))
  expect_false(valid_id(-1))
  toobigid="9223372036854775807"
  expect_false(valid_id(toobigid))
})


skip_if_offline()
skip_if(as.logical(Sys.getenv("SKIP_NP_SERVER_TESTS")))

test_that("neuprint_ids works", {
  expect_is(mbons <- neuprint_ids('MBON'), 'character')
  expect_true(all(neuprint_ids("!MBON01") %in% mbons))
  expect_equal(neuprint_ids("/MBON[0-9]+"),
               as.character(neuprint_search("type:MBON[0-9]+", meta=FALSE)))

  expect_error(neuprint_ids('rhubarb:.+'), "rhubarb.*doesn't.*exist")
})
