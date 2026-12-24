test_that("exists() is translated", {
  memoise::forget(warn_exists)
  expect_warning(
    res <- translate_exists("MATCH (n:Neuron) WHERE exists(n.type) RETURN n.type"),
    "IS NOT NULL")
  expect_equal(res, "MATCH (n:Neuron) WHERE (n.type IS NOT NULL) RETURN n.type")

  # only warn once an hour
  expect_silent(res <- translate_exists("NOT exists(n.group) OR EXISTS ( s.`SMP(R)` )"))
  expect_equal(res, "NOT (n.group IS NOT NULL) OR (s.`SMP(R)` IS NOT NULL)")
})

test_that("other cypher is not changed", {
  memoise::forget(warn_exists)
  untouched=c(
    "MATCH (n:Neuron) WHERE n.type IS NOT NULL RETURN n",
    "WHERE exists((n)-[:ConnectsTo]->(:Neuron))",
    "WHERE EXISTS { (n)-[:ConnectsTo]->() }",
    # queries contain escaped quotes since they will be embedded in json
    "WHERE n.notes CONTAINS \\\"exists(n.type)\\\"",
    "WHERE n.notes = 'exists(n.type)'",
    "WHERE apoc.exists(n.type)")
  for(q in untouched)
    expect_silent(expect_equal(translate_exists(q), q))
  # apostrophe inside a double quoted string
  expect_warning(
    res <- translate_exists("WHERE n.type=\\\"(a'3a)\\\" AND exists(n.type)"))
  expect_equal(res, "WHERE n.type=\\\"(a'3a)\\\" AND (n.type IS NOT NULL)")
})

test_that("old exists() queries still work", {
  skip_if_offline()
  skip_if(as.logical(Sys.getenv("SKIP_NP_SERVER_TESTS")))
  dsnames=names(neuprint_datasets())
  for(prefix in c("hemibrain", "manc")) {
    ds=grep(paste0("^", prefix, ":"), dsnames, value = TRUE)
    if(length(ds)==0) next
    ds=ds[length(ds)]
    old=suppressWarnings(
      neuprint_ids("where:exists(n.somaLocation) AND n.pre>5000", dataset = ds))
    expect_equal(old, neuprint_ids("where:n.somaLocation IS NOT NULL AND n.pre>5000",
                                   dataset = ds), info = ds)
  }
})
