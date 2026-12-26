library(vibass)

ns <- asNamespace("vibass")
ns_objs <- as.list(ns, all.names = TRUE)

has_reactive <- vapply(ns_objs, inherits, logical(1L), "reactivevalues")
stopifnot(!any(has_reactive))

raw_ns <- serialize(ns_objs, NULL)
stopifnot(length(grepRaw("00new", raw_ns, fixed = TRUE)) == 0L)

shiny::testServer(shiny::shinyApp(shiny::fluidPage(), vibass:::p5IS_server), {
  session$setInputs(a0 = 1, b0 = 1, sampa0 = 1, sampb0 = 1, nsim = 100)
  tbl <- dist_summaries()
  stopifnot(is.data.frame(tbl), nrow(tbl) == 3L)
})

shiny::testServer(shiny::shinyApp(shiny::fluidPage(), vibass:::p5MH_server), {
  session$setInputs(
    a0 = 1,
    b0 = 1,
    samplingdist = "beta",
    sampa0 = 1,
    sampb0 = 1,
    initial = 0.5,
    thinning = 1,
    burnin = 100,
    nsim = 1000
  )
  tbl <- dist_summaries()
  stopifnot(is.data.frame(tbl), nrow(tbl) == 3L)
})
