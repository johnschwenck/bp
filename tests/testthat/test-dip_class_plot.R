test_that("dip_class_plot builds without length-1 aesthetic warnings", {
  old_opt <- options(lifecycle_verbosity = "quiet")
  on.exit(options(old_opt), add = TRUE)

  hypnos_proc <- suppressMessages(process_data(
    bp::bp_hypnos,
    sbp = "syst",
    dbp = "diast",
    date_time = "date.time",
    hr = "hr",
    pp = "PP",
    map = "MaP",
    rpp = "Rpp",
    id = "id",
    visit = "Visit",
    wake = "wake"
  ))

  p_all <- expect_no_warning(dip_class_plot(hypnos_proc))
  expect_s3_class(p_all, "ggplot")
  expect_no_warning(ggplot2::ggplot_build(p_all))

  p_subj <- expect_no_warning(dip_class_plot(hypnos_proc, subj = 70417))
  expect_s3_class(p_subj, "ggplot")
  expect_no_warning(ggplot2::ggplot_build(p_subj))
})

test_that("dip_class_plot handles single-row and non-VISIT datasets", {
  old_opt <- options(lifecycle_verbosity = "quiet")
  on.exit(options(old_opt), add = TRUE)

  hypnos_proc <- suppressMessages(process_data(
    bp::bp_hypnos,
    sbp = "syst",
    dbp = "diast",
    date_time = "date.time",
    hr = "hr",
    pp = "PP",
    map = "MaP",
    rpp = "Rpp",
    id = "id",
    visit = "Visit",
    wake = "wake"
  ))

  hypnos_single <- dplyr::filter(hypnos_proc, ID == "70417", VISIT == 1)
  p_single <- expect_no_warning(dip_class_plot(hypnos_single))
  expect_no_warning(ggplot2::ggplot_build(p_single))

  hypnos_lower_visit <- hypnos_proc
  names(hypnos_lower_visit)[names(hypnos_lower_visit) == "VISIT"] <- "visit"
  p_lower <- expect_no_warning(dip_class_plot(hypnos_lower_visit))
  expect_no_warning(ggplot2::ggplot_build(p_lower))

  jhs_proc <- suppressMessages(process_data(
    bp::bp_jhs,
    sbp = "Sys.mmHg.",
    dbp = "Dias.mmHg.",
    date_time = "DateTime",
    hr = "pulse.bpm."
  ))
  p_jhs <- expect_no_warning(dip_class_plot(jhs_proc))
  expect_no_warning(ggplot2::ggplot_build(p_jhs))
})
