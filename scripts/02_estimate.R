prepared <- readRDS(prepared_data_file)
panel <- prepared$panel
mturk <- prepared$mturk

write_output <- \(x, name) saveRDS(x, file.path(derived_dir, name))

ids <- dplyr::bind_rows(identification(panel, id_items_2010, 2010), identification(mturk, id_items_2017, 2017))
ids |>
  dplyr::count(study, item, cue, code, answer = normalize_answer(answer), name = "responses") |>
  dplyr::arrange(item, code, dplyr::desc(responses)) |>
  write_output("open_answers.rds")
write_output(identification_shares(ids), "identification_shares.rds")
write_output(cue_effects(ids), "cue_effects.rds")

forms <- open_closed(panel)
dplyr::bind_rows(
  forms |>
    dplyr::summarise(
      n = dplyr::n(), correct = mean(correct), dk = mean(dk), corrected = mean(corrected),
      .by = c(study, item, form)
    ),
  purrr::map(c("correct", "corrected"), \(m) {
    dplyr::bind_rows(
      arm_contrast(forms, m, "form", c("open", "closed")),
      pooled_contrast(forms, m, "form", c("open", "closed"))
    ) |>
      dplyr::mutate(measure = m)
  }) |>
    purrr::list_rbind()
) |>
  write_output("open_closed.rds")

dplyr::bind_rows(probe_gains(mc_probe_2010(panel)), probe_gains(mc_probe_2017(mturk))) |>
  write_output("probe_gains.rds")

deficits <- dk_orientation(panel)
dplyr::bind_rows(
  deficits |>
    dplyr::summarise(
      n = dplyr::n(), correct = mean(correct), dk = mean(dk), corrected = mean(corrected),
      .by = c(study, item, dk_arm)
    ),
  purrr::map(c("correct", "dk", "corrected"), \(m) {
    dplyr::bind_rows(
      arm_contrast(deficits, m, "dk_arm", c("encouraging", "discouraging")),
      pooled_contrast(deficits, m, "dk_arm", c("encouraging", "discouraging"))
    ) |>
      dplyr::mutate(measure = m)
  }) |>
    purrr::list_rbind()
) |>
  write_output("dk_orientation.rds")

dplyr::bind_rows(mc_vs_scale_2010(panel), mc_vs_scale_2017(mturk)) |>
  mc_scale_summary() |>
  write_output("mc_vs_scale.rds")

write_output(reason_shares(reasons(mturk)), "reasons.rds")
write_output(feature_table(prepared$knowledge_items), "knowledge_item_features.rds")

write_output(summarise_anes_probe(prepared$anes), "anes_probe.rds")
naes <- if (is.null(prepared$naes)) {
  prepared$naes_summary
} else {
  attach_fielding(summarise_probe(prepared$naes))
}
write_output(naes, "naes_probe.rds")

dplyr::bind_rows(
  dplyr::count(panel, study, arm = "all"),
  dplyr::count(mturk, study, arm = "all")
) |>
  write_output("samples.rds")
