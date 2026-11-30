# One row per patient: number of visits, means and minimums, and how many
# visits were flagged.
summarise_patients <- function(cbc) {
  cbc$anc <- anc(cbc$wbc, cbc$neut_pct)
  cbc$anaemic <- flag_anaemia(cbc$hgb, cbc$sex)
  cbc$neutropenic <- flag_neutropenia(cbc$anc)
  cbc$lymphopenic <- flag_lymphopenia(cbc$lymph)

  by_patient <- split(cbc, cbc$patient_id)
  rows <- lapply(by_patient, function(p) {
    data.frame(
      patient_id = p$patient_id[1],
      sex = p$sex[1],
      visits = nrow(p),
      mean_wbc_10e9_per_L = mean(p$wbc),
      min_hgb_g_per_L = min(p$hgb),
      mean_wbc = round(mean(p$wbc), 1),
      min_hgb = min(p$hgb),
      anaemic_visits = sum(p$anaemic),
      neutropenic_visits = sum(p$neutropenic),
      lymphopenic_visits = sum(p$lymphopenic)
    )
  })
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}
