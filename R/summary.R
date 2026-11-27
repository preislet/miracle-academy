# One row per patient: number of visits, means and minimums, and how many
# visits were flagged. Uses aggregate() instead of a loop over patients.
summarise_patients <- function(cbc) {
  cbc$anc <- anc(cbc$wbc, cbc$neut_pct)
  cbc$anaemic <- flag_anaemia(cbc$hgb, cbc$sex[1])
  cbc$neutropenic <- flag_neutropenia(cbc$anc)
  cbc$visit <- 1

  counts <- aggregate(
    cbind(visits = visit, anaemic_visits = anaemic, neutropenic_visits = neutropenic) ~
      patient_id + sex,
    data = cbc, FUN = sum
  )
  wbc <- aggregate(cbind(mean_wbc = wbc) ~ patient_id, data = cbc, FUN = mean)
  hgb <- aggregate(cbind(min_hgb = hgb) ~ patient_id, data = cbc, FUN = min)

  out <- merge(merge(counts, wbc), hgb)
  out[, c("patient_id", "sex", "visits", "mean_wbc", "min_hgb",
          "anaemic_visits", "neutropenic_visits")]
}
