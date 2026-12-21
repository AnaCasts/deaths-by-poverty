# CKD-EPI 2021 creatinine equation, without race (Inker et al., NEJM 2021): eGFR in mL/min/1.73 m2
# from serum creatinine in mg/dL, age in years and sex "M" or "F"
egfr <- \(creatinina, edad, sexo) {
  mujer <- sexo == "F"
  k <- fifelse(mujer, 0.7, 0.9)
  a <- fifelse(mujer, -0.241, -0.302)
  142 * pmin(creatinina / k, 1)^a * pmax(creatinina / k, 1)^-1.2 * 0.9938^edad * fifelse(mujer, 1.012, 1)
}
