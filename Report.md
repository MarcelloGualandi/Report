# WORKFLOW

---
## Fase 1
Il lavoro è stato svolto effettuando una prima revisione documentale su proposal e report precedenti per identificare target ed indicatori. 
La fase successiva ha riguardato l'esplorazione di dataset e tabelle per capirne la costruzione e verificare eventuali refusi, valori mancanti o duplicati.

# Fase 2

Ho verificato il numero di allevatori coinvolti e la distribuzione delle schede di monitoraggio tra i partecipanti.

````r
# ---------- dataset dimensions ----------

cat("\nDATASET DIMENSIONS\n")

n_records <- nrow(wf)
n_participants <- n_distinct(wf$id)

tibble(
  records = n_records,
  participants = n_participants
)

````
