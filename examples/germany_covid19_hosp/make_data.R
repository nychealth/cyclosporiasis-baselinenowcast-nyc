# Writes the example's input: daily COVID-19 hospitalisations in Germany (all ages), from
# baselinenowcast's germany_covid19_hosp dataset, in the three columns nowcast.R reads
# (see "Data" in the main README). Run from the repository root:
#   Rscript examples/germany_covid19_hosp/make_data.R
library(data.table)
counts <- as.data.table(baselinenowcast::germany_covid19_hosp)[
  location == "DE" & age_group == "00+", .(reference_date, report_date, count)]
setorder(counts, reference_date, report_date)
fwrite(counts, file.path("examples", "germany_covid19_hosp", "germany_covid19_hosp_counts.csv"))
