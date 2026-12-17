## input
file_LIMS_Sal <- "O:/Abteilung Humanmedizin (AHM)/Referat 32/32_6/09_Kryokonservierung/Seq_Legio_LIMS.xlsx"

Sal <- readxl::read_xlsx(file_LIMS_Sal)


CoTb <- readxl::read_xlsx("O:/Abteilung Humanmedizin (AHM)/Referat 32/32_6/14_EpiDaten/Produktiv_Legionella_pneumophila.xlsx")


PN <- .read_PnNK(file_PnNK = "O:/Abteilung Humanmedizin (AHM)/Referat 32/32_6/06_WGS/Proben_nach_Nummernkreis.xlsx")

head(PN)

## "Sample ID" = "Labornummer"
## "InterneRef" = "Labornummer"
## "Epi Info"
## "Source Subtype",
## "Source Type"

Sal2 <- Sal |>
rename(
    "Einsender" = "Einsender",
    "Einsender_Ort" = "Ort",
    "Einsender_PLZ" = "PLZ",
    "Einsender_Str" = "Straße...13",
    "Entnahmestelle" = "Entnahmestelle",
    "Probenahme_Zeit" = "Probenahme  (Zeit)",
    "Probenahme_Datum" = "Probenahme  (Datum)",
    "Entnahmetemperatur" = "Entnahmetemperatur",
    "Konstante_Temperatur" = "Konstante Temperatur",
    "Gemeinde_Ent" = "Gemeinde",
    "Straße_Ent" = "Straße...9",
    "Name_Bad" = "Name des Bades",
    "Einrichtung" = "Einrichtung") |>
  mutate(
    Probenahme_Datum = as.Date(Probenahme_Datum),
    Probenahme_Zeit = hms::as_hms(Probenahme_Zeit)
    )

end <- left_join(Sal2, PN, by =c("Labornummer" = "Interne-Probennr."))


end <- end %>%
  relocate(`Sample ID` = `Seq-Nr`, .before = 1) |>
  drop_na(`Sample ID`)

# write_xlsx(foo, file_out)
