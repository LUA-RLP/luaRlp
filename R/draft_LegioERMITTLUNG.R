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

outfile = paste0(
  "O:/Abteilung Humanmedizin (AHM)/Referat 32/32_6/14_EpiDaten/LegioWasser/LegioWasserImport",
  format(Sys.time(), "%Y-%m-%d_%H-%M-%S"), ".xlsx")
  
  
  
  create_Legio_TW(out = outfile)


