## input
file_LIMS_Sal <- "O:/Abteilung Humanmedizin (AHM)/Referat 32/32_6/14_EpiDaten/LegioWasserLIMS/Seq_Legio_LIMS_ab2026.xlsx"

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
  
  
  
##  create_Legio_TW(out = outfile)
create_Legio_TW()


library(readxl)

# files <- sapply(c(
#   "O:/Abteilung Humanmedizin (AHM)/Referat 32/32_6/Legionella Project/LIMS_2_RIDOM/Referat_31/",
#   "O:/Abteilung Humanmedizin (AHM)/Referat 32/32_6/Legionella Project/LIMS_2_RIDOM/Referat_32/",
#   "O:/Abteilung Humanmedizin (AHM)/Referat 32/32_6/Legionella Project/LIMS_2_RIDOM/Referat_33/"
# ), list.files, pattern = "*.xls", full.names = TRUE) |>
#   unlist(use.names = FALSE)

# xl_list <- lapply(files, read_excel)
# common_colnames <- Reduce(intersect, lapply(xl_list, colnames))
# LIMS <- do.call(rbind, lapply(xl_list, function (x) x[, common_colnames]))

## water_out <- "O:/Abteilung Humanmedizin (AHM)/Referat 32/32_6/14_EpiDaten/LegioWasserLIMS/Seq_Legio_LIMS_ARCHIV_bis2026_pre.xlsx"

# writexl::write_xlsx(LIMS, )

RIDOM_ready_out <- "O:/Abteilung Humanmedizin (AHM)/Referat 32/32_6/14_EpiDaten/LegioWasserPnNK/Seq_Legio_LIMS_ARCHIV_bis2026_PnNK.xlsx"

create_Legio_TW(file_LIMS_Sal = water_out, out = RIDOM_ready_out)


