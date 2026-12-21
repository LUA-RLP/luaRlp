---
title: "QM_pipeline_evaluation"
output:
pdf_document:   
latex_engine: lualatex
vignette: >
  %\VignetteIndexEntry{QM_pipeline_evaluation}
  %\VignetteEngine{knitr::rmarkdown}
  %\VignetteEncoding{UTF-8}
---



# QM konforme (Re-)Evaluierung von Assemblies und Prüfmethoden

Dieses Dokument beschreibt das Vorgehen bei der (Re-)Evaluierung der bioinformatischen Prozessketten (sog. Pipelines). Dies ist relevant für die folgenden Anweisungen:

-   SOP P 32.6 0004 01_Assemblierung von „Short-Read“-Sequenzdaten zur Rekonstruktion von Bakteriengenomen

-   PRM 0 32.6 0003 01_Genotypisierung Salmonella enterica Genomsequenzdaten FASTA

-   PRM 0 32.6 0004 01_Genotypisierung E. coli

-   PRM 0 32.6 0005 01_Genotypisierung Listeria monocytogenes

-   PRM 0 32.6 0006 01_Genotypisierung Staph aureus

-   PRM 0 32.6 0007 01_Genotypisierung Legionella pneumophila

Das folgende Dokument beschreibt das Vorgehen zur Erstellung der Evaluierungsauswertung wie für die jeweiligen Anhänge "Beispielhafte Doku Prozessvalidierung.pdf" gefordert.

Rohdaten (fastq-Dateien) liegen schreibgeschützt auf dem Linux-Server des Instituts (SRVLDAP0008) und bilden die Grundlage für die Validierung. Wir laden hierfür in R zunächst das Paket `luaRlp`, außerdem benötigen wir zur hier beschriebenen Datenanalyse das Paket `dplyr`:


``` r
library(luaRlp)
library(dplyr)
#> Warning: Paket 'dplyr' wurde unter R Version 4.4.3 erstellt
#> 
#> Attache Paket: 'dplyr'
#> Die folgenden Objekte sind maskiert von 'package:stats':
#> 
#>     filter, lag
#> Die folgenden Objekte sind maskiert von 'package:base':
#> 
#>     intersect, setdiff, setequal, union
```

Wir werden im weiteren Verlauf die folgende Funktion nutzen:







