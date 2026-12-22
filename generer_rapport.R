# Génère le PDF à remettre. Exemple :
#   Rscript generer_rapport.R https://mon-app.share.connect.posit.cloud
lien <- commandArgs(trailingOnly = TRUE)
nom  <- "Abderrahman-KAYOUH_Mini-project_DIABETES CLASSIFICATION_SDBDIA3A_R"
produit <- rmarkdown::render(
  paste0(nom, ".Rmd"),
  params = list(lien_shiny = if (length(lien) > 0) lien[1] else ""),
  encoding = "UTF-8")
# rmarkdown remplace les espaces par des tirets : on rétablit le nom demandé
cible <- paste0(nom, ".pdf")
if (basename(produit) != cible) file.rename(produit, cible)
message("Rapport : ", cible)
