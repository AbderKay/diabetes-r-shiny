# Classification du diabète avec R et Shiny

Mini-projet du cours *Machine Learning with R* (SDBDIA3A, Pr. Abdellah TAHIRI), par Abderrahman KAYOUH.

Comparaison de cinq algorithmes (régression logistique, arbre de décision, Random Forest, SVM-RBF, XGBoost) sur `mlbench::SynthDiabetes2`, puis application Shiny utilisant le modèle retenu.

## Structure

| Fichier | Rôle |
|---|---|
| `train_model.R` | Données, EDA, validation croisée, réglage, évaluation, sauvegarde |
| `app.R` | Application Shiny (Prédiction, Évaluation, Modèle et données) |
| `R/helpers.R` | Fonctions communes |
| `*.Rmd` / `*.pdf` | Rapport ; il exécute le code de `train_model.R` |
| `data/`, `models/` | Données, métriques, graphiques, modèle ajusté |

## Exécution

```r
install.packages(c("tidymodels", "mlbench", "ranger", "kernlab", "rpart", "xgboost",
                   "pROC", "shiny", "bslib", "DT", "rmarkdown", "rsconnect"))
source("train_model.R", encoding = "UTF-8")
shiny::runApp()
```

Graine : 2026. Versions : `models/sessionInfo.txt`.

## Avertissement

Données entièrement synthétiques, usage pédagogique uniquement. Ne pas utiliser pour un diagnostic, un dépistage ou un traitement.

## Rapport et déploiement

```r
source("manifest.R")   # met à jour manifest.json après un changement de l'app ou des packages
```

```
Rscript generer_rapport.R <lien-de-l-application>
```
