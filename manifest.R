# Écrit manifest.json (dépendances de l'application) pour Posit Connect Cloud
rsconnect::writeManifest(
  appPrimaryDoc = "app.R",
  appFiles = c("app.R", "R/helpers.R", "data/SynthDiabetes2_used.csv",
               file.path("models", c("final_workflow.rds", "selected_model.txt", "test_metrics.csv",
                                     "test_predictions.csv", "candidate_ranking.csv"))))
