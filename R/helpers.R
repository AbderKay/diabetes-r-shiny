# Fonctions utilitaires partagées par train_model.R, le rapport Rmd et app.R

PREDICTORS <- c("pregnant", "glucose", "pressure", "triceps",
                "insulin", "mass", "pedigree", "age")

VAR_LABELS <- c(
  pregnant = "Nombre de grossesses",
  glucose  = "Glucose",
  pressure = "Pression diastolique (mm Hg)",
  triceps  = "Pli cutané triceps (mm)",
  insulin  = "Insuline à 2 h",
  mass     = "IMC (kg/m²)",
  pedigree = "Indice d'antécédents familiaux",
  age      = "Âge (années)"
)

CLASS_COLORS <- c(neg = "#2a78d6", pos = "#eb6834")

# Vérifie le schéma attendu et place "pos" en premier niveau :
# yardstick considère le premier niveau comme l'événement à détecter.
check_and_prepare <- function(df) {
  expected <- c(PREDICTORS, "diabetes")
  missing_cols <- setdiff(expected, names(df))
  if (length(missing_cols) > 0) {
    stop("Colonnes manquantes : ", paste(missing_cols, collapse = ", "))
  }
  if (!setequal(unique(as.character(df$diabetes)), c("pos", "neg"))) {
    stop("La cible 'diabetes' doit contenir uniquement 'pos' et 'neg'.")
  }
  df <- df[, expected]
  df[PREDICTORS] <- lapply(df[PREDICTORS], as.numeric)
  df$diabetes <- factor(as.character(df$diabetes), levels = c("pos", "neg"))
  df
}

# Métriques de classification pour un seuil donné
metrics_at_threshold <- function(truth, prob_pos, threshold = 0.5) {
  pred <- prob_pos >= threshold
  pos  <- truth == "pos"
  tp <- sum(pred & pos);  fp <- sum(pred & !pos)
  fn <- sum(!pred & pos); tn <- sum(!pred & !pos)
  ratio <- function(a, b) if (b == 0) NA_real_ else a / b
  c(accuracy    = (tp + tn) / length(pos),
    sensitivity = ratio(tp, tp + fn),
    specificity = ratio(tn, tn + fp),
    precision   = ratio(tp, tp + fp),
    f1          = ratio(2 * tp, 2 * tp + fp + fn))
}
