# Application Shiny : classification du diabète (données synthétiques)
library(shiny)
library(bslib)
library(DT)
library(ggplot2)
library(workflows)
library(parsnip)
library(recipes)
library(ranger)   # moteur du modèle retenu

source("R/helpers.R", encoding = "UTF-8", local = TRUE)

MODEL_PATH <- "models/final_workflow.rds"
if (!file.exists(MODEL_PATH)) {
  stop("Modèle introuvable : lancez d'abord source(\"train_model.R\").")
}
model      <- readRDS(MODEL_PATH)
model_name <- readLines("models/selected_model.txt")[1]
test_met   <- read.csv("models/test_metrics.csv")
test_pred  <- read.csv("models/test_predictions.csv")
ranking    <- read.csv("models/candidate_ranking.csv")
ref_data   <- read.csv("data/SynthDiabetes2_used.csv")

fmt <- function(x, d = 3) ifelse(is.na(x), "n/d", formatC(x, digits = d, format = "f", decimal.mark = ","))
dt_fr <- list(search = "Rechercher :", lengthMenu = "Afficher _MENU_ lignes",
              info = "_START_ à _END_ sur _TOTAL_", infoEmpty = "Aucune ligne",
              infoFiltered = "(filtré sur _MAX_)", zeroRecords = "Aucun résultat",
              paginate = list(previous = "Précédent", `next` = "Suivant"))

steps  <- c(pregnant = 1, glucose = 1, pressure = 1, triceps = 1, insulin = 1,
            mass = 0.1, pedigree = 0.01, age = 1)
ranges <- lapply(ref_data[PREDICTORS], range, na.rm = TRUE)

input_for <- function(v) {
  r <- ranges[[v]]
  numericInput(v, sprintf("%s [%s à %s]", VAR_LABELS[[v]], format(r[1]), format(r[2])),
               value = round(median(ref_data[[v]], na.rm = TRUE), 2),
               min = r[1], max = r[2], step = steps[[v]])
}

warning_box <- div(class = "alert alert-warning mb-3",
  strong("Démonstration pédagogique. "),
  "Données synthétiques : ne pas utiliser pour un diagnostic, un dépistage ou un traitement.")

ui <- page_navbar(
  title = "Classification du diabète",
  theme = bs_theme(version = 5, primary = "#1f5fae"),
  lang = "fr",
  fillable = FALSE,
  footer = div(class = "text-muted small p-3",
               "Abderrahman KAYOUH, SDBDIA3A, Machine Learning with R"),

  nav_panel("Prédiction",
    warning_box,
    layout_columns(col_widths = breakpoints(sm = 12, lg = c(7, 5)),
      card(
        card_header("Valeurs des prédicteurs"),
        do.call(layout_column_wrap, c(list(width = "240px"), unname(lapply(PREDICTORS, input_for)))),
        p(class = "text-muted small",
          "Entre crochets : étendue observée dans les données. Un champ vide est remplacé par la médiane d'entraînement."),
        sliderInput("threshold", "Seuil de décision (illustratif)", 0.05, 0.95, 0.50, 0.05),
        actionButton("run", "Lancer la prédiction", class = "btn-primary")
      ),
      card(card_header("Résultat"), uiOutput("result"))
    )
  ),

  nav_panel("Évaluation",
    p("Résultats sur le jeu de test (20 % des données), jamais utilisé pour le réglage ni la sélection."),
    layout_columns(col_widths = breakpoints(sm = 12, lg = c(4, 4, 4)),
      card(card_header("Métriques au seuil 0,50"), tableOutput("metrics")),
      card(card_header("Courbe ROC"), plotOutput("roc", height = "320px")),
      card(card_header("Selon le seuil choisi"),
           sliderInput("eval_threshold", "Seuil", 0.05, 0.95, 0.50, 0.05),
           tableOutput("confusion"), tableOutput("thr_metrics"))
    ),
    card(card_header("Prédictions sur le test"), DTOutput("predictions"))
  ),

  nav_panel("Modèle et données",
    layout_columns(col_widths = breakpoints(sm = 12, lg = c(6, 6)),
      card(card_header("Modèle retenu"),
           p(strong(model_name, .noWS = "after"), ", choisi pour sa ROC-AUC moyenne en validation croisée (5 plis, entraînement seul)."),
           p("Prétraitement : imputation par la médiane, retrait des variables constantes, normalisation."),
           tableOutput("ranking")),
      card(card_header("Données et limites"),
           p(code("mlbench::SynthDiabetes2"), " : 768 observations, 8 prédicteurs, cible pos / neg. ",
             "Jeu entièrement synthétique imitant la structure du jeu Pima."),
           tags$ul(
             tags$li("Aucune ligne ne correspond à une personne réelle."),
             tags$li("Pas de validation externe, clinique ou d'équité."),
             tags$li("Une probabilité du modèle n'est pas un risque médical établi."),
             tags$li("Insuline manquante dans plus de la moitié des lignes.")
           )))
  )
)

server <- function(input, output, session) {

  prediction <- eventReactive(input$run, {
    vals <- lapply(PREDICTORS, function(v) as.numeric(input[[v]]))
    names(vals) <- PREDICTORS
    n_missing <- sum(is.na(unlist(vals)))
    validate(need(n_missing < length(PREDICTORS), "Renseignez au moins une variable."),
             need(all(unlist(vals) >= 0, na.rm = TRUE), "Les valeurs doivent être positives."))
    outside <- PREDICTORS[vapply(PREDICTORS, function(v) {
      x <- vals[[v]]
      !is.na(x) && (x < ranges[[v]][1] || x > ranges[[v]][2])
    }, logical(1))]
    list(prob = predict(model, as.data.frame(vals), type = "prob")$.pred_pos,
         n_missing = n_missing, outside = outside)
  })

  output$result <- renderUI({
    if (input$run == 0) return(p(class = "text-muted", "Saisissez les valeurs puis lancez la prédiction."))
    res <- prediction()
    positive <- res$prob >= input$threshold
    tagList(
      p(class = "mb-0", "Probabilité estimée de la classe pos"),
      p(class = "display-5 fw-bold", id = "prob_value", paste(fmt(100 * res$prob, 1), "%")),
      p("Classe prédite : ",
        span(class = "badge fs-6",
             style = paste0("background-color:", if (positive) "#b3401a" else "#1f5fae"),
             if (positive) "pos" else "neg"),
        sprintf(" (seuil %s)", fmt(input$threshold, 2))),
      if (res$n_missing > 0) p(class = "small", res$n_missing, " valeur(s) vide(s), imputée(s) par la médiane."),
      if (length(res$outside) > 0) div(class = "alert alert-secondary small",
        "Hors de l'étendue des données, résultat peu fiable : ",
        paste0(paste(VAR_LABELS[res$outside], collapse = ", "), "."))
    )
  })

  output$metrics <- renderTable({
    noms <- c(roc_auc = "ROC-AUC", pr_auc = "PR-AUC", accuracy = "Accuracy",
              sensitivity = "Sensibilité", specificity = "Spécificité",
              precision = "Précision", f_meas = "F1", brier_class = "Brier (plus bas = mieux)")
    data.frame(Métrique = noms[test_met$metrique], Valeur = fmt(test_met$valeur), check.names = FALSE)
  })

  output$roc <- renderPlot({
    ord <- sort(unique(test_pred$.pred_pos), decreasing = TRUE)
    pts <- t(vapply(c(Inf, ord), function(s)
      metrics_at_threshold(test_pred$diabetes, test_pred$.pred_pos, s)[c("sensitivity", "specificity")],
      numeric(2)))
    cur <- metrics_at_threshold(test_pred$diabetes, test_pred$.pred_pos, input$eval_threshold)
    ggplot(data.frame(x = 1 - pts[, 2], y = pts[, 1]), aes(x, y)) +
      geom_abline(linetype = "dashed", colour = "grey60") +
      geom_path(colour = "#2a78d6", linewidth = 1) +
      annotate("point", x = 1 - cur[["specificity"]], y = cur[["sensitivity"]], colour = "#eb6834", size = 4) +
      coord_equal() +
      labs(x = "1 - spécificité", y = "Sensibilité", caption = "Point : seuil choisi") +
      theme_minimal(base_size = 13)
  }, alt = "Courbe ROC du modèle sur le jeu de test")

  output$confusion <- renderTable({
    pred <- ifelse(test_pred$.pred_pos >= input$eval_threshold, "pos", "neg")
    n <- function(p, v) sum(pred == p & test_pred$diabetes == v)
    data.frame(` ` = c("Prédit pos", "Prédit neg"), `Réel pos` = c(n("pos", "pos"), n("neg", "pos")),
               `Réel neg` = c(n("pos", "neg"), n("neg", "neg")), check.names = FALSE)
  })

  output$thr_metrics <- renderTable({
    m <- metrics_at_threshold(test_pred$diabetes, test_pred$.pred_pos, input$eval_threshold)
    data.frame(Métrique = c("Accuracy", "Sensibilité", "Spécificité", "Précision", "F1"),
               Valeur = fmt(unname(m)), check.names = FALSE)
  })

  output$predictions <- renderDT({
    datatable(transform(test_pred[, c("diabetes", ".pred_pos", ".pred_class")], .pred_pos = round(.pred_pos, 3)),
              colnames = c("Classe réelle", "Probabilité pos", "Classe prédite (0,50)"),
              rownames = FALSE, options = list(pageLength = 8, language = dt_fr))
  })

  output$ranking <- renderTable({
    data.frame(Rang = ranking$rang, Modèle = ranking$modele, `ROC-AUC (CV)` = fmt(ranking$roc_auc_cv),
               `Erreur std` = fmt(ranking$erreur_std), check.names = FALSE)
  })
}

shinyApp(ui, server)
