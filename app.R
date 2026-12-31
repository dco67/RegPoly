# ===========================================================================
# app.R — RegPoly : explorer la régression polynomiale
#
# Interface et logique réactive. Le moteur (génération, ajustement,
# comparaison, validation croisée, prédiction, mise en forme) est dans
# global.R.
# ===========================================================================

library(shiny)
library(shinyWidgets)
library(knitr)
library(kableExtra)
source("global.R", local = TRUE, encoding = "UTF-8")

options(knitr.kable.NA = "")

# Concatène sans espace parasite (htmltools insère des blancs entre enfants).
pp <- function(..., class = NULL, style = NULL) {
  morceaux <- vapply(list(...), function(z) if (is.null(z)) "" else paste(as.character(z), collapse = ""), character(1))
  p(class = class, style = style, HTML(paste0(morceaux, collapse = "")))
}

# Axes de graphique avec virgule décimale
axe_fr <- function(side, ...) {
  usr <- par("usr"); lim <- if (side %in% c(1, 3)) usr[1:2] else usr[3:4]
  at <- pretty(lim, n = 6); at <- at[at >= lim[1] & at <= lim[2]]
  dec <- max(0, -floor(log10(min(diff(at)))) )
  axis(side, at = at, labels = gsub("-", "−", formatC(at, format = "f", digits = dec, decimal.mark = ",")), las = 1, ...)
}

kpi <- function(label, valeur, note = NULL) div(class = "kpi-box", div(class = "kpi-label", label), div(class = "kpi-value", valeur),
                                               if (!is.null(note)) div(class = "kpi-note", note))
tableau <- function(df, titre = NULL, note = NULL, gras = NULL) {
  t <- kable(df, format = "html", caption = titre, row.names = FALSE, escape = FALSE, align = c("l", rep("r", ncol(df) - 1))) |>
    kable_styling(full_width = TRUE, bootstrap_options = c("striped", "hover", "condensed"))
  if (!is.null(gras)) t <- row_spec(t, gras, bold = TRUE, background = "#eef5fb")
  if (!is.null(note)) t <- footnote(t, general = note, general_title = "Note : ")
  HTML(t)
}

COULEURS <- c(train = "#3498db", valid = "#e74c3c", vraie = "gray30", ajust = "#c0392b", droite = "goldenrod3", lowess = "#27ae60")

details_panneau <- function(titre, fond, bord, ouvert, ...) {
  tags$details(open = if (ouvert) NA else NULL,
    style = paste0("background:", fond, "; border:1px solid ", bord, "; border-radius:6px; padding:8px 10px; margin-bottom:8px;"),
    tags$summary(style = "font-weight:bold; color:#2c3e50; cursor:pointer; margin-bottom:8px;", titre), ...)
}
curseur_coef <- function(id, label, valeur, cond) conditionalPanel(cond,
  sliderInput(id, label, min = -1, max = 1, step = 0.01, value = valeur))

# ── Interface ──────────────────────────────────────────────────────────────
ui <- fluidPage(
  # Lien vers le manuel
  div(class = "titre-et-manuel",
    tags$head(tags$style(HTML("
  a.lien-manuel { display: inline-block; padding: 8px 20px !important; border: 2px solid #0d6efd !important; border-radius: 8px !important;
    background: #fff !important; color: #0a58ca !important; font-size: 19px; font-weight: 600; line-height: 1.4; white-space: nowrap; text-decoration: none; }
  a.lien-manuel:hover, a.lien-manuel:focus { background: #0d6efd !important; color: #fff !important; }
  @media (max-width: 600px) { a.lien-manuel { padding: 6px 9px !important; font-size: 16px; } }
  .titre-et-manuel { display: flex; align-items: center; justify-content: space-between; gap: 20px; }
  .titre-et-manuel a.lien-manuel { margin-left: auto; }
  @media (max-width: 600px) { .titre-et-manuel { flex-wrap: wrap; row-gap: 0; } }
"))),
    titlePanel("RegPoly — modèles polynomiaux"),
    tags$a("📖 Manuel", class = "lien-manuel", target = "_blank", rel = "noopener",
      title = "Ouvrir le manuel : Régression polynomiale",
      href = "https://dcstats.org/RegPoly/")),
  withMathJax(),
  tags$head(
    tags$style(HTML("
      .kpi-box { background:#f8f9fa; border:1px solid #dee2e6; border-radius:8px; padding:10px 16px; text-align:center; margin-bottom:8px; }
      .kpi-label { font-size:12px; color:#666; letter-spacing:.02em; margin-bottom:4px; }
      .kpi-value { font-size:21px; font-weight:700; color:#2c3e50; }
      .kpi-note { font-size:11.5px; color:#777; margin-top:2px; }
      .lecture { background:#fbf6ea; border-left:4px solid #d7922a; padding:8px 12px; margin:8px 0 12px; font-size:14px; line-height:1.5; }
      .info-pop { font-size:12px; color:#555; background:#fff; border:1px dashed #c9d6e3; border-radius:4px; padding:4px 8px; margin-top:4px; }
      .regpoly-tables table { width:100% !important; }
      @media (max-width: 1100px) { .regpoly-coef-table, .regpoly-hierarch-table { width:100% !important; float:none !important; } .regpoly-hierarch-table { margin-top:18px; } }
      details > summary { list-style:none; }
      details > summary::-webkit-details-marker { display:none; }
      details > summary::before { content:'▶'; display:inline-block; width:18px; margin-right:4px; font-size:11px; transition:transform .15s ease; }
      details[open] > summary::before { transform:rotate(90deg); }
      body.intro-mode .regpoly-sidebar { display:none; }
      body.intro-mode .regpoly-main { width:100%; margin-left:0; }
    ")),
    tags$script(HTML("
      $(document).on('shiny:connected', function() {
        function maj(tab) { if (tab === 'Introduction') $('body').addClass('intro-mode'); else $('body').removeClass('intro-mode'); }
        maj($('#main_tab li.active a').data('value'));
        $('#main_tab a[data-toggle=\"tab\"]').on('shown.bs.tab', function(e) { maj($(e.target).data('value')); $(window).trigger('resize'); });
      });
    "))
  ),
  sidebarLayout(
    sidebarPanel(class = "regpoly-sidebar",
      selectInput("labo", "Charger un scénario du manuel", choices = c("— Aucun —" = "", names(LABOS)), width = "100%"),
      details_panneau("1. Modèle de la population", "#eef5fb", "#d6e4f0", TRUE,
        radioButtons("degree", "Degré de la vraie relation", choices = c("1" = 1, "2" = 2, "3" = 3, "4" = 4, "5" = 5), selected = 2, inline = TRUE),
        curseur_coef("linear_coef", "Coefficient linéaire β₁", 0.4, "input.degree >= 1"),
        curseur_coef("quadratic_coef", "Coefficient quadratique β₂", 0, "input.degree >= 2"),
        curseur_coef("cubic_coef", "Coefficient cubique β₃", 0, "input.degree >= 3"),
        curseur_coef("quartic_coef", "Coefficient quartique β₄", 0, "input.degree >= 4"),
        curseur_coef("quintic_coef", "Coefficient quintique β₅", 0, "input.degree >= 5"),
        uiOutput("info_population")),
      details_panneau("2. Échantillon simulé", "#f7f4ee", "#e5ddd0", TRUE,
        sliderInput("n_points", "Nombre d'observations", min = 10, max = 1000, value = 100, sep = ""),
        sliderInput("x_range", "Étendue de X", min = -10, max = 10, value = c(-3, 3), step = 0.5),
        sliderInput("Erreur", "Erreur aléatoire (σ relatif)", min = 0, max = 1, step = 0.01, value = 0.2),
        uiOutput("info_erreur"),
        fluidRow(
          column(5, numericInput("seed_val", "Graine", value = 0, min = 0, max = 99999, step = 1, width = "100%")),
          column(7, div(style = "padding-top:25px;",
            actionBttn("nouvel", "Nouvel échantillon", style = "stretch", color = "primary", icon = icon("dice"), size = "sm")))),
        uiOutput("info_graine"),
        fluidRow(
          column(6, actionBttn("generate", "Réinit.", style = "stretch", color = "danger", icon = icon("rotate-left"), size = "sm")),
          column(6, downloadBttn("downloadData", "Sauver", style = "stretch", color = "success", icon = icon("download"), size = "sm")))),
      details_panneau("3. Modèle ajusté", "#eef8f1", "#d5e8db", TRUE,
        selectInput("fit_degree", "Degré du modèle",
          choices = c("Linéaire — degré 1" = 1, "Quadratique — degré 2" = 2, "Cubique — degré 3" = 3, "Quartique — degré 4" = 4, "Quintique — degré 5" = 5), selected = 2),
        h6("Affichage", style = "font-weight:bold; margin-top:6px; margin-bottom:6px;"),
        fluidRow(
          column(6, checkboxInput("show_true_curve", "Vraie fonction", TRUE), checkboxInput("show_regression_curve", "Courbe ajustée", TRUE),
                    checkboxInput("show_lowess_curve", "LOWESS", FALSE)),
          column(6, checkboxInput("show_linear_curve", "Droite régr.", FALSE), checkboxInput("show_residuals", "Résidus", FALSE),
                    checkboxInput("show_validation", "Validation", FALSE))),
        conditionalPanel("input.show_lowess_curve", sliderInput("lowessF", "Lissage LOWESS", min = 0.1, max = 1, step = 0.1, value = 0.3)))
    ),
    mainPanel(class = "regpoly-main",
      tabsetPanel(id = "main_tab",
        tabPanel("Introduction", br(), uiOutput("introduction")),
        tabPanel("Application", br(),
          uiOutput("kpi_row"),
          conditionalPanel("input.show_validation", uiOutput("validation_diag")),
          plotOutput("poly_plot", height = "400px"),
          uiOutput("lecture_ajustement"),
          conditionalPanel("input.show_residuals",
            plotOutput("resid_plot", height = "260px"),
            div(style = "font-size:14px; color:#666; line-height:1.5; margin:-2px 0 10px;",
              "La courbe orange lisse les résidus. Une structure systématique marquée suggère que le modèle ne représente pas entièrement la relation entre X et Y.")),
          uiOutput("polynomial_equation"),
          fluidRow(class = "regpoly-tables",
            column(6, class = "regpoly-coef-table", uiOutput("regression_results")),
            column(6, class = "regpoly-hierarch-table", uiOutput("hierarch")))),
        tabPanel("Choix du degré", br(),
          h4("Comparer les cinq degrés sur le même échantillon"),
          p("Les cinq modèles (degrés 1 à 5) sont ajustés aux mêmes données d'entraînement. Le R² d'entraînement ne peut que croître avec le degré; les mesures hors échantillon (validation et validation croisée) indiquent si cette complexité se généralise."),
          plotOutput("degres_plot", height = "320px"),
          uiOutput("degres_lecture"),
          uiOutput("degres_table")),
        tabPanel("Prédiction", br(),
          h4("Prédiction pour une valeur de X"),
          p("Entrez une valeur de X pour obtenir la valeur prédite de Y avec ses intervalles de confiance et de prédiction."),
          fluidRow(
            column(4, numericInput("x_pred", "Valeur de X", value = 0, step = 0.1)),
            column(5, sliderInput("pred_alpha", "Niveau de confiance", min = 0.80, max = 0.99, value = 0.95, step = 0.01))),
          hr(),
          uiOutput("pred_result"),
          plotOutput("pred_plot", height = "400px"),
          uiOutput("pred_degres"),
          div(style = "font-size:14px; color:#666; margin-top:12px; line-height:1.5;",
            tags$b("Rappel : "), "l'intervalle de ", tags$b("confiance"), " (IC) porte sur la valeur moyenne de Y pour un X donné; il est plus étroit. ",
            "L'intervalle de ", tags$b("prédiction"), " (IP) porte sur une observation individuelle future; il est toujours plus large, car il inclut la variabilité résiduelle. ",
            "Les deux intervalles supposent que la forme du modèle est correcte."))
      )
    )
  )
)

# ── Serveur ────────────────────────────────────────────────────────────────
server <- function(input, output, session) {

  defauts <- function() {
    updateRadioButtons(session, "degree", selected = 2)
    for (id in c("quadratic_coef", "cubic_coef", "quartic_coef", "quintic_coef")) updateSliderInput(session, id, value = 0)
    updateSliderInput(session, "linear_coef", value = 0.4)
    updateSliderInput(session, "n_points", value = 100)
    updateSliderInput(session, "x_range", value = c(-3, 3))
    updateSliderInput(session, "Erreur", value = 0.2)
    updateNumericInput(session, "seed_val", value = 0)
    updateSelectInput(session, "fit_degree", selected = 2)
    updateCheckboxInput(session, "show_true_curve", value = TRUE)
    updateCheckboxInput(session, "show_regression_curve", value = TRUE)
    for (id in c("show_linear_curve", "show_lowess_curve", "show_residuals", "show_validation")) updateCheckboxInput(session, id, value = FALSE)
  }
  observeEvent(input$generate, { defauts(); updateSelectInput(session, "labo", selected = "") })

  # Graine : 0 = graine tirée au hasard une fois, puis conservée jusqu'au
  # prochain « Nouvel échantillon ». Basculer l'affichage ou la validation ne
  # change donc jamais les données.
  graine_hasard <- reactiveVal(sample.int(99999, 1))
  observeEvent(input$nouvel, {
    g <- sample.int(99999, 1)
    if (isTRUE(input$seed_val > 0)) updateNumericInput(session, "seed_val", value = g) else graine_hasard(g)
  })
  graine <- reactive({
    s <- suppressWarnings(as.integer(input$seed_val))
    if (length(s) == 1 && !is.na(s) && s > 0) s else graine_hasard()
  })
  output$info_graine <- renderUI({
    s <- suppressWarnings(as.integer(input$seed_val))
    div(style = "font-size:11.5px; color:#666; margin:-4px 0 8px; clear:both;",
      if (length(s) == 1 && !is.na(s) && s > 0) paste0("Graine fixe : ", s, ". Le même échantillon est reproduit à chaque calcul.")
      else paste0("Graine 0 : tirage au hasard (graine utilisée : ", graine(), "). Entrez ce nombre pour retrouver cet échantillon."))
  })

  # Scénarios du manuel
  observeEvent(input$labo, {
    req(nzchar(input$labo)); L <- LABOS[[input$labo]]
    updateRadioButtons(session, "degree", selected = L$degre)
    ids <- c("linear_coef", "quadratic_coef", "cubic_coef", "quartic_coef", "quintic_coef")
    for (k in seq_along(ids)) updateSliderInput(session, ids[k], value = L$b[k])
    updateSliderInput(session, "n_points", value = L$n)
    updateSliderInput(session, "x_range", value = L$x)
    updateSliderInput(session, "Erreur", value = L$erreur)
    updateNumericInput(session, "seed_val", value = L$graine)
    updateSelectInput(session, "fit_degree", selected = L$ajuste)
    showNotification(paste0(input$labo, " : paramètres chargés. Consultez le manuel pour les consignes."), type = "message", duration = 5)
  }, ignoreInit = TRUE)

  # ── Population, échantillon, partition ────────────────────────────────
  b_pop <- reactive(coefs_population(as.integer(input$degree), input$linear_coef, input$quadratic_coef,
                                     input$cubic_coef, input$quartic_coef, input$quintic_coef))
  donnees <- reactive({
    req(input$n_points, input$x_range, !is.null(input$Erreur))
    generer_donnees(input$n_points, b_pop(), input$Erreur, input$x_range[1], input$x_range[2], graine())
  })
  valides <- reactive({ n <- nrow(donnees()); if (isTRUE(input$show_validation)) partition(n, graine()) else rep(FALSE, n) })
  train <- reactive(donnees()[!valides(), ])
  valid <- reactive(donnees()[valides(), ])
  d_fit <- reactive(as.integer(input$fit_degree))
  modele <- reactive({
    validate(need(nrow(train()) > d_fit() + 1, "Trop peu d'observations d'entraînement pour ce degré : augmentez n."))
    ajuster(train(), d_fit())
  })

  output$info_population <- renderUI({
    b <- b_pop(); de <- degre_effectif(b); d <- as.integer(input$degree)
    termes <- paste0(fmt_n(b[seq_len(d)], 2), c("·X", "·X²", "·X³", "·X⁴", "·X⁵")[seq_len(d)], collapse = " + ")
    div(class = "info-pop",
      HTML(paste0("f(X) = ", gsub("\\+ −", "− ", termes))),
      if (de < d) div(style = "color:#b35900;", paste0("Le coefficient de degré ", d, " est nul : la relation est en fait de degré ", de, ".")))
  })
  output$info_erreur <- renderUI({
    div(style = "font-size:11.5px; color:#666; margin:-6px 0 8px;",
      HTML(paste0("Écart-type de l'erreur dans la population : σ = ", fmt_n(attr(donnees(), "sigma"), 3),
                  " (", fmt_n(input$Erreur, 2), " × l'écart-type de f(X) sur l'étendue de X).")))
  })

  # ── Indicateurs ───────────────────────────────────────────────────────
  output$kpi_row <- renderUI({
    s <- summary(modele()); sig <- attr(donnees(), "sigma")
    base <- list(column(4, kpi("R²", fmt_n(s$r.squared))), column(4, kpi("R² ajusté", fmt_n(s$adj.r.squared))),
                 column(4, kpi("Écart-type résiduel", fmt_n(s$sigma), paste0("σ vrai = ", fmt_n(sig)))))
    if (!isTRUE(input$show_validation)) return(do.call(fluidRow, base))
    r2v <- r2_hors_echantillon(modele(), train(), valid())
    fluidRow(column(3, kpi("R² entraînement", fmt_n(s$r.squared))), column(3, kpi("R² ajusté", fmt_n(s$adj.r.squared))),
             column(3, kpi("R² validation", fmt_n(r2v), paste0("écart Δ = ", fmt_n(s$r.squared - r2v)))),
             column(3, kpi("RMSE validation", fmt_n(rmse_hors_echantillon(modele(), valid())), paste0("σ vrai = ", fmt_n(sig)))))
  })

  output$validation_diag <- renderUI({
    req(isTRUE(input$show_validation))
    r2t <- summary(modele())$r.squared; r2v <- r2_hors_echantillon(modele(), train(), valid()); gap <- r2t - r2v
    nv <- nrow(valid())
    msg <- if (r2v < 0) list("danger", paste0("R² de validation négatif (", fmt_n(r2v), ") : sur ces ", nv, " observations réservées, le modèle prédit moins bien que la moyenne des données d'entraînement."))
      else if (gap >= 0.15) list("warning", paste0("Écart important entre entraînement et validation (Δ = ", fmt_n(gap), ") : le modèle s'ajuste nettement mieux aux données qui ont servi à l'estimer."))
      else if (gap >= 0.05) list("info", paste0("Écart modéré (Δ = ", fmt_n(gap), ") : la performance diminue quelque peu sur les données non utilisées pour l'ajustement."))
      else list("success", paste0("Performances proches (Δ = ", fmt_n(gap), ") : le modèle conserve une performance semblable sur les données réservées."))
    div(class = paste0("alert alert-", msg[[1]]), style = "margin-top:6px; font-size:13.5px;",
        msg[[2]], " ", tags$span(style = "color:#555;", paste0("(", nrow(train()), " observations d'entraînement, ", nv, " de validation; une autre partition donnerait d'autres valeurs : voir l'onglet Choix du degré.)")))
  })

  # ── Graphique principal ───────────────────────────────────────────────
  output$poly_plot <- renderPlot({
    df <- donnees(); v <- valides(); tr <- train(); d <- d_fit(); b <- b_pop()
    par(mar = c(4.2, 4.6, 3, 1))
    plot(df$x1, df$y, type = "n", xaxt = "n", yaxt = "n", xlab = "X", ylab = "Y",
         main = paste0("Vraie relation : degré ", as.integer(input$degree), " — modèle ajusté : degré ", d))
    axe_fr(1); axe_fr(2)
    points(df$x1[!v], df$y[!v], pch = 16, cex = 0.75, col = COULEURS["train"])
    if (any(v)) points(df$x1[v], df$y[v], pch = 1, cex = 0.95, lwd = 1.5, col = COULEURS["valid"])
    xs <- seq(min(df$x1), max(df$x1), length.out = 400)
    leg <- c(); col <- c(); lty <- c()
    if (input$show_true_curve) { lines(xs, vraie_fonction(xs, b), col = COULEURS["vraie"], lwd = 2, lty = 2); leg <- c(leg, "Vraie fonction"); col <- c(col, COULEURS["vraie"]); lty <- c(lty, 2) }
    if (input$show_regression_curve) { lines(xs, predict(modele(), newdata = data.frame(x1 = xs)), col = COULEURS["ajust"], lwd = 2.5); leg <- c(leg, paste0("Courbe ajustée (degré ", d, ")")); col <- c(col, COULEURS["ajust"]); lty <- c(lty, 1) }
    if (input$show_linear_curve) { abline(lm(y ~ x1, data = tr), col = COULEURS["droite"], lwd = 2); leg <- c(leg, "Droite de régression"); col <- c(col, COULEURS["droite"]); lty <- c(lty, 1) }
    if (input$show_lowess_curve) { lines(lowess(tr$x1, tr$y, f = input$lowessF), col = COULEURS["lowess"], lwd = 2); leg <- c(leg, "LOWESS"); col <- c(col, COULEURS["lowess"]); lty <- c(lty, 1) }
    if (any(v)) legend("bottomright", c("Entraînement", "Validation"), pch = c(16, 1), col = COULEURS[c("train", "valid")], cex = 0.85, bg = adjustcolor("white", .85), box.col = NA)
    if (length(leg)) legend("topleft", leg, col = col, lwd = 2, lty = lty, cex = 0.85, bg = adjustcolor("white", .85), box.col = NA)
  }, res = 100)

  output$lecture_ajustement <- renderUI({
    dv <- degre_effectif(b_pop()); d <- d_fit()
    txt <- if (d < dv) paste0("Le modèle ajusté (degré ", d, ") est <b>plus simple</b> que la relation de population (degré ", dv, ") : aucune valeur de ses coefficients ne peut reproduire toute la forme. Cherchez la structure manquante dans les résidus.")
      else if (d == dv) paste0("Le modèle ajusté a <b>le même degré</b> que la relation de population (", dv, ") : les écarts entre la courbe ajustée et la vraie fonction viennent de l'échantillon (erreur aléatoire, taille, étendue).")
      else paste0("Le modèle ajusté (degré ", d, ") est <b>plus complexe</b> que la relation de population (degré ", dv, ") : ses termes supplémentaires n'existent pas dans la population. Leur gain d'ajustement reflète surtout l'échantillon; vérifiez la validation et l'onglet Choix du degré.")
    div(class = "lecture", HTML(txt))
  })

  output$resid_plot <- renderPlot({
    m <- modele(); tr <- train(); e <- residuals(m); f <- fitted(m)
    par(mfrow = c(1, 2), mar = c(4.2, 4.6, 2.5, 1))
    for (k in 1:2) {
      x <- if (k == 1) f else tr$x1
      plot(x, e, type = "n", xaxt = "n", yaxt = "n", xlab = if (k == 1) "Valeurs ajustées" else "X", ylab = "Résidus",
           main = if (k == 1) "Résidus vs valeurs ajustées" else "Résidus vs X", cex.main = 1)
      axe_fr(1); axe_fr(2)
      points(x, e, pch = 16, cex = 0.7, col = if (k == 1) "#3498db88" else "#9b59b688")
      abline(h = 0, col = "red", lwd = 1.5, lty = 2)
      lines(lowess(x, e, 0.5), col = "orange", lwd = 2.5)
    }
  }, res = 100)

  output$polynomial_equation <- renderUI(withMathJax(
    div(style = "text-align:center; color:#c0392b; font-size:17px; margin:6px 0 10px;", paste0("$$", equation_tex(modele()), "$$"))))

  output$regression_results <- renderUI({
    m <- modele(); s <- summary(m)$coefficients; b <- c(0, b_pop())[seq_len(nrow(s))]
    df <- data.frame(Terme = NOMS_TERMES[seq_len(nrow(s))], `Estimation b` = fmt_n(s[, 1]), `Erreur type` = fmt_n(s[, 2]),
                     t = fmt_n(s[, 3], 2), p = fmt_p(s[, 4]), `Valeur vraie β` = fmt_n(b, 2), check.names = FALSE)
    tableau(df, paste0("Coefficients — modèle de degré ", d_fit()),
            note = "« Valeur vraie » : coefficient de la population (β₀ = 0), connu seulement parce que les données sont simulées.")
  })

  output$hierarch <- renderUI({
    cmp <- comparer_degres(train(), d_fit())
    df <- data.frame(`Degré du modèle` = cmp$nom, `R²` = fmt_n(cmp$R2), `R² ajusté` = fmt_n(cmp$R2aj), `Δ R²` = fmt_n(cmp$dR2),
                     `Δ F` = fmt_n(cmp$F, 2), `p (Δ F)` = fmt_p(cmp$p), check.names = FALSE)
    tableau(df, "Comparaison des degrés polynomiaux",
            note = paste0("Modèles ajustés sur ", nrow(train()), " observations. Chaque ligne ajoute un terme au modèle précédent : ΔR² mesure le gain de variance expliquée, ΔF teste si ce gain est statistiquement significatif."))
  })

  # ── Choix du degré ────────────────────────────────────────────────────
  comparaison <- reactive(comparer_degres(train(), DEGRE_MAX, if (isTRUE(input$show_validation)) valid() else NULL))
  vc <- reactive(validation_croisee(donnees(), graine()))
  output$degres_plot <- renderPlot({
    cmp <- comparaison(); v <- vc()
    series <- list(list(cmp$R2, "R² entraînement", "#2c3e50", 1, 16), list(cmp$R2aj, "R² ajusté", "#7f8c8d", 2, 1),
                   list(v[, "R2vc"], "R² validation croisée (10 plis)", "#27ae60", 1, 17))
    if (!is.null(cmp$R2val)) series <- c(series, list(list(cmp$R2val, "R² validation (20 %)", "#e74c3c", 3, 15)))
    yl <- range(unlist(lapply(series, `[[`, 1)), na.rm = TRUE); yl <- yl + c(-1, 1) * 0.08 * max(diff(yl), 0.05)
    par(mar = c(4.2, 4.6, 1, 1))
    plot(1:5, cmp$R2, type = "n", ylim = yl, xaxt = "n", yaxt = "n", xlab = "Degré du modèle ajusté", ylab = "R²")
    axis(1, at = 1:5, labels = paste0(1:5, "\n", NOMS_DEGRES), padj = 0.5, cex.axis = 0.85); axe_fr(2)
    abline(v = degre_effectif(b_pop()), col = "grey80", lwd = 8)
    for (s in series) lines(1:5, s[[1]], type = "b", col = s[[3]], lty = s[[4]], pch = s[[5]], lwd = 2)
    legend("bottomright", c(sapply(series, `[[`, 2), "Degré de la population"), col = c(sapply(series, `[[`, 3), "grey80"),
           lty = c(sapply(series, `[[`, 4), 1), lwd = c(rep(2, length(series)), 8), pch = c(sapply(series, `[[`, 5), NA),
           cex = 0.85, bg = adjustcolor("white", .9), box.col = NA)
  }, res = 100)
  output$degres_lecture <- renderUI({
    cmp <- comparaison(); v <- vc(); dv <- degre_effectif(b_pop())
    best_vc <- which.max(v[, "R2vc"]); best_aj <- which.max(cmp$R2aj)
    div(class = "lecture", HTML(paste0(
      "Le R² d'entraînement passe de ", fmt_n(cmp$R2[1]), " (degré 1) à ", fmt_n(cmp$R2[5]), " (degré 5) : il ne peut pas diminuer. ",
      "Le R² ajusté est maximal au degré <b>", best_aj, "</b>; le R² en validation croisée, au degré <b>", best_vc, "</b>",
      " (relation de population : degré ", dv, "). ",
      "Quand plusieurs degrés ont des performances hors échantillon très proches, le plus simple est généralement préférable.")))
  })
  output$degres_table <- renderUI({
    cmp <- comparaison(); v <- vc(); dv <- degre_effectif(b_pop())
    df <- data.frame(Degré = paste0(cmp$degre, " — ", cmp$nom, ifelse(cmp$degre == dv, " ◀ population", "")),
      `R²` = fmt_n(cmp$R2), `R² ajusté` = fmt_n(cmp$R2aj), `ET résiduel` = fmt_n(cmp$sigma), `Δ R²` = fmt_n(cmp$dR2), `Δ F` = fmt_n(cmp$F, 2), `p (Δ F)` = fmt_p(cmp$p),
      check.names = FALSE)
    if (!is.null(cmp$R2val)) df$`R² validation` <- fmt_n(cmp$R2val)
    df$`R² VC` <- fmt_n(v[, "R2vc"]); df$`RMSE VC` <- fmt_n(v[, "RMSEvc"])
    tableau(df, "Les cinq degrés sur le même échantillon", gras = if (dv >= 1) dv else NULL,
            note = paste0("Entraînement : ", nrow(train()), " observations. VC : validation croisée à 10 plis sur les ", nrow(donnees()),
                          " observations (chaque observation est prédite une fois par un modèle qui ne l'a pas vue). RMSE VC : erreur de prédiction typique, à comparer à σ vrai = ",
                          fmt_n(attr(donnees(), "sigma")), "."))
  })

  # ── Prédiction ────────────────────────────────────────────────────────
  x0 <- reactive({ x <- suppressWarnings(as.numeric(input$x_pred)); validate(need(length(x) == 1 && is.finite(x), "Entrez une valeur numérique de X.")); x })
  output$pred_result <- renderUI({
    pr <- predire(modele(), x0(), input$pred_alpha); tr <- train(); vrai <- vraie_fonction(x0(), b_pop())
    hors <- x0() < min(tr$x1) || x0() > max(tr$x1); niv <- fmt_pct(input$pred_alpha)
    dans <- vrai >= pr$ic_bas && vrai <= pr$ic_haut
    tagList(
      if (hors) div(class = "alert alert-warning", style = "font-size:15px;",
        HTML(paste0("⚠ X = ", fmt_n(x0(), 2), " est hors de l'étendue des données utilisées pour l'ajustement [", fmt_n(min(tr$x1), 2), " ; ", fmt_n(max(tr$x1), 2),
                    "] : il s'agit d'une <b>extrapolation</b>."))),
      fluidRow(
        column(3, kpi("Valeur prédite Ŷ", fmt_n(pr$fit))),
        column(3, kpi(paste("IC", niv), paste0("[", fmt_n(pr$ic_bas), " ; ", fmt_n(pr$ic_haut), "]"), paste0("largeur ", fmt_n(pr$ic_haut - pr$ic_bas)))),
        column(3, kpi(paste("IP", niv), paste0("[", fmt_n(pr$ip_bas), " ; ", fmt_n(pr$ip_haut), "]"), paste0("largeur ", fmt_n(pr$ip_haut - pr$ip_bas)))),
        column(3, kpi("Vraie moyenne E(Y | X)", fmt_n(vrai), if (dans) "dans l'IC" else "hors de l'IC"))),
      pp(style = "font-size:12.5px; color:#777; margin-top:-2px;",
         "La vraie moyenne n'est connue que parce que les données sont simulées : avec des données réelles, on ne dispose que de Ŷ et des intervalles.")
    )
  })
  output$pred_plot <- renderPlot({
    m <- modele(); tr <- train(); x <- x0(); niv <- input$pred_alpha
    lo <- min(min(tr$x1), x); hi <- max(max(tr$x1), x); mg <- max(0.05 * (hi - lo), 0.5)
    xs <- seq(lo - mg, hi + mg, length.out = 400)
    ic <- predict(m, newdata = data.frame(x1 = xs), interval = "confidence", level = niv)
    ip <- predict(m, newdata = data.frame(x1 = xs), interval = "prediction", level = niv)
    vraie <- vraie_fonction(xs, b_pop()); pr <- predire(m, x, niv)
    yl <- range(c(tr$y, ip[, 2:3], if (input$show_true_curve) vraie), na.rm = TRUE)
    par(mar = c(4.2, 4.6, 3, 1))
    plot(tr$x1, tr$y, type = "n", xlim = range(xs), ylim = yl, xaxt = "n", yaxt = "n", xlab = "X", ylab = "Y",
         main = paste0("Intervalles de confiance et de prédiction — degré ", d_fit()))
    axe_fr(1); axe_fr(2)
    rect(min(tr$x1), par("usr")[3], max(tr$x1), par("usr")[4], col = "#f4f6f8", border = NA)
    polygon(c(xs, rev(xs)), c(ip[, "lwr"], rev(ip[, "upr"])), col = "#e74c3c22", border = NA)
    polygon(c(xs, rev(xs)), c(ic[, "lwr"], rev(ic[, "upr"])), col = "#3498db55", border = NA)
    points(tr$x1, tr$y, pch = 16, cex = 0.6, col = "#3498db66")
    lines(xs, ic[, "fit"], col = COULEURS["ajust"], lwd = 2.5)
    if (input$show_true_curve) lines(xs, vraie, col = COULEURS["vraie"], lwd = 2, lty = 2)
    abline(v = range(tr$x1), col = "gray60", lty = 3); abline(v = x, col = "gray40", lty = 2)
    points(x, pr$fit, pch = 23, bg = "yellow", col = "black", cex = 2)
    if (input$show_true_curve) points(x, vraie_fonction(x, b_pop()), pch = 4, lwd = 2.5, cex = 1.6, col = "gray20")
    leg <- c("Données d'ajustement (zone grise)", "Courbe ajustée", paste("IC", fmt_pct(niv)), paste("IP", fmt_pct(niv)), "Valeur prédite")
    cols <- c("#3498db", COULEURS["ajust"], "#3498db", "#e74c3c", "black"); pchs <- c(16, NA, 15, 15, 23); ltys <- c(NA, 1, NA, NA, NA)
    if (input$show_true_curve) { leg <- c(leg, "Vraie fonction / vraie moyenne"); cols <- c(cols, "gray30"); pchs <- c(pchs, 4); ltys <- c(ltys, 2) }
    legend("topleft", leg, col = c(cols[1:2], "#3498db99", "#e74c3c55", cols[-(1:4)]), pch = pchs, lty = ltys, lwd = c(NA, 2.5, NA, NA, NA, 2)[seq_along(leg)],
           pt.cex = c(1, 1, 2, 2, 1.5, 1.4)[seq_along(leg)], pt.bg = c(NA, NA, NA, NA, "yellow", NA)[seq_along(leg)],
           cex = 0.82, bg = adjustcolor("white", .9), box.col = NA)
  }, res = 100)
  output$pred_degres <- renderUI({
    tr <- train(); x <- x0(); niv <- input$pred_alpha
    lignes <- lapply(seq_len(DEGRE_MAX), function(d) {
      if (nrow(tr) <= d + 1) return(NULL)
      pr <- predire(ajuster(tr, d), x, niv)
      data.frame(Degré = paste0(d, " — ", NOMS_DEGRES[d]), `Ŷ` = fmt_n(pr$fit), IC = paste0("[", fmt_n(pr$ic_bas), " ; ", fmt_n(pr$ic_haut), "]"),
                 IP = paste0("[", fmt_n(pr$ip_bas), " ; ", fmt_n(pr$ip_haut), "]"), check.names = FALSE)
    })
    df <- do.call(rbind, lignes)
    tableau(df, paste0("La même prédiction (X = ", fmt_n(x, 2), ") selon le degré du modèle"), gras = d_fit(),
            note = paste0("Vraie moyenne : E(Y | X) = ", fmt_n(vraie_fonction(x, b_pop())),
                          ". Dans l'étendue des données, les degrés raisonnables donnent des prédictions voisines; en extrapolation, ils peuvent diverger fortement."))
  })

  output$downloadData <- downloadHandler(
    filename = function() paste0("RegPoly_graine", graine(), "_", Sys.Date(), ".csv"),
    content = function(file) {
      df <- donnees(); df$partition <- ifelse(valides(), "validation", "entraînement")
      write.csv(df, file, row.names = FALSE, fileEncoding = "UTF-8")
    })

  # ── Introduction ──────────────────────────────────────────────────────
  output$introduction <- renderUI(withMathJax(div(style = "max-width:780px; line-height:1.7; font-size:14.5px;",
    h4("Modèles polynomiaux"),
    p("Un modèle polynomial étend la régression linéaire simple : la relation entre la variable dépendante \\(Y\\) et la variable indépendante \\(X\\) est représentée par un polynôme de degré \\(d\\) :"),
    p("$$Y = \\beta_0 + \\beta_1 X + \\beta_2 X^2 + \\cdots + \\beta_d X^d + \\varepsilon$$"),
    p("Bien que la relation entre \\(X\\) et \\(Y\\) soit courbe, le modèle reste linéaire dans ses paramètres \\(\\beta_k\\) : on l'estime par les moindres carrés, comme une régression linéaire multiple dont les prédicteurs sont \\(X, X^2, \\dots, X^d\\)."),
    hr(),
    h4("Interprétation des coefficients"),
    p("Les coefficients déterminent ensemble la forme de la courbe; les termes d'ordre supérieur modifient l'interprétation des termes d'ordre inférieur."),
    tags$ul(
      tags$li(HTML("<b>\\(\\beta_0\\)</b> : valeur moyenne de \\(Y\\) quand \\(X = 0\\).")),
      tags$li(HTML("<b>\\(\\beta_1\\)</b> : pente de la courbe en \\(X = 0\\) seulement; dès qu'il y a des termes d'ordre supérieur, la pente varie avec \\(X\\) : \\(\\beta_1 + 2\\beta_2X + 3\\beta_3X^2 + \\cdots\\)")),
      tags$li(HTML("<b>\\(\\beta_2\\)</b> : courbure; dans un modèle strictement quadratique, \\(\\beta_2 > 0\\) donne une parabole ouverte vers le haut, \\(\\beta_2 < 0\\) vers le bas.")),
      tags$li(HTML("<b>\\(\\beta_3\\) et au-delà</b> : formes plus complexes, avec davantage de changements de direction."))),
    p("Un polynôme de degré \\(d\\) présente au plus \\(d-1\\) points de retournement (maximums ou minimums locaux) et au plus \\(d-2\\) points d'inflexion."),
    hr(),
    h4("Choix du degré"),
    tags$ul(
      tags$li(HTML("<b>Sous-ajustement</b> : un degré trop faible ne peut pas représenter la structure; une partie de celle-ci reste visible dans les résidus.")),
      tags$li(HTML("<b>Surajustement</b> : un degré inutilement élevé adapte la courbe aux particularités de l'échantillon; l'ajustement aux données d'entraînement s'améliore sans gain comparable sur de nouvelles données."))),
    p("Le R² d'entraînement ne peut pas diminuer quand on ajoute un terme. Pour choisir le degré, on combine le R² ajusté, le gain \\(\\Delta R^2\\) et son test \\(\\Delta F\\), les résidus et les performances hors échantillon : validation sur 20 % des observations réservées et validation croisée à 10 plis (onglet ", tags$b("Choix du degré"), ")."),
    p("Un R² de validation négatif signifie que, sur les observations réservées, le modèle prédit moins bien que la simple moyenne des données d'entraînement."),
    hr(),
    h4("Intervalles de confiance et de prédiction"),
    tags$ul(
      tags$li(HTML("<b>Intervalle de confiance (IC)</b> : porte sur la <b>valeur moyenne</b> de \\(Y\\) pour un \\(X\\) donné.")),
      tags$li(HTML("<b>Intervalle de prédiction (IP)</b> : porte sur une <b>observation individuelle future</b>; il est toujours plus large, car il ajoute la variabilité résiduelle \\(\\sigma^2\\)."))),
    p("Pour un modèle de degré 1 :"),
    p("$$\\text{IC} : \\hat{y} \\pm t_{\\alpha/2}\\,\\hat{\\sigma} \\sqrt{\\frac{1}{n} + \\frac{(x-\\bar{x})^2}{\\sum(x_i-\\bar{x})^2}} \\qquad \\text{IP} : \\hat{y} \\pm t_{\\alpha/2}\\,\\hat{\\sigma} \\sqrt{1 + \\frac{1}{n} + \\frac{(x-\\bar{x})^2}{\\sum(x_i-\\bar{x})^2}}$$"),
    div(class = "alert alert-warning", style = "font-size:13.5px;", HTML("<b>⚠ Extrapolation</b> : prédire hors de l'étendue des données d'entraînement est risqué; un polynôme peut diverger rapidement au-delà des données, surtout pour les degrés élevés. Les intervalles supposent que la forme du modèle reste correcte, ce que les données ne permettent pas de vérifier.")),
    hr(),
    h4("Utilisation de l'application"),
    tags$ol(
      tags$li(HTML("<b>Modèle de la population</b> : choisissez le degré de la vraie relation et ses coefficients (β₀ = 0). La formule de f(X) s'affiche sous les curseurs.")),
      tags$li(HTML("<b>Échantillon simulé</b> : nombre d'observations, étendue de X (uniforme) et erreur. L'erreur est relative : son écart-type vaut <i>erreur × écart-type de f(X)</i> sur l'étendue choisie; sa valeur σ est affichée. Une graine fixe reproduit exactement l'échantillon; avec la graine 0, la graine tirée au hasard est affichée et reste la même jusqu'au prochain <b>Nouvel échantillon</b>.")),
      tags$li(HTML("<b>Modèle ajusté</b> : faites varier son degré sans toucher à la population ni à l'échantillon.")),
      tags$li(HTML("<b>Application</b> : courbe ajustée et vraie fonction, résidus, coefficients estimés comparés aux vrais, comparaison séquentielle des degrés.")),
      tags$li(HTML("<b>Validation</b> : 20 % des observations sont réservées (partition fixe pour une graine donnée) et ne servent pas à l'estimation.")),
      tags$li(HTML("<b>Choix du degré</b> : les cinq degrés comparés sur le même échantillon, avec la validation croisée.")),
      tags$li(HTML("<b>Prédiction</b> : valeur prédite, IC et IP, vraie moyenne, et la même prédiction selon les cinq degrés.")),
      tags$li(HTML("<b>Charger un scénario du manuel</b> (en haut du panneau) : règle d'un clic les paramètres des sept laboratoires guidés."))),
    hr(),
    div(style = "font-size:12px; color:#888;", tags$b("Référence : "), "James, G., Witten, D., Hastie, T. et Tibshirani, R. (2021). ",
        tags$em("An Introduction to Statistical Learning"), " (2e éd.). Springer. Chapitre 7 : Moving Beyond Linearity.")
  )))
}

shinyApp(ui, server)
