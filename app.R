# Probabilistisch budgetteren
# Starten vanuit de projectmap:  Rscript -e 'shiny::runApp(".")'
# De bestanden in R/ worden door Shiny automatisch geladen.

library(shiny)
library(bslib)
library(DT)
library(ggplot2)

KLEUR_REEKS    <- "#257de0"   # verdeling / simulatie
KLEUR_KLASSIEK <- "#f47230"   # klassieke puntschatting
KLEUR_HULP     <- "#666666"   # hulplijnen (P50/P80/P90)

euro <- function(x, cijfers = 0) {
  ifelse(is.na(x), "–",
         ifelse(is.infinite(x), "∞",
                paste("€", formatC(x, format = "f", digits = cijfers,
                                        big.mark = ".", decimal.mark = ","))))
}
getal <- function(x, cijfers = 1) {
  ifelse(is.infinite(x), "∞",
         formatC(x, format = "f", digits = cijfers, big.mark = ".", decimal.mark = ","))
}

grafiek_thema <- theme_minimal(base_size = 13) +
  theme(panel.grid.minor = element_blank(),
        panel.grid.major.x = element_blank(),
        panel.grid.major.y = element_line(colour = "#ececec"),
        axis.text = element_text(colour = "#666666"),
        axis.title = element_text(colour = "#666666"))

# ---- UI -------------------------------------------------------------------------

numeriek <- function(id, label) numericInput(id, label, value = NA, min = 0, step = 0.5)

editor_ui <- tagList(
  textInput("ed_activiteit", "Activiteit"),
  radioButtons("ed_soort", "Soort regel", choices = SOORTEN),
  conditionalPanel("input.ed_soort == 'inspanning'",
    layout_columns(
      col_widths = c(7, 5),
      selectInput("ed_persoon", "Persoon", choices = HANDMATIG),
      conditionalPanel(
        "input.ed_persoon == 'Handmatig'",
        numericInput("ed_tarief_handmatig", "Dagtarief (€)", value = NA, min = 0, step = 50)
      )
    )),
  conditionalPanel("input.ed_soort == 'bedrag'",
    numericInput("ed_aantal", "Aantal (vast)", value = 1, min = 0, step = 1)),
  selectInput("ed_type", "Hoe wil je de onzekerheid opgeven?", choices = INVOERTYPES),
  conditionalPanel("input.ed_soort == 'inspanning'",
    p(class = "small text-muted mt-n2", "Inspanning in dagen.")),
  conditionalPanel("input.ed_soort == 'bedrag'",
    p(class = "small text-muted mt-n2", "Bedrag per stuk in euro\u2019s; het aantal wordt ermee vermenigvuldigd.")),
  conditionalPanel("input.ed_type == 'pert'",
    layout_columns(numeriek("ed_min", "Min"), numeriek("ed_modus", "Meest waarschijnlijk"),
                   numeriek("ed_max", "Max"))),
  conditionalPanel("input.ed_type == 'kwantielen'",
    layout_columns(numeriek("ed_p10", "P10"), numeriek("ed_p50", "P50"), numeriek("ed_p90", "P90")),
    numericInput("ed_bovengrens", "Bovengrens (optioneel)", value = NA, min = 0, step = 0.5)),
  conditionalPanel("input.ed_type == 'gemsd'",
    layout_columns(numeriek("ed_gemiddelde", "Gemiddelde"), numeriek("ed_sd", "Standaardafwijking"))),
  conditionalPanel("input.ed_type == 'vast'", numeriek("ed_waarde", "Waarde")),
  uiOutput("ed_meldingen"),
  plotOutput("ed_plot", height = "190px"),
  tableOutput("ed_kwantielen")
)

ui <- page_navbar(
  title = "Probabilistisch budgetteren",
  fillable = FALSE,
  theme = bs_theme(version = 5, primary = KLEUR_REEKS),
  nav_panel(
    "Begroting",
    layout_columns(
      col_widths = c(8, 4),
      card(
        card_header("Regels"),
        div(class = "d-flex flex-wrap gap-2 mb-2",
            actionButton("nieuwe_regel", "Nieuwe regel", icon = icon("plus"), class = "btn-primary btn-sm"),
            actionButton("verwijder_regel", "Verwijder regel", icon = icon("trash"), class = "btn-outline-danger btn-sm"),
            downloadButton("download_csv", "Opslaan als CSV", class = "btn-outline-secondary btn-sm"),
            div(style = "margin-bottom:-1rem",
                fileInput("upload_csv", NULL, accept = ".csv", buttonLabel = "CSV laden…",
                          placeholder = "", width = "220px"))),
        DTOutput("regels_tabel")
      ),
      card(
        card_header("Regel bewerken"),
        uiOutput("editor_leeg"),
        conditionalPanel("output.regel_geselecteerd", editor_ui)
      )
    ),
    card(
      card_header(div(class = "d-flex justify-content-between align-items-center w-100",
                      span("Projecttotaal"),
                      div(class = "d-flex align-items-center gap-2",
                          span("Trekkingen", class = "small text-muted"),
                          selectInput("n_trekkingen", NULL, width = "130px",
                                      choices = c("1.000" = 1000, "10.000" = 10000, "100.000" = 100000),
                                      selected = 10000)))),
      uiOutput("totaal_meldingen"),
      uiOutput("totaal_kerngetallen"),
      layout_columns(
        col_widths = c(6, 6),
        plotOutput("totaal_histogram", height = "300px"),
        plotOutput("totaal_scurve", height = "300px")
      ),
      h6("Bijdrage van elke regel aan de onzekerheid"),
      tableOutput("bijdrage_tabel")
    )
  ),
  nav_panel(
    "Tarieven",
    layout_columns(
      col_widths = c(7, 5),
      card(
        card_header("Personen en dagtarieven"),
        div(class = "d-flex flex-wrap gap-2 mb-2",
            downloadButton("download_tarieven", "Tarieven opslaan als CSV", class = "btn-outline-secondary btn-sm"),
            div(style = "margin-bottom:-1rem",
                fileInput("upload_tarieven", NULL, accept = ".csv", buttonLabel = "Tarieven laden…",
                          placeholder = "", width = "240px"))),
        DTOutput("personen_tabel"),
        p(class = "small text-muted mt-2",
          "De tarieven worden niet op de server bewaard. Sla ze op als CSV en laad ze bij een volgend bezoek.")),
      card(
        card_header("Persoon toevoegen of wijzigen"),
        textInput("p_naam", "Naam"),
        numericInput("p_tarief", "Dagtarief (€)", value = NA, min = 0, step = 50),
        div(class = "d-flex gap-2",
            actionButton("p_opslaan", "Opslaan", icon = icon("floppy-disk"), class = "btn-primary"),
            actionButton("p_verwijderen", "Verwijderen", icon = icon("trash"), class = "btn-outline-danger")),
        p(class = "small text-muted mt-3",
          "Selecteer een persoon in de tabel om die te wijzigen. Opslaan met een bestaande naam",
          "past het tarief aan; alle begrotingsregels van die persoon rekenen direct met het nieuwe tarief.")
      )
    )
  )
)

# ---- server -------------------------------------------------------------------------

server <- function(input, output, session) {
  con <- db_open()
  session$onSessionEnded(function() DBI::dbDisconnect(con))

  personen <- reactiveVal(db_personen(con))
  begroting <- reactiveVal(lege_regel(1L, persoon = db_personen(con)$naam[1] %||% HANDMATIG))
  volgend_id <- reactiveVal(2L)

  # --- regels-tabel -------------------------------------------------------------------
  statussen <- reactive({
    b <- begroting(); p <- personen()
    lapply(seq_len(nrow(b)), function(i) regel_status(b[i, ], p))
  })

  tabel_weergave <- reactive({
    b <- begroting(); st <- statussen()
    if (nrow(b) == 0)
      return(data.frame(Activiteit = character(), Soort = character(), `Wie / aantal` = character(),
                        Invoer = character(), `Kosten P50` = character(),
                        `Kosten P10–P90` = character(), Status = character(), check.names = FALSE))
    rijen <- lapply(seq_len(nrow(b)), function(i) {
      s <- st[[i]]; r <- b[i, ]
      if (!is.null(s$verdeling)) kw <- s$verdeling$q(c(0.1, 0.5, 0.9)) else kw <- rep(NA, 3)
      data.frame(
        Activiteit = r$activiteit,
        Soort = if (is_bedrag(r)) "Bedrag" else "Inspanning",
        `Wie / aantal` = if (is_bedrag(r)) factor_tekst(r)
                         else paste0(r$persoon, " (", euro(s$factor), "/d)"),
        Invoer = invoer_tekst(r),
        `Kosten P50` = if (is.null(s$fout)) euro(kw[2] * s$factor) else "–",
        `Kosten P10–P90` = if (is.null(s$fout))
          paste(euro(kw[1] * s$factor), "–", euro(kw[3] * s$factor)) else "–",
        Status = if (!is.null(s$fout)) paste("⚠", paste(s$fout, collapse = " "))
                 else if (length(s$waarschuwingen)) "⚠ Zware staart" else "✓",
        check.names = FALSE)
    })
    do.call(rbind, rijen)
  })

  output$regels_tabel <- renderDT({
    datatable(isolate(tabel_weergave()), rownames = FALSE,
              selection = list(mode = "single", selected = 1, target = "row"),
              options = list(dom = "t", paging = FALSE, ordering = FALSE,
                             language = list(emptyTable = "Nog geen regels. Klik op ‘Nieuwe regel’.")))
  })
  proxy <- dataTableProxy("regels_tabel")
  observe(replaceData(proxy, tabel_weergave(), rownames = FALSE,
                      resetPaging = FALSE, clearSelection = "none"))

  # De editor is gekoppeld aan het id van een regel, niet aan de geselecteerde rij in de
  # tabel: die selectie komt pas later van de browser terug, en anders zouden waarden
  # van de nieuwe regel in de vorige regel terechtkomen.
  editor_id <- reactiveVal(NULL)
  geselecteerd <- reactive({          # rijnummer van de regel in de editor
    i <- match(editor_id(), begroting()$id)
    if (length(i) == 1 && !is.na(i)) i else NULL
  })
  output$regel_geselecteerd <- reactive(!is.null(geselecteerd()))
  outputOptions(output, "regel_geselecteerd", suspendWhenHidden = FALSE)
  output$editor_leeg <- renderUI(if (is.null(geselecteerd()))
    p(class = "text-muted", "Selecteer een regel in de tabel om die te bewerken."))

  # --- editor: geselecteerde regel -> invoervelden -------------------------------------
  # Alleen bij het wisselen van regel (niet bij elke wijziging), anders worden velden
  # overschreven terwijl de gebruiker nog typt.
  persoon_keuzes <- reactive(c(personen()$naam, HANDMATIG))

  vul_editor <- function(i) {
    b <- isolate(begroting())
    if (is.null(i) || i > nrow(b)) { editor_id(NULL); return() }
    r <- b[i, ]
    editor_id(r$id)
    updateTextInput(session, "ed_activiteit", value = r$activiteit)
    updateRadioButtons(session, "ed_soort", selected = r$soort)
    updateNumericInput(session, "ed_aantal", value = r$aantal)
    updateSelectInput(session, "ed_persoon", choices = isolate(persoon_keuzes()), selected = r$persoon)
    updateNumericInput(session, "ed_tarief_handmatig", value = r$tarief_handmatig)
    updateSelectInput(session, "ed_type", selected = r$type)
    for (k in PARAMETER_KOLOMMEN) updateNumericInput(session, paste0("ed_", k), value = r[[k]])
  }
  observeEvent(input$regels_tabel_rows_selected, {
    i <- input$regels_tabel_rows_selected
    j <- isolate(geselecteerd())
    if (is.null(i)) {
      if (!is.null(j)) selectRows(proxy, j)   # deselecteren: houd de regel in de editor geselecteerd
    } else if (!identical(as.integer(i), j)) {
      vul_editor(i)
    }
  }, ignoreNULL = FALSE, ignoreInit = TRUE)
  observeEvent(persoon_keuzes(), {
    i <- isolate(geselecteerd())
    updateSelectInput(session, "ed_persoon", choices = persoon_keuzes(),
                      selected = if (!is.null(i)) isolate(begroting())$persoon[i])
  })

  selecteer <- function(i) {
    vul_editor(i)
    selectRows(proxy, i)
  }
  session$onFlushed(function() isolate(vul_editor(1)), once = TRUE)   # tabel start met rij 1 geselecteerd

  observeEvent(input$nieuwe_regel, {
    id <- volgend_id(); volgend_id(id + 1L)
    p <- personen()$naam
    begroting(rbind(begroting(), lege_regel(id, persoon = if (length(p)) p[1] else HANDMATIG)))
    selecteer(nrow(begroting()))
  })

  observeEvent(input$verwijder_regel, {
    i <- geselecteerd(); req(i)
    b <- begroting()[-i, ]
    begroting(b)
    selecteer(if (nrow(b)) min(i, nrow(b)) else NULL)
  })

  # --- editor: invoervelden -> regel in de editor (één observer per veld) -----------------
  schrijf_veld <- function(veld, waarde) {
    i <- geselecteerd(); if (is.null(i)) return()
    b <- begroting()
    if (is.null(waarde) || length(waarde) == 0) waarde <- NA
    if (identical(b[[veld]][i], waarde) || (is.na(b[[veld]][i]) && is.na(waarde))) return()
    b[[veld]][i] <- waarde
    begroting(b)
  }
  for (veld in c("activiteit", "soort", "persoon", "tarief_handmatig", "aantal", "type", PARAMETER_KOLOMMEN)) {
    local({
      v <- veld
      observeEvent(input[[paste0("ed_", v)]], {
        schrijf_veld(v, input[[paste0("ed_", v)]])
      }, ignoreInit = TRUE, ignoreNULL = FALSE)
    })
  }

  # --- editor: terugkoppeling ------------------------------------------------------------
  status_sel <- reactive({ i <- geselecteerd(); req(i); statussen()[[i]] })

  output$ed_meldingen <- renderUI({
    s <- status_sel()
    tagList(
      lapply(s$fout, function(f) div(class = "alert alert-danger py-1 px-2 small", f)),
      lapply(s$waarschuwingen, function(w) div(class = "alert alert-warning py-1 px-2 small", w)))
  })

  output$ed_plot <- renderPlot({
    v <- status_sel()$verdeling; req(v)
    kw <- v$q(c(0.1, 0.5, 0.9))
    d <- dichtheid_punten(v)
    bedrag <- is_bedrag(begroting()[geselecteerd(), ])
    g <- ggplot() + grafiek_thema +
      labs(x = if (bedrag) "Bedrag per stuk" else "Inspanning (dagen)", y = NULL) +
      (if (bedrag) scale_x_continuous(labels = function(x) euro(x)) else NULL) +
      theme(axis.text.y = element_blank(), panel.grid.major.y = element_blank())
    if (is.null(d)) {
      g + geom_vline(xintercept = kw[2], colour = KLEUR_REEKS, linewidth = 1)
    } else {
      g + geom_area(data = d, aes(x, dichtheid), fill = KLEUR_REEKS, alpha = 0.15) +
        geom_line(data = d, aes(x, dichtheid), colour = KLEUR_REEKS, linewidth = 0.8) +
        geom_vline(xintercept = kw, colour = KLEUR_HULP, linetype = c("dotted", "dashed", "dotted")) +
        annotate("text", x = kw, y = Inf, label = c("P10", "P50", "P90"), vjust = 1.3, hjust = -0.1,
                 size = 3.2, colour = KLEUR_HULP)
    }
  }, res = 96)

  output$ed_kwantielen <- renderTable({
    s <- status_sel(); req(s$verdeling)
    sv <- samenvatting(s$verdeling)
    bedrag <- is_bedrag(begroting()[geselecteerd(), ])
    eerste <- if (bedrag) euro else getal
    d <- data.frame(` ` = c(if (bedrag) "Bedrag per stuk" else "Inspanning (dagen)", "Kosten"),
                    P10 = c(eerste(sv[["P10"]]), euro(sv[["P10"]] * s$factor)),
                    P50 = c(eerste(sv[["P50"]]), euro(sv[["P50"]] * s$factor)),
                    P90 = c(eerste(sv[["P90"]]), euro(sv[["P90"]] * s$factor)),
                    Gemiddelde = c(eerste(sv[["gemiddelde"]]), euro(sv[["gemiddelde"]] * s$factor)),
                    check.names = FALSE)
    if (is.na(s$factor)) d <- d[1, ]
    d
  }, align = "lrrrr", width = "100%", class = "small")

  # --- simulatie ---------------------------------------------------------------------------
  simulatie <- reactive({
    simuleer(begroting(), personen(), n = as.integer(input$n_trekkingen))
  }) |> debounce(400)

  output$totaal_meldingen <- renderUI({
    sim <- simulatie()
    n_fout <- sum(!sim$geldig)
    if (n_fout == 0) return(NULL)
    div(class = "alert alert-warning py-1 px-2 small",
        sprintf("%d %s niet meegeteld omdat de invoer nog niet compleet of geldig is (zie kolom Status).",
                n_fout, if (n_fout == 1) "regel is" else "regels zijn"))
  })

  output$totaal_kerngetallen <- renderUI({
    sim <- simulatie()
    if (!any(sim$geldig)) return(p(class = "text-muted", "Nog geen geldige regels om door te rekenen."))
    s <- totaal_samenvatting(sim)
    tegel <- function(titel, waarde, toelichting)
      value_box(title = titel, value = waarde, p(class = "small mb-0", toelichting),
                theme = value_box_theme(bg = "#f6f8fb", fg = "#191919"))
    layout_columns(
      fill = FALSE,
      tegel("P50 (mediaan)", euro(s[["P50"]]), "50% kans dat het project goedkoper is"),
      tegel("P80", euro(s[["P80"]]), "80% kans dat het project goedkoper is"),
      tegel("P90", euro(s[["P90"]]), "90% kans dat het project goedkoper is"),
      tegel("Verwachtingswaarde", euro(s[["gemiddelde"]]), "gemiddelde over alle trekkingen"),
      tegel("Klassieke begroting", euro(s[["klassiek"]]),
            sprintf("som van puntschattingen; %s%% kans dat dit volstaat",
                    getal(100 * s[["kans_binnen_klassiek"]], 0)))
    )
  })

  lijnen <- function(s) data.frame(
    x = c(s[["P50"]], s[["P80"]], s[["P90"]], s[["klassiek"]]),
    naam = c("P50", "P80", "P90", "Klassiek"),
    kleur = c(KLEUR_HULP, KLEUR_HULP, KLEUR_HULP, KLEUR_KLASSIEK))

  output$totaal_histogram <- renderPlot({
    sim <- simulatie(); req(any(sim$geldig))
    l <- lijnen(totaal_samenvatting(sim))
    ggplot(data.frame(totaal = sim$totaal), aes(totaal)) +
      geom_histogram(bins = 60, fill = KLEUR_REEKS, colour = "white", linewidth = 0.2) +
      geom_vline(data = l, aes(xintercept = x), colour = l$kleur,
                 linetype = ifelse(l$naam == "Klassiek", "dashed", "dotted"), linewidth = 0.7) +
      annotate("text", x = l$x, y = Inf, label = l$naam, angle = 90, vjust = -0.4, hjust = 1.1,
               size = 3.2, colour = l$kleur) +
      scale_x_continuous(labels = function(x) euro(x)) +
      labs(title = "Verdeling van de totale kosten", x = NULL, y = "Aantal trekkingen") +
      grafiek_thema
  }, res = 96)

  output$totaal_scurve <- renderPlot({
    sim <- simulatie(); req(any(sim$geldig))
    s <- totaal_samenvatting(sim); l <- lijnen(s)
    x <- sort(sim$totaal)
    d <- data.frame(x = x, p = seq_along(x) / length(x))
    if (nrow(d) > 2000) d <- d[unique(round(seq(1, nrow(d), length.out = 2000))), ]
    ggplot(d, aes(x, p)) +
      geom_hline(yintercept = c(0.5, 0.8, 0.9), colour = "#dddddd") +
      geom_line(colour = KLEUR_REEKS, linewidth = 1) +
      geom_point(data = l, aes(x = x, y = c(0.5, 0.8, 0.9, s[["kans_binnen_klassiek"]])),
                 colour = l$kleur, size = 2.5) +
      annotate("text", x = l$x, y = c(0.5, 0.8, 0.9, s[["kans_binnen_klassiek"]]), label = l$naam,
               hjust = -0.25, vjust = 1.2, size = 3.2, colour = l$kleur) +
      scale_x_continuous(labels = function(x) euro(x)) +
      scale_y_continuous(labels = function(p) paste0(p * 100, "%"), limits = c(0, 1)) +
      labs(title = "Kans dat het project binnen budget blijft", x = "Budget", y = NULL) +
      grafiek_thema
  }, res = 96)

  output$bijdrage_tabel <- renderTable({
    sim <- simulatie(); req(any(sim$geldig))
    b <- sim$begroting[sim$geldig, ]   # de regels van deze simulatie (begroting() kan al nieuwer zijn)
    aandeel <- bijdrage_spreiding(sim)
    kw <- apply(sim$kosten, 2, stats::quantile, probs = c(0.1, 0.5, 0.9))
    wie <- vapply(seq_len(nrow(b)), function(i) factor_tekst(b[i, ]), character(1))
    d <- data.frame(Activiteit = b$activiteit, `Wie / aantal` = wie,
                    `Kosten P10` = euro(kw[1, ]), `Kosten P50` = euro(kw[2, ]),
                    `Kosten P90` = euro(kw[3, ]), `Aandeel in variantie` = paste0(getal(100 * aandeel), "%"),
                    check.names = FALSE)
    d[order(-aandeel), ]
  }, align = "llrrrr", width = "100%", class = "small")

  # --- opslaan en laden ------------------------------------------------------------------------
  output$download_csv <- downloadHandler(
    filename = function() paste0("begroting-", format(Sys.Date()), ".csv"),
    content = function(pad) schrijf_begroting(begroting(), pad))

  observeEvent(input$upload_csv, {
    b <- tryCatch(lees_begroting(input$upload_csv$datapath), error = function(e) {
      showNotification(conditionMessage(e), type = "error"); NULL })
    req(b)
    begroting(b); volgend_id(nrow(b) + 1L)
    selecteer(if (nrow(b)) 1 else NULL)
    onbekend <- setdiff(b$persoon[b$soort == "inspanning"], c(personen()$naam, HANDMATIG))
    if (length(onbekend))
      showNotification(paste("Niet in de tarieventabel:", paste(onbekend, collapse = ", "),
                             "– voeg ze toe in de tab Tarieven."), type = "warning", duration = 10)
  })

  # --- tab Tarieven ------------------------------------------------------------------------------
  personen_weergave <- reactive({
    p <- personen(); b <- begroting()
    data.frame(Naam = p$naam, Dagtarief = euro(p$dagtarief),
               `Regels in begroting` = vapply(p$naam, function(n) sum(b$persoon == n & b$soort == "inspanning"), integer(1)),
               check.names = FALSE)
  })
  output$personen_tabel <- renderDT(
    datatable(personen_weergave(), rownames = FALSE, selection = "single",
              options = list(dom = "t", paging = FALSE, ordering = FALSE)))

  observeEvent(input$personen_tabel_rows_selected, {
    p <- personen()[input$personen_tabel_rows_selected, ]
    updateTextInput(session, "p_naam", value = p$naam)
    updateNumericInput(session, "p_tarief", value = p$dagtarief)
  })

  output$download_tarieven <- downloadHandler(
    filename = function() paste0("tarieven-", format(Sys.Date()), ".csv"),
    content = function(pad) schrijf_tarieven(con, pad))

  observeEvent(input$upload_tarieven, {
    tryCatch({
      n <- laad_tarieven(con, input$upload_tarieven$datapath)
      personen(db_personen(con))
      showNotification(sprintf("%d %s geladen.", n, if (n == 1) "tarief" else "tarieven"), type = "message")
    }, error = function(e) showNotification(conditionMessage(e), type = "error"))
  })

  observeEvent(input$p_opslaan, {
    tryCatch({
      db_bewaar_persoon(con, input$p_naam, input$p_tarief)
      personen(db_personen(con))
      showNotification(paste("Opgeslagen:", trimws(input$p_naam)), type = "message")
    }, error = function(e) showNotification(conditionMessage(e), type = "error"))
  })

  observeEvent(input$p_verwijderen, {
    naam <- trimws(input$p_naam); req(nzchar(naam))
    if (!naam %in% personen()$naam)
      return(showNotification(paste(naam, "staat niet in de tabel."), type = "warning"))
    n <- sum(begroting()$persoon == naam & begroting()$soort == "inspanning")
    if (n > 0)
      return(showNotification(sprintf("%s wordt nog gebruikt in %d %s van de begroting en kan niet worden verwijderd.",
                                      naam, n, if (n == 1) "regel" else "regels"), type = "error"))
    db_verwijder_persoon(con, naam)
    personen(db_personen(con))
    updateTextInput(session, "p_naam", value = ""); updateNumericInput(session, "p_tarief", value = NA)
    showNotification(paste("Verwijderd:", naam), type = "message")
  })
}

shinyApp(ui, server)
