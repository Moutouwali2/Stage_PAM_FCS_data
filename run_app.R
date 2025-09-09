# =======================================================================
#  FCS • Dashboard PAM — Script Shiny COMPLETEMENT COMMENTÉ (FR facile)
#  Objet : tableau de bord Highcharter + export RMarkdown
#  Prérequis : un fichier init.R qui crée df, diversity, dist_days, intensity,
#              sr_share, sankey_edges, co_matrix, freq_cols, src_cols
# =======================================================================


# ===== 1) CHARGER LES DONNÉES/OBJETS DE TRAVAIL ========================
source("init.R")   # -> charge en mémoire les data.frames/objets nécessaires (df, diversity, etc.)


# ===== 2) PACKAGES ET RESSOURCES ======================================
library(shinydashboard)           # -> composants UI de style "dashboard"
addResourcePath("res","ressources") # -> crée un alias 'res' pour servir les fichiers de 'ressources/' (images, css...)


# ===== 3) FONCTIONS AIDE (HELPERS) ====================================

# -- Petite fonction de "beauté" pour Highcharter (style et options générales)
hc_beauty <- function(hc){        # 'hc' est un objet highchart() à styliser
  hc |>
    hc_chart(backgroundColor = "transparent") |>
    hc_legend(align="center", verticalAlign="bottom") |>
    hc_exporting(enabled = TRUE) # -> active le menu d’export (PNG, SVG…) intégré à Highcharts
}

# -- Formateur pour afficher un pourcentage avec 1 décimale
value_pct <- function(x) sprintf("%.1f%%", x)  # ex: 0.1234 devient "0.1%" si x=0.001234*100 avant


# ===== 4) KPI GLOBAUX (CALCULS SIMPLES) ================================

# -> on calcule ici quelques indicateurs résumés utilisés en page d’accueil
pct_acc  <- mean(df$FCS_cat == "Acceptable", na.rm = TRUE)*100   # % de ménages catégorie FCS "Acceptable"
pct_bord <- mean(df$FCS_cat == "Borderline",  na.rm = TRUE)*100  # % "Borderline"
pct_poor <- mean(df$FCS_cat == "Poor",        na.rm = TRUE)*100  # % "Poor"
fcs_med  <- median(df$FCS_score, na.rm = TRUE)                   # médiane du score FCS
div_med  <- median(diversity$divers, na.rm = TRUE)               # médiane de la diversité alimentaire (nb de groupes ≥1j)


# ===== 5) EN-TÊTE (HEADER) AVEC LOGO, ICÔNES, ET BOUTON EXPORT =========
header <- dashboardHeader(       # -> barre supérieure du dashboard
  titleWidth = 400,              # largeur réservée au bloc "titre + logo" (en pixels)
  title = tags$div(              # -> on construit le titre custom avec HTML
    class = "brand",
    tags$img(src = "res/img/wfp_logo.png", class = "brand-logo"), # logo à gauche
    tags$span("FCS • Dashboard")                                   # texte du titre
  ),
  # -- Bande d’icônes (images) à droite : défilent dans l’en-tête
  tags$li(class = "dropdown header-icons",      # <li> injecté dans la navbar (zone à droite)
          tags$img(src="res/img/stap.png",  class="hi", title="Céréales"),
          tags$img(src="res/img/pulse.png", class="hi", title="Légumineuses"),
          tags$img(src="res/img/dairy.png", class="hi", title="Laitiers"),
          tags$img(src="res/img/pr.png",    class="hi", title="Viande/Poisson/Œufs"),
          tags$img(src="res/img/veg.png",   class="hi", title="Légumes"),
          tags$img(src="res/img/fruit.png", class="hi", title="Fruits"),
          tags$img(src="res/img/fat.png",   class="hi", title="Huiles/gras"),
          tags$img(src="res/img/sugar.png", class="hi", title="Sucres"),
          tags$img(src="res/img/cond.png",  class="hi", title="Condiments")
  ),
  # -- Bouton de téléchargement (déclenchera le downloadHandler côté serveur)
  tags$li(
    class = "dropdown",
    style="padding:4px 6px;font-size: 12px;line-height: 1.2;border-radius: 4px;",
    downloadButton("dl_report", "Exporter HTML", class = "btn-success") # id = "dl_report"
  )
)


# ===== 6) BARRE LATÉRALE (SIDEBAR) ET MENU ============================
sidebar <- dashboardSidebar(
  sidebarMenu(                                         # -> menu de navigation
    menuItem("Accueil",          tabName = "home",   icon = icon("gauge")),            # onglet Accueil
    menuItem("Habitudes",        tabName = "habit",  icon = icon("calendar-day")),     # onglet Heatmap/Intensité
    menuItem("Sources",          tabName = "source", icon = icon("truck")),            # onglet Sources
    menuItem("Co-consommation",  tabName = "cocons", icon = icon("layer-group")),      # onglet Co-consommation
    menuItem("FCS",              tabName = "fcs",    icon = icon("chart-column"))      # onglet FCS histogramme/catégories
  )
)


# ===== 7) CONTENU PRINCIPAL (BODY) + CSS ===============================

body <- dashboardBody(
  # -- Styles CSS insérés dans <head> pour personnaliser l’en-tête/les icônes
  tags$head(tags$style(HTML("
    /* Titre + logo à gauche dans la navbar */
    .brand { display:flex; align-items:center; gap:18px; font-weight:600; font-size:30px; }
    .brand-logo { height:26px; filter: brightness(0) invert(1); opacity:0.98; }

    /* Bande d'icônes à droite : on occupe la largeur dispo entre le titre et le bouton Export */
    .skin-blue .main-header .navbar .nav>li.header-icons{
      width: calc(100vw - 380px - 210px); /* largeur totale - zone titre - zone bouton */
      display:flex; align-items:center; justify-content:space-between;
      padding: 0 12px; margin: 0;
    }
    /* Style des petites images (icônes des groupes alimentaires) */
    .header-icons .hi{
      height:70px; width:auto; border-radius:4px; object-fit:cover;
      box-shadow: 0 0 0 0 rgba(0,0,0,0.0);
    }
    .header-icons .hi:hover{
      transform: translateY(-1px) scale(1.05);   /* légère animation au survol */
      transition: transform .15s ease;
    }

    /* Responsiveness : écrans moyens/petits */
    @media (max-width: 1200px){
      .header-icons .hi{ height:28px; }          /* réduire la taille des icônes */
    }
    @media (max-width: 992px){
      .skin-blue .main-header .navbar .nav>li.header-icons{ display:none; } /* cacher si trop étroit */
    }
  "))),
  
  # -- Ensemble des pages (onglets) du dashboard
  tabItems(
    # ========================= PAGE 1 : HOME ===========================
    tabItem("home",
            # -- Ligne de 3 boîtes KPI
            fluidRow(
              valueBox(value_pct(pct_acc),  "Foyers Acceptables",  icon = icon("circle-check"),        color = "teal"),
              valueBox(value_pct(pct_bord), "Foyers Borderline",   icon = icon("circle-half-stroke"),  color = "yellow"),
              valueBox(value_pct(pct_poor), "Foyers Poor",         icon = icon("triangle-exclamation"),color = "red")
            ),
            # -- Ligne de 2 graphiques : donut FCS et Top-5 sources
            fluidRow(
              box(width = 6, status = "primary", solidHeader = TRUE, title = "Répartition FCS (catégories)",
                  highchartOutput("hc_home_fcs", height = "360px")),   # zone de rendu Highcharter (id = hc_home_fcs)
              box(width = 6, status = "primary", solidHeader = TRUE, title = "Top-5 sources d’approvisionnement (global)",
                  highchartOutput("hc_home_topsrc", height = "360px")) # zone de rendu Highcharter (id = hc_home_topsrc)
            ),
            # -- Deux autres KPI (médianes)
            fluidRow(
              valueBox(ifelse(is.finite(fcs_med), round(fcs_med,1), "N/A"), "FCS médian", icon=icon("scale-balanced"), color="blue"),
              valueBox(ifelse(is.finite(div_med), div_med, "N/A"),  "Diversité médiane (# groupes ≥1j)", icon=icon("shapes"), color="aqua")
            )
    ),
    
    # ====================== PAGE 2 : HABITUDES =========================
    tabItem("habit",
            fluidRow(
              box(width=7, status="primary", solidHeader=TRUE, title="Distribution des jours consommés (0–7) par groupe (%)",
                  highchartOutput("hc_heat_days", height="420px")),   # heatmap 0..7 jours
              box(width=5, status="primary", solidHeader=TRUE, title="Habitudes par intensité (part % des ménages)",
                  highchartOutput("hc_intensity", height="420px"))    # barres empilées par intensité
            )
    ),
    
    # ====================== PAGE 3 : SOURCES ===========================
    tabItem("source",
            fluidRow(
              box(width=6, status="primary", solidHeader=TRUE, title="Sources d’approvisionnement par groupe (%)",
                  highchartOutput("hc_src_stack", height="420px")),   # colonnes empilées % par source
              box(width=6, status="primary", solidHeader=TRUE, title="Flux d’accès : Source → Groupe",
                  highchartOutput("hc_sankey", height="420px"))       # diagramme de Sankey
            )
    ),
    
    # =================== PAGE 4 : CO-CONSOMMATION =====================
    tabItem("cocons",
            box(width=12, status="primary", solidHeader=TRUE,
                title="Co-consommation (part des ménages consommant les deux groupes, %)",
                highchartOutput("hc_cocons", height="520px"))         # heatmap des co-occurrences
    ),
    
    # ======================== PAGE 5 : FCS =============================
    tabItem("fcs",
            fluidRow(
              box(width=7, status="primary", solidHeader=TRUE, title="Distribution du score FCS",
                  highchartOutput("hc_fcs_hist", height="420px")),    # histogramme du score FCS
              box(width=5, status="primary", solidHeader=TRUE, title="Répartition FCS (catégories)",
                  highchartOutput("hc_fcs_cat", height="420px"))      # donut des catégories FCS
            )
    )
  )
)

# -- Assemble l’interface complète
ui <- dashboardPage(header, sidebar, body, skin = "blue")   # skin = thème de couleur global


# ===== 8) LOGIQUE SERVEUR (RENDUS DES GRAPHIQUES + EXPORT) =============
server <- function(input, output, session){
  
  # ---------- Accueil : donut FCS --------------------------------------
  output$hc_home_fcs <- renderHighchart({    # -> définit le rendu pour l’output id = "hc_home_fcs"
    tab <- df |> dplyr::filter(!is.na(FCS_cat)) |> dplyr::count(FCS_cat)  # effectifs par catégorie FCS
    hc <- highchart() |>                                  # nouvel objet Highcharts
      hc_chart(type="pie") |>                             # type camembert
      hc_plotOptions(pie = list(                          # options spécifiques au camembert
        innerSize = "55%",                                # fait un donut (trou central)
        dataLabels = list(enabled = TRUE,                 # affiche les étiquettes
                          format = "{point.name}: {point.percentage:.1f}%")  # nom + %
      )) |>
      hc_add_series(type="pie", name="Part",              # ajoute la série
                    data = purrr::map2(as.character(tab$FCS_cat),          # noms = catégories
                                       round(100*tab$n/sum(tab$n),1),      # valeurs = %
                                       ~ list(name=.x, y=.y)))             # format attendu par Highcharts
    hc_beauty(hc)                                         # applique le style helper
  })
  
  # ---------- Accueil : Top-5 sources globales -------------------------
  output$hc_home_topsrc <- renderHighchart({
    # -> on "déplie" pour tous les groupes alimentaires la source si le groupe a été consommé (f>0)
    top_src <- purrr::map2_dfr(freq_cols, src_cols, \(f,s)
                               tibble(src = df[[s]],                              # colonne "source" pour ce groupe
                                      used = as.numeric(!is.na(df[[f]]) & df[[f]]>0))  # indicateur consommé ≥1
    ) |>
      dplyr::filter(!is.na(src), used==1) |>
      dplyr::count(src, name = "n") |>
      dplyr::mutate(pct = 100*n/sum(n)) |>
      dplyr::arrange(dplyr::desc(pct)) |>
      dplyr::slice_head(n = 5)    # garde les 5 sources les plus fréquentes
    
    hc <- highchart() |>
      hc_chart(type="bar") |>
      hc_xAxis(categories = as.character(top_src$src), title = list(text = NULL)) |>
      hc_yAxis(title = list(text = "%"), max = 100, labels = list(format="{value}%")) |>
      hc_add_series(name="% ménages (≥1 groupe)", data = round(top_src$pct,1))
    hc_beauty(hc)
  })
  
  # ---------- Habitudes : heatmap 0..7 ---------------------------------
  output$hc_heat_days <- renderHighchart({
    groups <- freq_cols                                                    # ordre des groupes en abscisse
    pts <- dist_days |>
      dplyr::mutate(x = day, y = match(group, groups)-1, value = round(pct,1)) |> # coord. (x=jours, y=index groupe)
      dplyr::transmute(x,y,value) |>                                       # ne garder que x,y,value
      list_parse2()                                                        # format liste pour Highcharts
    
    hc <- highchart() |>
      hc_chart(type="heatmap") |>
      hc_xAxis(categories=as.character(0:7), title=list(text="Jours")) |>
      hc_yAxis(categories=groups, title=list(text="Groupes")) |>
      hc_colorAxis(stops = color_stops()) |>
      hc_add_series(type="heatmap", data=pts, name="%")
    hc_beauty(hc)
  })
  
  # ---------- Habitudes : intensité (barres empilées) ------------------
  output$hc_intensity <- renderHighchart({
    cats <- c("0","1-2","3-4","5-7")                  # classes d’intensité
    base <- intensity |>
      dplyr::mutate(bin = factor(bin, levels=cats)) |> # ordonner les classes
      dplyr::arrange(match(group, freq_cols), bin)     # harmoniser l’ordre
    
    hc <- highchart() |>
      hc_chart(type="column") |>
      hc_xAxis(categories = freq_cols) |>
      hc_yAxis(title=list(text="%"), max=100, labels=list(format="{value}%")) |>
      hc_plotOptions(series=list(stacking="percent")) |>
      hc_add_series_list(                               # ajoute une série par classe (stacking)
        lapply(cats, function(b) list(
          name=b,
          data= base |> dplyr::filter(bin==b) |> dplyr::arrange(match(group,freq_cols)) |> dplyr::pull(pct)
        ))
      )
    hc_beauty(hc)
  })
  
  # ---------- Sources : colonnes empilées % ----------------------------
  output$hc_src_stack <- renderHighchart({
    src_levels <- sr_share |> dplyr::pull(src) |> forcats::fct_drop() |> levels()  # niveaux de sources (achat, don…)
    base <- sr_share |>
      dplyr::mutate(src=factor(src, levels=src_levels)) |>
      dplyr::arrange(match(group,freq_cols), src)
    
    hc <- highchart() |>
      hc_chart(type="column") |>
      hc_xAxis(categories = freq_cols) |>
      hc_yAxis(title=list(text="%"), max=100, labels=list(format="{value}%")) |>
      hc_plotOptions(series=list(stacking="percent")) |>
      hc_add_series_list(
        lapply(src_levels, function(s) list(
          name=as.character(s),
          data= base |> dplyr::filter(src==s) |> dplyr::arrange(match(group,freq_cols)) |> dplyr::pull(pct)
        ))
      )
    hc_beauty(hc)
  })
  
  # ---------- Sources : Sankey -----------------------------------------
  output$hc_sankey <- renderHighchart({
    if (nrow(sankey_edges) == 0) {    # -> si pas de flux, on affiche un message
      return(hc_beauty(highchart() |> hc_title(text="Aucune liaison disponible (sources vides ou conso=0).")))
    }
    hc <- highchart() |>
      hc_add_dependency("modules/sankey") |>           # -> charge le module sankey de Highcharts
      hc_add_series(
        type = "sankey",                                # type sankey
        data = list_parse2(sankey_edges),               # données au format liste (from,to,weight)
        keys = c("from","to","weight"),
        name = "Flux Source → Groupe"
      ) |>
      hc_tooltip(pointFormat = "{point.from} → {point.to} : <b>{point.weight}</b>")
    hc_beauty(hc)
  })
  
  # ---------- Co-consommation : heatmap --------------------------------
  output$hc_cocons <- renderHighchart({
    groups <- freq_cols
    pts <- co_matrix |>
      dplyr::mutate(x = match(g1, groups)-1, y = match(g2, groups)-1, value=round(pct,1)) |>
      dplyr::transmute(x,y,value) |>
      list_parse2()
    hc <- highchart() |>
      hc_chart(type="heatmap") |>
      hc_xAxis(categories=groups, title=list(text="Groupe A")) |>
      hc_yAxis(categories=groups, title=list(text="Groupe B")) |>
      hc_colorAxis(stops = color_stops()) |>
      hc_add_series(type="heatmap", data=pts, name="%")
    hc_beauty(hc)
  })
  
  # ---------- FCS : histogramme ----------------------------------------
  output$hc_fcs_hist <- renderHighchart({
    f <- df$FCS_score[!is.na(df$FCS_score)]                 # vecteur des FCS valides
    if(length(f)==0) return(hc_beauty(highchart() |> hc_title(text="Aucun FCS calculable")))  # cas sans données
    hh <- hist(f, plot=FALSE, breaks=pretty(range(f), n=8)) # calcule histogramme (compte par classes)
    hc <- highchart() |>
      hc_chart(type="column") |>
      hc_xAxis(categories = paste0(head(hh$breaks,-1),"–",tail(hh$breaks,-1))) |>
      hc_yAxis(title=list(text="Ménages")) |>
      hc_add_series(name="N", data=unname(hh$counts))       # effectifs par classe
    hc_beauty(hc)
  })
  
  # ---------- FCS : catégories (pie) -----------------------------------
  output$hc_fcs_cat <- renderHighchart({
    tab <- df |> dplyr::filter(!is.na(FCS_cat)) |> dplyr::count(FCS_cat)  # effectifs par catégorie
    hc <- highchart() |>
      hc_chart(type="pie") |>
      hc_plotOptions(pie = list(innerSize = "55%",
                                dataLabels = list(enabled = TRUE, format = "{point.name}: {point.percentage:.1f}%"))) |>
      hc_add_series(type="pie", name="Part",
                    data = purrr::map2(as.character(tab$FCS_cat),
                                       round(100*tab$n/sum(tab$n),1),
                                       ~ list(name=.x, y=.y)))
    hc_beauty(hc)
  })
  
  # ---------- EXPORT HTML VIA RMARKDOWN --------------------------------
  output$dl_report <- downloadHandler(          # -> connecte le bouton "dl_report" défini dans le header
    filename = function(){                      # nom du fichier de sortie proposé au téléchargement
      sprintf("FCS_rapport_%s.html", Sys.Date())
    },
    content = function(file){                   # que faire quand on clique ? (écrire le fichier 'file')
      # NOTE: nécessite les packages rmarkdown et flexdashboard installés côté serveur
      # install.packages(c("rmarkdown","flexdashboard"))
      rmarkdown::render(                        # lance le rendu du document Rmd en HTML
        input = "export_report.Rmd",            # chemin de ton fichier RMarkdown
        output_file = file,                     # 'file' est un chemin temporaire passé par Shiny
        params = list(),                        # pas de paramètres ici (lire init.R directement dans le Rmd)
        envir = new.env(parent = globalenv())   # env propre pour l'exécution du Rmd
      )
    }
  )
}

# ===== 9) LANCEMENT DE L’APPLICATION ==================================
shinyApp(ui, server)   # -> démarre l’application Shiny (UI + Server)
