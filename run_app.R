source("init.R")

# --- Helpers UI ---
icon_card <- function(key, label){
  div(class="icon-card",
      img(src=paste0("res/img/", key, ".png"), alt=label),
      span(label))
}
hc_beauty <- function(hc){
  hc |>
    hc_chart(backgroundColor = "transparent") |>
    hc_legend(align="center", verticalAlign="bottom") |>
    hc_exporting(enabled = TRUE)
}

addResourcePath("res","ressources")
theme <- bs_theme(version = 5, bootswatch = "minty")

# On place le CSS global dans <head> via tagList()
ui <- tagList(
  tags$head(tags$style(HTML("
    .brand { display:flex; align-items:center; gap:04px; font-weight:600; }
    .icon-grid { display:grid; grid-template-columns:repeat(3, 1fr); gap:10px; }
    .icon-card { display:flex; flex-direction:column; align-items:center;
                 padding:10px; border:1px solid #e9ecef; border-radius:10px;
                 background:#fff; box-shadow:0 2px 6px rgba(0,0,0,.05); }
    .icon-card img { height:64px; margin-bottom:6px; }
    .icon-card span { font-size:12px; color:#495057; text-align:center; }
  "))),
  navbarPage(
    title = div(class="brand",
                img(src="res/img/wfp_logo.png", height=44),
                span("FCS • Visualisations détaillées")),
    theme = theme, id="nav",
    
    tabPanel("Diversité",
             fluidRow(
               column(7, highchartOutput("hc_divers", height="440px")),
               column(5,
                      div(class="icon-grid",
                          icon_card("stap",  "Céréales"),
                          icon_card("pulse", "Légumineuses/noix"),
                          icon_card("dairy", "Produits laitiers"),
                          icon_card("pr",    "Viande/poisson/œufs"),
                          icon_card("veg",   "Légumes et feuilles"),
                          icon_card("fruit", "Fruits"),
                          icon_card("fat",   "Huiles & gras"),
                          icon_card("sugar", "Sucres"),
                          icon_card("cond",  "Condiments/épices")
                      )
               )
             )
    ),
    
    tabPanel("Habitudes",
             fluidRow(
               column(7, highchartOutput("hc_heat_days", height="420px")),
               column(5, highchartOutput("hc_intensity", height="420px"))
             )
    ),
    
    tabPanel("Sources",
             fluidRow(
               column(6, highchartOutput("hc_src_stack", height="420px")),
               column(6, highchartOutput("hc_sankey",    height="420px"))
             )
    ),
    
    tabPanel("Co-consommation",
             highchartOutput("hc_cocons", height="520px")
    ),
    
    tabPanel("FCS",
             fluidRow(
               column(7, highchartOutput("hc_fcs_hist", height="420px")),
               column(5, highchartOutput("hc_fcs_cat",  height="420px"))
             )
    )
  )
)

server <- function(input, output, session){
  
  # Diversité
  output$hc_divers <- renderHighchart({
    x  <- diversity$divers
    hh <- hist(x, breaks=seq(-0.5, 9.5, 1), plot=FALSE)
    hc <- highchart() |>
      hc_chart(type="column") |>
      hc_title(text="Diversité alimentaire : nombre de groupes consommés (≥1 jour)") |>
      hc_xAxis(categories = paste0(0:9)) |>
      hc_yAxis(title=list(text="Ménages")) |>
      hc_add_series(name="N", data=unname(hh$counts)) |>
      hc_tooltip(pointFormat = "Ménages : <b>{point.y}</b>")
    hc_beauty(hc)
  })
  
  # Habitudes – heatmap 0..7
  output$hc_heat_days <- renderHighchart({
    groups <- freq_cols
    pts <- dist_days |>
      dplyr::mutate(x = day, y = match(group, groups)-1, value = round(pct,1)) |>
      dplyr::transmute(x,y,value) |>
      list_parse2()
    hc <- highchart() |>
      hc_chart(type="heatmap") |>
      hc_title(text="Distribution des jours consommés (0–7) par groupe (%)") |>
      hc_xAxis(categories=as.character(0:7), title=list(text="Jours")) |>
      hc_yAxis(categories=groups, title=list(text="Groupes")) |>
      hc_colorAxis(stops = color_stops()) |>
      hc_add_series(type="heatmap", data=pts, name="%")
    hc_beauty(hc)
  })
  
  # Habitudes – barres empilées par intensité
  output$hc_intensity <- renderHighchart({
    cats <- c("0","1-2","3-4","5-7")
    base <- intensity |>
      dplyr::mutate(bin = factor(bin, levels=cats)) |>
      dplyr::arrange(match(group, freq_cols), bin)
    hc <- highchart() |>
      hc_chart(type="column") |>
      hc_title(text="Habitudes par intensité (part % des ménages)") |>
      hc_xAxis(categories = freq_cols) |>
      hc_yAxis(title=list(text="%"), max=100, labels=list(format="{value}%")) |>
      hc_plotOptions(series=list(stacking="percent")) |>
      hc_add_series_list(
        lapply(cats, function(b) list(
          name=b,
          data= base |> dplyr::filter(bin==b) |> dplyr::arrange(match(group,freq_cols)) |> dplyr::pull(pct)
        ))
      )
    hc_beauty(hc)
  })
  
  # Sources – barres empilées
  output$hc_src_stack <- renderHighchart({
    src_levels <- sr_share |> dplyr::pull(src) |> forcats::fct_drop() |> levels()
    base <- sr_share |>
      dplyr::mutate(src=factor(src, levels=src_levels)) |>
      dplyr::arrange(match(group,freq_cols), src)
    hc <- highchart() |>
      hc_chart(type="column") |>
      hc_title(text="Sources d’approvisionnement par groupe (%)") |>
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
  
  # Sources – Sankey
  output$hc_sankey <- renderHighchart({
    if (nrow(sankey_edges) == 0) {
      return(hc_beauty(highchart() |>
                         hc_title(text="Flux d’accès à la nourriture : Source → Groupe") |>
                         hc_subtitle(text="Aucune liaison disponible (sources vides ou conso=0).")))
    }
    hc <- highchart() |>
      hc_add_dependency("modules/sankey") |>
      hc_title(text="Flux d’accès à la nourriture : Source → Groupe") |>
      hc_add_series(
        type = "sankey",
        data = list_parse2(sankey_edges),
        keys = c("from","to","weight"),
        name = "Flux"
      ) |>
      hc_tooltip(pointFormat = "{point.from} → {point.to} : <b>{point.weight}</b>")
    hc_beauty(hc)
  })
  
  # Co-consommation – heatmap
  output$hc_cocons <- renderHighchart({
    groups <- freq_cols
    pts <- co_matrix |>
      dplyr::mutate(x = match(g1, groups)-1, y = match(g2, groups)-1, value=round(pct,1)) |>
      dplyr::transmute(x,y,value) |>
      list_parse2()
    hc <- highchart() |>
      hc_chart(type="heatmap") |>
      hc_title(text="Co-consommation (ménages consommant les deux groupes, %)") |>
      hc_xAxis(categories=groups, title=list(text="Groupe A")) |>
      hc_yAxis(categories=groups, title=list(text="Groupe B")) |>
      hc_colorAxis(stops = color_stops()) |>
      hc_add_series(type="heatmap", data=pts, name="%")
    hc_beauty(hc)
  })
  
  # FCS – histogramme
  output$hc_fcs_hist <- renderHighchart({
    f <- df$FCS_score[!is.na(df$FCS_score)]
    if(length(f)==0) return(hc_beauty(highchart() |> hc_title(text="Aucun FCS calculable")))
    hh <- hist(f, plot=FALSE, breaks=pretty(range(f), n=8))
    hc <- highchart() |>
      hc_chart(type="column") |>
      hc_title(text="Distribution du score FCS") |>
      hc_xAxis(categories = paste0(head(hh$breaks,-1),"–",tail(hh$breaks,-1))) |>
      hc_yAxis(title=list(text="Ménages")) |>
      hc_add_series(name="N", data=unname(hh$counts))
    hc_beauty(hc)
  })
  
  # FCS – parts par catégorie
  output$hc_fcs_cat <- renderHighchart({
    tab <- df |> dplyr::filter(!is.na(FCS_cat)) |> dplyr::count(FCS_cat)
    hc <- highchart() |>
      hc_chart(type="pie") |>
      hc_title(text="Répartition FCS (catégories)") |>
      hc_add_series(
        type="pie",
        name="Part",
        data = purrr::map2(as.character(tab$FCS_cat),
                           round(100*tab$n/sum(tab$n),1),
                           ~ list(name=.x, y=.y))
      ) |>
      hc_tooltip(pointFormat = "<b>{point.y}%</b>")
    hc_beauty(hc)
  })
}

shinyApp(ui, server)
