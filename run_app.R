source("init.R")

addResourcePath("res","ressources")
theme <- bs_theme(version = 5, bootswatch = "minty")

ui <- navbarPage(
  title = div("FCS • Visualisations détaillées",
              div(img(src="res/img/wfp_logo.png", height=42),
                  style="position:absolute; right:16px; top:6px;")),
  theme = theme, id="nav",
  
  tabPanel("Diversité",
           fluidRow(
             column(7, highchartOutput("hc_divers", height="440px")),
             column(5,
                    div(style="padding:6px",
                        tags$h5("Illustrations des groupes"),
                        img(src="res/img/stap.png",  height=54, style="margin:4px"),
                        img(src="res/img/pulse.png", height=54, style="margin:4px"),
                        img(src="res/img/dairy.png", height=54, style="margin:4px"),
                        img(src="res/img/pr.png",    height=54, style="margin:4px"),
                        img(src="res/img/veg.png",   height=54, style="margin:4px"),
                        img(src="res/img/fruit.png", height=54, style="margin:4px"),
                        img(src="res/img/fat.png",   height=54, style="margin:4px"),
                        img(src="res/img/sugar.png", height=54, style="margin:4px"),
                        img(src="res/img/cond.png",  height=54, style="margin:4px")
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

server <- function(input, output, session){
  
  # Diversité
  output$hc_divers <- renderHighchart({
    x  <- diversity$divers
    hh <- hist(x, breaks=seq(-0.5, 9.5, 1), plot=FALSE)
    highchart() |>
      hc_chart(type="column") |>
      hc_title(text="Diversité alimentaire : nombre de groupes consommés (≥1 jour)") |>
      hc_xAxis(categories = paste0(0:9)) |>
      hc_yAxis(title=list(text="Ménages")) |>
      hc_add_series(name="N", data=unname(hh$counts)) |>
      hc_tooltip(pointFormat = "Ménages : <b>{point.y}</b>")
  })
  
  # Habitudes – heatmap 0..7
  output$hc_heat_days <- renderHighchart({
    groups <- freq_cols
    pts <- dist_days |>
      mutate(x = day, y = match(group, groups)-1, value = round(pct,1)) |>
      transmute(x,y,value) |>
      list_parse2()
    highchart() |>
      hc_chart(type="heatmap") |>
      hc_title(text="Distribution des jours consommés (0–7) par groupe (%)") |>
      hc_xAxis(categories=as.character(0:7), title=list(text="Jours")) |>
      hc_yAxis(categories=groups, title=list(text="Groupes")) |>
      hc_colorAxis(stops = color_stops()) |>
      hc_add_series(type="heatmap", data=pts, name="%")
  })
  
  # Habitudes – barres empilées par intensité
  output$hc_intensity <- renderHighchart({
    cats <- c("0","1-2","3-4","5-7")
    base <- intensity |>
      mutate(bin = factor(bin, levels=cats)) |>
      arrange(match(group, freq_cols), bin)
    highchart() |>
      hc_chart(type="column") |>
      hc_title(text="Habitudes par intensité (part % des ménages)") |>
      hc_xAxis(categories = freq_cols) |>
      hc_yAxis(title=list(text="%"), max=100, labels=list(format="{value}%")) |>
      hc_plotOptions(series=list(stacking="percent")) |>
      hc_add_series_list(
        lapply(cats, function(b) list(
          name=b,
          data= base |> filter(bin==b) |> arrange(match(group,freq_cols)) |> pull(pct)
        ))
      )
  })
  
  # Sources – barres empilées
  output$hc_src_stack <- renderHighchart({
    src_levels <- sr_share |> pull(src) |> forcats::fct_drop() |> levels()
    base <- sr_share |>
      mutate(src=factor(src, levels=src_levels)) |>
      arrange(match(group,freq_cols), src)
    highchart() |>
      hc_chart(type="column") |>
      hc_title(text="Sources d’approvisionnement par groupe (%)") |>
      hc_xAxis(categories = freq_cols) |>
      hc_yAxis(title=list(text="%"), max=100, labels=list(format="{value}%")) |>
      hc_plotOptions(series=list(stacking="percent")) |>
      hc_add_series_list(
        lapply(src_levels, function(s) list(
          name=as.character(s),
          data= base |> filter(src==s) |> arrange(match(group,freq_cols)) |> pull(pct)
        ))
      )
  })
  
  # Sources – Sankey
  output$hc_sankey <- renderHighchart({
    if (nrow(sankey_edges) == 0) {
      return(
        highchart() |>
          hc_title(text="Flux d’accès à la nourriture : Source → Groupe") |>
          hc_subtitle(text="Aucune liaison disponible (sources vides ou conso=0).")
      )
    }
    highchart() |>
      hc_add_dependency("modules/sankey") |>
      hc_title(text="Flux d’accès à la nourriture : Source → Groupe") |>
      hc_add_series(
        type = "sankey",
        data = list_parse2(sankey_edges),
        keys = c("from","to","weight"),         # <— crucial
        name = "Flux"
      ) |>
      hc_tooltip(pointFormat = "{point.from} → {point.to} : <b>{point.weight}</b>")
  })
  
  # Co-consommation – heatmap
  output$hc_cocons <- renderHighchart({
    groups <- freq_cols
    pts <- co_matrix |>
      mutate(x = match(g1, groups)-1, y = match(g2, groups)-1, value=round(pct,1)) |>
      transmute(x,y,value) |>
      list_parse2()
    highchart() |>
      hc_chart(type="heatmap") |>
      hc_title(text="Co-consommation (ménages consommant les deux groupes, %)") |>
      hc_xAxis(categories=groups, title=list(text="Groupe A")) |>
      hc_yAxis(categories=groups, title=list(text="Groupe B")) |>
      hc_colorAxis(stops = color_stops()) |>
      hc_add_series(type="heatmap", data=pts, name="%")
  })
  
  # FCS – histogramme
  output$hc_fcs_hist <- renderHighchart({
    f <- df$FCS_score[!is.na(df$FCS_score)]
    if(length(f)==0) return(highchart() |> hc_title(text="Aucun FCS calculable"))
    hh <- hist(f, plot=FALSE, breaks=pretty(range(f), n=8))
    highchart() |>
      hc_chart(type="column") |>
      hc_title(text="Distribution du score FCS") |>
      hc_xAxis(categories = paste0(head(hh$breaks,-1),"–",tail(hh$breaks,-1))) |>
      hc_yAxis(title=list(text="Ménages")) |>
      hc_add_series(name="N", data=unname(hh$counts))
  })
  
  # FCS – parts par catégorie
  output$hc_fcs_cat <- renderHighchart({
    tab <- df |> dplyr::filter(!is.na(FCS_cat)) |> dplyr::count(FCS_cat)
    highchart() |>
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
  })
}

shinyApp(ui, server)
