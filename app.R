# ============================================================
# app.R  –  Establo Sausalito Analytics  v3.1
# Tabs: Resumen Productivo | Resumen Reproductivo | Analítica | Tablas
# ============================================================
suppressPackageStartupMessages({
  library(shiny); library(bslib); library(bsicons)
  library(ggplot2); library(dplyr); library(readr)
  library(DT); library(scales); library(tidyr)
})

# ── Paleta corporativa ────────────────────────────────────────
# NAVY   <- "#1B4F8A"
# NAVY2  <- "#143D6B"
# BLUE   <- "#0EA5E9"
# GREEN  <- "#16A34A"
# AMBER  <- "#D97706"
# RED    <- "#dc2626d1"
# PURPLE <- "#7C3AED"
# GRAY   <- "#64748B"

NAVY    <- "#1F3A5F"   # azul corporativo principal
NAVY2   <- "#162A44"   # azul oscuro para contraste
BLUE    <- "#3B6EA8"   # azul secundario elegante
GREEN   <- "#2F6B4F"   # verde bosque suave
AMBER   <- "#A66A2C"   # cobre/dorado discreto
RED     <- "#A84444"   # rojo vino apagado
PURPLE  <- "#5E548E"   # morado ejecutivo
GRAY    <- "#6B7280"   # gris neutro moderno
PAL6   <- c(BLUE, GREEN, AMBER, RED, PURPLE, GRAY)

NORM_DIR <- file.path("Output", "normalized")

# ── Tema bslib ────────────────────────────────────────────────
TEMA <- bs_theme(
  version     = 5,
  bootswatch  = "flatly",
  primary     = NAVY,
  success     = GREEN,
  warning     = AMBER,
  danger      = RED,
  font_scale  = 0.93,
  "navbar-bg" = GREEN
)

# ════════════════════════════════════════════════════════════
# CARGA DE DATOS
# ════════════════════════════════════════════════════════════
load_data <- function() {
  rd <- function(f) {
    p <- file.path(NORM_DIR, f)
    if (!file.exists(p)) return(NULL)
    suppressWarnings(read_csv(p, show_col_types = FALSE, na = c("", "NA", "NULL")))
  }

  vacas <- rd("vacas_maestro.csv")
  if (!is.null(vacas)) {
    bool_c <- c("gestante","inseminada","problema","proxima_parto","para_secar","con_mastitis")
    num_c  <- c("del","prod_kg","prom_prod","lact_num","nro_insem","dias_abierta","dia_gest","n_mastitis")
    for (col in bool_c) if (col %in% names(vacas))
      vacas[[col]] <- suppressWarnings(as.logical(vacas[[col]]))
    for (col in num_c) if (col %in% names(vacas))
      vacas[[col]] <- suppressWarnings(as.numeric(vacas[[col]]))
    for (col in c("fecha_parto")) if (col %in% names(vacas))
      vacas[[col]] <- as.character(vacas[[col]])
  }

  recria <- rd("recria_maestro.csv")
  if (!is.null(recria)) {
    for (col in c("proxima_parto","en_test_prenez")) if (col %in% names(recria))
      recria[[col]] <- suppressWarnings(as.logical(recria[[col]]))
    for (col in c("edad_meses","gp.x")) if (col %in% names(recria))
      recria[[col]] <- suppressWarnings(as.numeric(recria[[col]]))
  }

  list(kpis=rd("kpis_hato.csv"), vacas=vacas, recria=recria,
       mens=rd("metricas_mensuales.csv"), tc=rd("tc_por_servicio.csv"))
}

# ── Helpers de datos ─────────────────────────────────────────
kv <- function(df, nm) {
  v <- df$valor[df$indicador == nm]
  if (!length(v) || is.na(v[1])) NA_real_ else round(as.numeric(v[1]), 4)
}
fmt <- function(v, d = 0) {
  if (is.na(v)) "—"
  else format(round(v, d), nsmall=d, big.mark=".", decimal.mark=",", scientific=FALSE)
}

# Badge de semáforo
bdg <- function(cls) {
  lbl <- switch(cls, ok="✓ Óptimo", war="⚠ Atención", bad="✗ Crítico", "—")
  tags$span(class=paste0("bdg bdg-", cls), lbl)
}

# ════════════════════════════════════════════════════════════
# GRÁFICOS
# ════════════════════════════════════════════════════════════
gg_base <- function() {
  theme_minimal(base_size=10.5) +
    theme(plot.background  = element_rect(fill="white", color=NA),
          panel.background = element_rect(fill="white", color=NA),
          panel.grid.major = element_line(color="#E2E8F0", linewidth=.35),
          panel.grid.minor = element_blank(),
          panel.grid.major.x = element_blank(),
          axis.text    = element_text(color="#64748B", size=8.5),
          axis.title   = element_text(color="#64748B", size=8.5),
          legend.position  = "bottom",
          legend.title     = element_blank(),
          legend.text      = element_text(size=8, color="#374151"),
          legend.key.size  = unit(.38, "cm"),
          plot.margin      = margin(6,8,4,8))
}

donut_gg2 <- function(labels, values, colors=PAL6) {
  vals <- suppressWarnings(as.numeric(values)); vals[is.na(vals)] <- 0
  if (sum(vals)==0) return(ggplot() +
    annotate("text",x=1,y=1,label="Sin datos",color="#94A3B8",size=3.5) + theme_void())
  df <- data.frame(label=factor(labels,levels=labels), value=vals) |>
    mutate(
      pct    = value / sum(value) * 100,
      yend   = cumsum(value),
      ystart = lag(yend, default=0),
      ymid   = (ystart + yend) / 2,
      ang    = ymid / sum(vals) * 360,
      hjust  = ifelse(ang < 180, 0, 1)
    )
  ggplot(df, aes(x=2, y=value, fill=label)) +
    geom_col(width=1.85, color="white", linewidth=.7) +
    geom_segment(aes(x=2.95, xend=3.25, y=ymid, yend=ymid),
                 color="#94A3B8", linewidth=0.35) +
    geom_text(aes(x=3.1, y=ymid, hjust=hjust,
                  label=paste0(label, "\n", sprintf("%.1f%%", pct))),
              size=3, color="#374151", lineheight=0.88) +
    coord_polar(theta="y", start=0) + xlim(0.15, 3.1) +
    scale_fill_manual(values=colors[seq_along(labels)]) +
    theme_void(base_size=10) +
    theme(legend.position="none", plot.margin=margin(8,8,8,8))
}

donut_gg1 <- function(labels, values, colors=PAL6) {
  vals <- suppressWarnings(as.numeric(values)); vals[is.na(vals)] <- 0
  if (sum(vals)==0) { plot.new(); text(0.5,0.5,"Sin datos",col="#94A3B8"); return(invisible()) }
  pct <- round(vals/sum(vals)*100, 1)
  old <- par(mar=c(0,0,0,0)); on.exit(par(old))
  pie(vals,
      labels = paste0(labels, "\n", format(round(vals), big.mark="."), " (", pct, "%)"),
      col    = colors[seq_along(vals)],
      border = "white", cex = 0.88)
}

donut_gg_bkp <- function(labels, values, colors=PAL6) {
  vals <- suppressWarnings(as.numeric(values)); vals[is.na(vals)] <- 0
  if (sum(vals)==0) return(ggplot() +
    annotate("text",x=1,y=1,label="Sin datos",color="#94A3B8",size=3.5) + theme_void())
  df <- data.frame(
    group = factor(labels, levels=rev(labels)),
    value = vals,
    pct   = round(vals/sum(vals)*100, 1)
  )
  ggplot(df, aes(x="", y=value, fill=group)) +
    geom_col(color="white", linewidth=.6) +
    geom_text(aes(label=paste0(value, "\n(", pct, "%)")),
              position=position_stack(vjust=0.5),
              size=3.2, fontface="bold", color="white", lineheight=.9) +
    coord_polar(theta="y", start=0) +
    scale_fill_manual(values=colors[seq_along(labels)]) +
    theme_void() +
    theme(legend.position  = "bottom",
          legend.title     = element_blank(),
          legend.text      = element_text(size=8.5, color="#374151"),
          legend.key.size  = unit(.38,"cm"),
          plot.background  = element_rect(fill="white", color=NA))
}


donut_gg <- function(labels, values, colors = PAL6, arrows = TRUE) {
  vals <- suppressWarnings(as.numeric(values)); vals[is.na(vals)] <- 0
  if (sum(vals) == 0) return(ggplot() +
                               annotate("text", x = 1, y = 1, label = "Sin datos",
                                        color = "#94A3B8", size = 3.5) + theme_void())
  
  ## color fijo por categoria (se asigna ANTES de reordenar)
  col_map <- setNames(colors[seq_along(labels)], labels)
  
  ## ordenar de MAYOR a MENOR: el de mas valor primero
  ord    <- order(vals, decreasing = TRUE)
  labels <- labels[ord]; vals <- vals[ord]
  
  total <- sum(vals)
  df <- data.frame(
    group = factor(labels, levels = labels),   # conserva orden mayor -> menor
    value = vals,
    pct   = round(vals / total * 100, 1)
  )
  df$ymax  <- cumsum(df$value)
  df$ymin  <- c(0, head(df$ymax, -1))
  df$ymid  <- (df$ymin + df$ymax) / 2
  ang      <- 2 * pi * df$ymid / total          # angulo desde las 12, horario
  df$hjust <- ifelse(sin(ang) >= 0, 0, 1)        # derecha->izq, izquierda->der
  df$lab   <- paste0(df$value, " (", df$pct, "%)")
  
  p <- ggplot(df) +
    geom_rect(aes(xmin = 0, xmax = 1, ymin = ymin, ymax = ymax, fill = group),
              color = "white", linewidth = .6)
  
  if (arrows) {
    p <- p +
      geom_segment(aes(x = 1.18, xend = 1.02, y = ymid, yend = ymid),
                   color = "#475569", linewidth = .45,
                   arrow = arrow(length = unit(.14, "cm"), type = "closed")) +
      geom_text(aes(x = 1.24, y = ymid, label = lab, hjust = hjust),
                size = 3.05, fontface = "bold", color = "#334155")
  } else {
    p <- p +
      geom_text(aes(x = .5, y = ymid, label = lab),
                size = 3.2, fontface = "bold", color = "white", lineheight = .9)
  }
  
  p +
    coord_polar(theta = "y", start = 0, clip = "off") +   # clip="off" => no corta el texto
    scale_fill_manual(values = col_map) +
    scale_x_continuous(limits = c(0, 1.5)) +
    theme_void() +
    theme(legend.position = "bottom",
          legend.title    = element_blank(),
          legend.text     = element_text(size = 8.5, color = "#374151"),
          legend.key.size = unit(.38, "cm"),
          plot.background = element_rect(fill = "white", color = NA),
          plot.margin     = margin(6, 34, 6, 34))   # margen para las flechas/texto
}

bar_gg <- function(x, y, fill=NAVY, ylab="", pct=FALSE) {
  df  <- data.frame(x=factor(x,levels=x), y=suppressWarnings(as.numeric(y)))
  lbl <- if (pct) paste0(sprintf("%.1f",df$y),"%") else as.character(round(df$y,1))
  ggplot(df, aes(x=x, y=y)) +
    geom_col(fill=fill, color="white", width=.7) +
    geom_text(aes(label=lbl), vjust=-.35, size=2.9, fontface="bold", color="#374151") +
    labs(x=NULL, y=ylab) + scale_y_continuous(expand=expansion(mult=c(0,.22))) +
    gg_base() + theme(axis.text.x=element_text(angle=30,hjust=1,size=8))
}

bar_grp_gg <- function(df, xcol, ycol, fillcol, colors=PAL6, ylab="") {
  ggplot(df, aes(x=factor(.data[[xcol]]), y=.data[[ycol]], fill=factor(.data[[fillcol]]))) +
    geom_col(position="dodge", color="white", width=.78) +
    geom_text(aes(label=round(.data[[ycol]],1)),
              position=position_dodge(.78), vjust=-.35, size=2.6, fontface="bold", color="#374151") +
    scale_fill_manual(values=colors) + scale_y_continuous(expand=expansion(mult=c(0,.22))) +
    labs(x=NULL, y=ylab) + gg_base()
}

# ════════════════════════════════════════════════════════════
# UI HELPERS
# ════════════════════════════════════════════════════════════
gcarta <- function(titulo, id, h=240, nota=NULL) {
  card(
    card_header(titulo),
    card_body(padding=6, plotOutput(id, height=paste0(h,"px"))),
    if (!is.null(nota)) card_footer(tagList(bs_icon("info-circle"), " ", nota))
  )
}

sec_hdr <- function(txt) {
  tags$div(class="sec-hdr", tags$span(class="sec-hdr-bar"), txt)
}

# Tabla de interpretación técnica con filas color-codificadas
interp_tbl <- function(...) {
  rows <- list(...)
  tags$div(class="tbl-interp-wrap",
    tags$table(class="tbl-interp",
      tags$thead(tags$tr(
        tags$th("Indicador"),
        tags$th("Valor Calculado"),
        tags$th("Meta / Referencia"),
        tags$th("Estado"),
        tags$th("Interpretación y Recomendación")
      )),
      tags$tbody(rows)
    )
  )
}

irow <- function(ind, val, meta, cls, rec) {
  tags$tr(class=paste0("irow-", cls),
    tags$td(class="col-ind",    strong(ind)),
    tags$td(class="col-val",    val),
    tags$td(class="col-meta",   meta),
    tags$td(class="col-estado", bdg(cls)),
    tags$td(class="col-rec",    rec)
  )
}

# KPI item para el panel numérico grande
kpi_item <- function(val, lbl, num_cls="") {
  tags$div(class="kpi-item",
    tags$div(class=paste("kpi-num", num_cls), val),
    tags$div(class="kpi-lbl", lbl)
  )
}

# ════════════════════════════════════════════════════════════
# UI
# ════════════════════════════════════════════════════════════
ui <- page_navbar(
  title    = tags$span(
               tags$img(src="logo.png", height="34px",
                        style="vertical-align:middle;margin-right:10px;"),
               tags$span("REPROVISION",
                         style="vertical-align:middle;font-weight:700;letter-spacing:.04em;")),
  theme    = TEMA,
  fillable = FALSE,
  id       = "nav",
  header   = tags$head(tags$link(rel="stylesheet", href="sausalito.css")),

  # ══════════════════════════════════════════════════════════
  # TAB 1 – RESUMEN PRODUCTIVO 
  # ══════════════════════════════════════════════════════════
  nav_panel(
    title = tagList(bs_icon("bar-chart-line-fill"), "Productivo"),
    
    sec_hdr("Año , Mes : 2025(Año), Julio(Mes) "),
    layout_column_wrap(width="155px", fill=FALSE,
      uiOutput("vb_home"), uiOutput("vb_vacas"), uiOutput("vb_recria"), uiOutput("vb_del"),
      uiOutput("vb_lact"),  uiOutput("vb_prod"),
    ),

    br(),
    sec_hdr("Muestra de Leche — Reporte N° 152-2025"),
    uiOutput("panel_muestra"),

    br(),
    sec_hdr("Composición y Estado Productivo del Hato"),

    layout_column_wrap(width="30%",
      gcarta("Ordeño vs. Seca", "g_ordeno", 245,
             ""),
      gcarta("Distribución de Lactaciones", "g_lact", 245,
             ""),
      gcarta("Composición del Hato Total", "g_comp", 245,
             "")
    ),

    br(),
    sec_hdr("Análisis Técnico — Indicadores Productivos"),

    card(class="card-navy",
      card_header(tagList(bs_icon("clipboard2-check"), strong(" Tabla de Interpretación Técnica – Producción"))),
      card_body(uiOutput("tbl_interp_prod"))
    ),

    br(),

    
  ),

  # ══════════════════════════════════════════════════════════
  # TAB 2 – RESUMEN REPRODUCTIVO
  # ══════════════════════════════════════════════════════════
  nav_panel(
    title = tagList(bs_icon("activity"), "Reproductivo"),

    layout_column_wrap(width="155px", fill=FALSE,
      uiOutput("vb_pg"),   uiOutput("vb_tc"),   uiOutput("vb_da"),
      uiOutput("vb_gest"), uiOutput("vb_vac"),  uiOutput("vb_po")
    ),

    br(),
    sec_hdr("Estado Reproductivo del Hato"),

    layout_column_wrap(width="30%",
      gcarta("Estado Reproductivo Global - VACAS", "g_prenez", 245,
             ""),
      gcarta("Vacas en Ordeño por Estado Reproductivo", "g_sub_ord", 245,
             ""),
      gcarta("Vacas Secas por Estado Reproductivo", "g_sub_sec", 245,
             "")
    ),

    br(),
    sec_hdr("Análisis Técnico — Indicadores Reproductivos"),

    card(class="card-green",
      card_header(tagList(bs_icon("clipboard2-check"), strong(" Tabla de Interpretación Técnica – Reproducción"))),
      card_body(uiOutput("tbl_interp_repro"))
    ),

    br()

    # card(class="card-navy",
    #   card_header(tagList(bs_icon("info-circle-fill", style="color:#1B4F8A"),
    #                       strong(" Interpretación General del Período Reproductivo"))),
    #   card_body(htmlOutput("resumen_gral"))
    # )
  ),

  # ══════════════════════════════════════════════════════════
  # TAB 3 – ANALÍTICA
  # ══════════════════════════════════════════════════════════
  nav_panel(
    title = tagList(bs_icon("graph-up-arrow"), "Dinámica Mensual"),

    layout_sidebar(
      sidebar = sidebar(width=0, open="open",
        tags$div(class="flt-ttl", "Filtrar Período"),
        selectInput("sel_anio","Año",  choices=NULL, width="100%"),
        selectInput("sel_mes", "Mes",  choices=NULL, width="100%"),
        tags$hr(style="border-color:#E2E8F0;margin:10px 0 6px;"),
        tags$div(class="flt-ttl", "Semáforo de Indicadores"),
        uiOutput("sidebar_semaf")
      ),

      #sec_hdr("Dinámica Mensual de Producción y Reproducción"),

      # layout_column_wrap(width="50%",
      #   gcarta("Partos Registrados por Mes",            "g_partos", 230,
      #          "Distribución mensual de partos registrados en el período seleccionado."),
      #   gcarta("Producción Prom. Mensual (kg/día)",     "g_prod_m", 230,
      #          "Promedio histórico de producción mensual por vaca. Meta: > 28 kg/día."),
      #   gcarta("Vacas a Secar por Mes",                 "g_secar",  230,
      #          "Número de vacas con fecha estimada de secado por mes."),
      #   gcarta("Días Abiertos Promedio por Mes",        "g_da_mes", 230,
      #          "Evolución mensual de días abiertos. Meta: ≤ 120 días.")
      # ),

      # br(),
      # sec_hdr("Servicios, Concepción y Distribución de DEL"),

      # layout_column_wrap(width="50%",
      #   gcarta("Tasa de Concepción por N° de Servicio", "g_tc",           230,
      #          "Meta: > 60 % en el 1er servicio. Reducción progresiva indica fallas reproductivas acumuladas."),
      #   gcarta("Vacas Preñadas por Días en Leche",      "g_prenadas_del", 230,
      #          "DEL al momento del diagnóstico de preñez. Concentración óptima: 80–140 DEL."),
      #   gcarta("DEL al Servicio por Categoría de Lactación", "g_srv_dim", 230,
      #          "Zona óptima de primer servicio: 60–90 DEL. Líneas de referencia verde (60) y roja (90)."),
      #   gcarta("DEL Prom. por N° de Servicio y Lactación",   "g_dim_nserv", 230,
      #          "Mayor número de servicios implica mayor DEL acumulado y menor eficiencia reproductiva.")
      # ),

      # br(),
      # card(
      #   card_header(tagList(bs_icon("table"), strong(" Dinámica Mensual — Tabla Completa"))),
      #   card_body(div(style="overflow-x:auto;", tableOutput("tbl_dinamica")))
      # ),

      br(),
      sec_hdr("Histórico Mensual — Establo Sausalito"),
      layout_column_wrap(width="50%",
        gcarta("Producción Total (kg/día)", "g_hist_prod", 230),
        gcarta("Promedio Diario por Vaca (kg/v/d)", "g_hist_prom", 230),
        gcarta("Composición del Hato (vacas)", "g_hist_hato", 230),
        gcarta("DEL Promedio (días)", "g_hist_del", 230)
      ),
      br(),
      card(
        card_header(tagList(bs_icon("calendar3"), strong(" Seguimiento Mensual de Indicadores (Set-24 → Set-25)"))),
        card_body(DT::DTOutput("tbl_hist"))
      )
    )
  ),
  
  nav_panel(
    title = tagList(bs_icon("bar-chart-steps"), "Comparativo"),

    layout_column_wrap(width="175px", fill=FALSE,
      uiOutput("vb_comp_establo"), uiOutput("vb_comp_prom"),
      uiOutput("vb_comp_prod"),   uiOutput("vb_comp_305")
    ),

    br(),
    sec_hdr("Diferencia porcentual vs. Cuenca — indicadores ajustados por dirección óptima"),
    card(card_body(padding=8, plotOutput("g_comp_div", height="300px"))),

    br(),
    sec_hdr("Posición relativa al promedio de cuenca por grupo de indicador"),
    card(card_body(padding=8, plotOutput("g_comp_dots", height="340px"))),

    br(),
    sec_hdr("Tabla Detallada — Sausalito vs. Cuenca"),
    card(
      card_header(tagList(bs_icon("table"), strong(" Comparativo Set-25 · Cuenca Lechera Lima Norte"))),
      card_body(DT::DTOutput("tbl_comp"))
    )
  )
  
  # ══════════════════════════════════════════════════════════
  # TAB 4 – TABLAS
  # ══════════════════════════════════════════════════════════
  # nav_panel(
  #   title = tagList(bs_icon("table"), " Tablas"),
  #   navset_card_underline(
  #     nav_panel("Vacas",  DT::DTOutput("tbl_vacas")),
  #     nav_panel("Recría", DT::DTOutput("tbl_recria")),
  #     nav_panel("KPIs",   div(style="padding:18px;", tableOutput("tbl_kpis")))
  #   )
  # )
  
  

  
  
  
)

# ════════════════════════════════════════════════════════════
# DATOS HISTÓRICOS – ESTABLO SAUSALITO (hardcoded)
# ════════════════════════════════════════════════════════════
.meses <- c("Set-24","Oct-24","Nov-24","Dic-24","Ene-25","Feb-25",
            "Mar-25","Abr-25","May-25","Jun-25","Jul-25","Ago-25","Set-25")
HIST_SAUS <- data.frame(
  Mes                              = .meses,
  A_prod_total                     = c(7453.3,7453.3,7920.3,7418.7,7299.2,6613.3,6497.0,5661.9,5907.6,5620.7,5614.1,7431.1,8189.6),
  B_vacas_prod                     = c(206,206,215,212,216,218,217,189,183,168,175,202,224),
  C_vacas_seca                     = c(8,8,5,9,19,29,29,28,44,59,58,36,21),
  D_total_vacas                    = c(214,214,220,221,235,247,246,217,227,227,233,238,245),
  E_vaquillonas_paridas            = c(3,3,10,4,15,15,9,5,13,8,10,16,10),
  F_vacas_paridas                  = c(7,7,8,0,2,4,13,11,11,11,19,31,22),
  G_vacas_secadas                  = c(0,0,5,4,12,15,12,13,28,28,18,11,8),
  H_vacas_salidas                  = c(1,1,4,3,1,3,10,34,3,8,4,11,3),
  I_1P_salidas                     = c(0,0,2,1,0,0,3,27,1,3,1,3,0),
  J_mas1P_salidas                  = c(1,1,2,2,1,3,7,7,2,5,3,8,3),
  K_padre_ident                    = c(214,214,220,221,235,247,246,217,227,227,233,238,245),
  L_prom_gral                      = c(34.8,34.8,36.0,33.6,31.1,26.8,26.4,26.1,26.0,24.8,24.1,31.2,33.4),
  M_prom_prod                      = c(36.2,36.2,36.8,35.0,33.8,30.3,29.9,30.0,32.3,33.5,32.1,36.8,36.6),
  N_DEL                            = c(142.6,142.6,155.4,181.5,187.1,186.8,191.1,198.3,185.6,165.8,146.8,130.1,135.5),
  N2_dias_seca                     = c(61,61,59,59,56,54,55,54,50,49,53,57,58),
  O_interv_partos                  = c(13.4,13.4,13.4,13.4,13.4,13.4,13.4,13.5,13.5,13.6,13.5,13.5,13.5),
  P_prod_305d                      = c(10025.2,10025.2,9980.9,9978.0,10094.2,10115.8,10572.9,10564.2,10693.7,10663.6,10581.8,10694.2,10759.0),
  Q_dur_campana                    = c(351.3,351.3,339.8,336.3,355.4,365.6,377.2,363.5,336.5,331.9,330.0,334.6,337.4),
  R_prod_campana                   = c(10739.6,10739.6,9914.8,10581.7,11683.9,11801.7,12158.8,11965.8,11081.9,10892.5,10992.3,11050.1,11224.5),
  stringsAsFactors = FALSE
)
colnames(HIST_SAUS) <- c(
  "Mes",
  "A. Prod. total (kg/día)", "B. Vacas producción", "C. Vacas seca",  "D. Total vacas", "E. Vaquillonas paridas", "F. Vacas paridas",
  "G. Vacas secadas", "H. Vacas salidas", "I. 1°P salidas",
  "J. +1P salidas", "K. Padre ident.", "L. Prom. gral. (kg/v/d)",
  "M. Prom. prod. (kg/v/d)", "N. DEL (días)", "Ñ. Días seca",
  "O. Interv. partos (m)", "P. Prod. 305d (kg/v)",
  "Q. Duración campaña (d)", "R. Prod. campaña (kg/v)"
)

# ── Datos comparativos Establo vs Cuenca – Set-25 ──────────
COMP_DF <- data.frame(
  ind      = c("Prom. gral. (kg/v/d)","Prom. prod. (kg/v/d)","Prod. 305d (kg/v)",
               "Prod. campaña (kg/v)","DEL prom. (días)","Días en seca",
               "Interv. partos (m)","Duración campaña (d)"),
  farm     = c(31.6, 33.4, 10759.0, 11224.5, 129.6, 58.0, 13.5, 337.4),
  cuenca   = c(22.5, 25.3, 10258.0, 10871.7, 183.1, 66.0, 14.7, 368.3),
  rec      = c(28.0, 30.0, 8500,  8500,    150,   60,   12,   305),
  mas_alto = c(TRUE, TRUE, TRUE, TRUE, FALSE, FALSE, FALSE, FALSE),
  stringsAsFactors = FALSE
) |> mutate(
  delta     = (farm - cuenca) / abs(cuenca) * 100,
  delta_adj = ifelse(mas_alto, delta, -delta),
  mejor     = delta_adj >= 0,
  color     = ifelse(mejor, GREEN, RED),
  grupo     = factor(ifelse(mas_alto, "Mayor es mejor  ▲", "Menor es mejor  ▼"))
)

# ════════════════════════════════════════════════════════════
# SERVER
# ════════════════════════════════════════════════════════════
server <- function(input, output, session) {

  D <- reactive({ load_data() })

  # Producción promedio desde prom_prod del maestro de vacas
  prod_prom <- reactive({
    df <- D()$vacas
    if (is.null(df) || !"prom_prod" %in% names(df)) return(NA_real_)
    v <- df$prom_prod[!is.na(df$prom_prod) & df$prom_prod > 0]
    if (!length(v)) return(NA_real_)
    round(mean(v), 4)
  })

  # ── Helpers para value boxes dinámicos ───────────────────
  vb <- function(ttl, val_str, ico, theme) {
    value_box(title=ttl, value=val_str, showcase=bs_icon(ico), theme=theme)
  }

  # ── VALUE BOXES – TAB 1 (Productivo) ─────────────────────
  output$vb_vacas <- renderUI({
    vb("Total Vacas", fmt(kv(D()$kpis,"N_VACAS_TOTAL")), "heart-pulse-fill", "primary")
  })

  output$vb_home <- renderUI({
    vb("Establo", "SAUSALITO", "building", "primary")
  })

  output$vb_recria <- renderUI({
    nv <- kv(D()$kpis,"N_VACAS_TOTAL"); nr <- kv(D()$kpis,"N_RECRIA_TOTAL")
    prc <- if (!is.na(nv)&&!is.na(nr)&&(nv+nr)>0) nr/(nv+nr)*100 else NA_real_
    th <- if (!is.na(prc)&&prc>=25&&prc<=35) "success" else if (!is.na(prc)&&prc>=20&&prc<=40) "warning" else "danger"
    vb("Total Recría", fmt(nr), "heart-pulse", th)
  })

  output$vb_del <- renderUI({
    dp <- kv(D()$kpis,"DEL_PROMEDIO")
    th <- if (!is.na(dp)&&dp<=150) "success" else if (!is.na(dp)&&dp<=180) "warning" else "danger"
    vb("DEL Promedio (Dias)", paste0(fmt(dp,1),""), "calendar2-week", th)
  })

  output$vb_lact <- renderUI({
    vb("Lactación (Prom.)", fmt(kv(D()$kpis,"LACT_PROMEDIO"),2), "droplet-fill", "info")
  })

  output$vb_prod <- renderUI({
    pp <- prod_prom()
    th <- if (!is.na(pp)&&pp>=28) "success" else if (!is.na(pp)&&pp>=22) "warning" else "danger"
    vb("Prod. Prom. kg/día", paste0(fmt(pp,1),""), "cup-hot-fill", th)
  })

  # output$vb_mast <- renderUI({ rssss
  #   pm <- kv(D()$kpis,"PCT_MASTITIS")
  #   th <- if (!is.na(pm)&&pm<15) "success" else if (!is.na(pm)&&pm<25) "warning" else "danger"
  #   vb("% Mastitis", paste0(fmt(pm,1),"%"), "virus", th)
  # })

  # ── PANEL MUESTRA DE LECHE (estático) ────────────────────
  output$panel_muestra <- renderUI({
    m <- list(
      c("CCS (×10³ céls/ml)", "184",    "eyedropper",       "success"),
      c("Grasa (%)",          "4.23",   "droplet-fill",     "primary"),
      c("Proteína (%)",       "3.43",   "activity",         "primary")
      # c("Lactosa (%)",        "5.53",   "cup-hot",          "primary"),
      # c("S. No Grasos (%)",   "9.16",   "layers-fill",      "primary"),
      # c("Sales (%)",          "0.82",   "moisture",         "primary"),
      # c("Agua Añadida (%)",   "0.00",   "droplet-half",     "success"),
      # c("Densidad (g/l)",     "33.00",  "speedometer2",     "primary"),
      # c("P. Congelación (°C)","-0.650", "thermometer-snow", "primary")
    )
    do.call(layout_column_wrap, c(list(width="155px", fill=FALSE),
      lapply(m, \(i) value_box(title=i[1], value=i[2], showcase=bs_icon(i[3]), theme=i[4]))
    ))
  })

  # ── VALUE BOXES – TAB 2 (Reproductivo) ───────────────────
  output$vb_pg <- renderUI({
    pg1 <- kv(D()$kpis,"PCT_GESTANTES")
    pg <- 57.87
    th <- if (!is.na(pg)&&pg>=35) "success" else if (!is.na(pg)&&pg>=28) "warning" else "danger"
    vb("% Hato Preñado Total", paste0(fmt(pg,1),"%"), "patch-check-fill", th)
  })

  output$vb_tc <- renderUI({
    tc1 <- kv(D()$kpis,"PCT_TC_GLOBAL")
    tc <- 28.44
    th <- if (!is.na(tc)&&tc>=50) "success" else if (!is.na(tc)&&tc>=35) "warning" else "danger"
    vb("% Tasa Concepción", paste0(fmt(tc,1),"%"), "graph-up", th)
  })

  output$vb_da <- renderUI({
    da <- kv(D()$kpis,"DIAS_ABIERTOS")
    th <- if (!is.na(da)&&da<=120) "success" else if (!is.na(da)&&da<=150) "warning" else "danger"
    vb("Días Abiertos", paste0(fmt(da,1)," d"), "hourglass-split", th)
  })

  output$vb_gest <- renderUI({
    #vb("Vacas Gestantes", fmt(kv(D()$kpis,"N_GESTANTES")), "heart-fill", "info")
    vb("Vacas Preñadas", 148, "heart-fill", "info")
  })

  output$vb_vac <- renderUI({
    nv_tot <- kv(D()$kpis,"N_VACAS_TOTAL"); nv <- kv(D()$kpis,"N_VACIAS")
    pv <- if (!is.na(nv_tot)&&nv_tot>0) nv/nv_tot*100 else NA_real_
    th <- if (!is.na(pv)&&pv<=40) "warning" else "danger"
    #vb("Vacas Vacías", fmt(nv), "exclamation-circle", th)
    vb("Vacas Vacías", 98 , "exclamation-circle", th)
  })

  output$vb_po <- renderUI({
    po <- kv(D()$kpis,"PCT_ORDENO")
    th <- if (!is.na(po)&&po>=80) "success" else if (!is.na(po)&&po>=70) "warning" else "danger"
    vb("% en Ordeño", paste0(fmt(po,1),"%"), "droplet", th)
  })

  # ── Panel KPI grande (Tab 1) ──────────────────────────────
  output$kpi_prod_panel <- renderUI({
    dp <- kv(D()$kpis,"DEL_PROMEDIO")
    lp <- kv(D()$kpis,"LACT_PROMEDIO")
    pp <- prod_prom()
    pm <- kv(D()$kpis,"PCT_MASTITIS")

    del_cls  <- if (!is.na(dp)&&dp<=150) "" else if (!is.na(dp)&&dp<=180) "a" else "r"
    prod_cls <- if (!is.na(pp)&&pp>=28)  "v" else if (!is.na(pp)&&pp>=22) "a" else "r"
    mast_cls <- if (!is.na(pm)&&pm<15)   "v" else if (!is.na(pm)&&pm<25)  "a" else "r"

    tags$div(class="kpi-panel",
      kpi_item(paste0(fmt(dp,1)," d"), "DEL Promedio",          del_cls),
      tags$hr(class="kpi-sep"),
      kpi_item(fmt(lp,2),              "Lactación Promedio",     ""),
      tags$hr(class="kpi-sep"),
      kpi_item(paste0(fmt(pp,1)," kg"), "Prod. Prom. kg/día",   prod_cls),
      tags$hr(class="kpi-sep"),
      kpi_item(paste0(fmt(pm,1),"%"),  "% Mastitis",             mast_cls)
    )
  })

  # ── Donuts productivos ────────────────────────────────────
  output$g_ordeno <- renderPlot({
    k <- D()$kpis
    donut_gg(c("Ordeño","Seca"), c(kv(k,"N_VACAS_ORDENO"),kv(k,"N_VACAS_SECA")), c(NAVY,GRAY))
  }, res=110, bg="white")

  output$g_lact <- renderPlot({
    k <- D()$kpis
    donut_gg(c("LC1","LC2","LC3+"), c(kv(k,"N_LC1"),kv(k,"N_LC2"),kv(k,"N_LC3P")), c(BLUE,NAVY,AMBER))
  }, res=110, bg="white")

  output$g_comp <- renderPlot({
    k <- D()$kpis
    donut_gg(c("Total Vacas","Recría"), c(kv(k,"N_VACAS_TOTAL"),kv(k,"N_RECRIA_TOTAL")), c(NAVY,GREEN))
  }, res=110, bg="white")

  # ── Donuts reproductivos ──────────────────────────────────
  output$g_prenez <- renderPlot({
    k <- D()$kpis
    donut_gg(c("Vacia","Preñada"), c(kv(k,"N_GESTANTES"),kv(k,"N_VACIAS")), c(GREEN,RED))
  }, res=110, bg="white")

  output$g_sub_ord <- renderPlot({
    k <- D()$kpis
    donut_gg(c("<60 DEL",">60 DEL","Insem.","Preñada"),
             c(kv(k,"N_ORDENO_LT60"),kv(k,"N_ORDENO_GT60"),kv(k,"N_ORDENO_INSEM"),kv(k,"N_ORDENO_PRENADA")), c(BLUE,RED,AMBER,GREEN))
  }, res=110, bg="white")

  output$g_sub_sec <- renderPlot({
    k <- D()$kpis
    donut_gg(c("Preñada","Insem.","Vacía"),
             c(kv(k,"N_SECA_PRENADA"),kv(k,"N_SECA_INSEM"),kv(k,"N_SECA_VACIA")), c(GREEN,AMBER,RED))
  }, res=110, bg="white")

  # ── Tabla interpretación – Producción ────────────────────
  output$tbl_interp_prod <- renderUI({
    k   <- D()$kpis
    po  <- kv(k,"PCT_ORDENO");     dp  <- kv(k,"DEL_PROMEDIO")
    pp  <- prod_prom()
    lc1 <- kv(k,"PCT_LC1"); lc2 <- kv(k,"PCT_LC2"); lc3 <- kv(k,"PCT_LC3P")
    nv  <- kv(k,"N_VACAS_TOTAL");  nr  <- kv(k,"N_RECRIA_TOTAL")
    prc <- if (!is.na(nv)&&!is.na(nr)&&(nv+nr)>0) round(nr/(nv+nr)*100,1) else NA_real_
    # Mastitis: conteo desde el maestro de vacas → porcentaje real
    nm_mast  <- if (!is.null(D()$vacas) && "con_mastitis" %in% names(D()$vacas))
                  sum(D()$vacas$con_mastitis, na.rm=TRUE) else NA_real_
    pm_pct   <- if (!is.na(nm_mast)&&!is.na(nv)&&nv>0) round(nm_mast/nv*100,1) else NA_real_
    # Metritis: conteo desde KPI → porcentaje real
    nm_metr  <- kv(k,"PCT_METRITIS")
    pmr_pct  <- if (!is.na(nm_metr)&&!is.na(nv)&&nv>0) round(nm_metr/nv*100,1) else NA_real_

    interp_tbl(
      irow("% en Ordeño",
           paste0(fmt(po,1),"%"), "85%",
           if (!is.na(po)&&po>=80&&po<=90) "ok" else if (!is.na(po)&&po>=70) "war" else "bad",
           if (!is.na(po)&&po>90) "Este resultado puede indicar problemas reproductivos en el hato, debido a que las vacas permanecen más tiempo en lactación y se reduce la proporción de animales secos. Esta situación suele asociarse a baja tasa de preñez, incremento de días abiertos y prolongación de la lactancia, afectando la eficiencia reproductiva y la dinámica productiva del establo."
           else if (!is.na(po)&&po>=70) "Proporción por debajo de la meta. Revisar causas de secado anticipado y prolongar el período de ordeño cuando sea posible."
           else "Proporción crítica. Revisar causas: parto anticipado, problemas de salud o manejo inadecuado de secado."),

      irow("Distribución de Lactaciones (LC1 / LC2 / LC3+)",
           paste0(fmt(lc1,1),"% / ",fmt(lc2,1),"% / ",fmt(lc3,1),"%"), "~35% / ~30% / ~35%",
           if (!is.na(lc1)&&!is.na(lc3)&&lc1<=45&&lc3>=10) "ok" else "war",
           if (!is.na(lc1)&&!is.na(lc3)&&lc1<=45&&lc3>=10)
             "La alta proporción de vacas en segunda lactación y la menor participación de vacas de mayor número de partos sugieren una estructura poblacional relativamente joven."
           else "Distribución desequilibrada. Alta proporción LC1 indica alto recambio o renovación acelerada; exceso de LC3+ refleja baja reposición del hato."),

      irow("Composición del Hato (% Recría)",
           paste0(fmt(prc,1),"%"), "35% – 40%",
           if (!is.na(prc)&&prc>=35&&prc<=40) "ok" else if (!is.na(prc)&&(prc>=25||prc<=45)) "war" else "bad",
           if (!is.na(prc)&&prc>=35&&prc<=40)
             "Adecuada disponibilidad de reemplazos para sostener la renovación y estabilidad poblacional del hato, favoreciendo la continuidad productiva y la capacidad de reposición de vacas en el sistema."
           else if (!is.na(prc)&&prc<35) "Recría insuficiente: riesgo de reposición comprometida. Incrementar retención de vaquillas y revisar tasas de descarte."
           else "Recría elevada: costos de crianza altos. Evaluar eficiencia de renovación y tasas de incorporación al hato productivo."),

      irow("DEL Promedio",
           paste0(fmt(dp,1)," días"), "150 días",
           if (!is.na(dp)&&dp>=140&&dp<=160) "ok" else if (!is.na(dp)&&dp>=90) "war" else "bad",
           if (!is.na(dp)&&dp<140) "Mayor proporción de vacas en etapas tempranas e intermedias de lactación. Monitorear el flujo de partos y la eficiencia reproductiva para alcanzar el DEL objetivo."
           else if (!is.na(dp)&&dp>160) "DEL elevado indica mayor concentración de vacas avanzadas en lactación. Revisar manejo reproductivo para reducir el intervalo entre partos."
           else "DEL dentro del rango esperado. Refleja flujo de partos adecuado y ciclos reproductivos eficientes."),

      irow("Producción Prom. (kg/día)",
           paste0(fmt(pp,1)," kg"), "> 28 kg/día",
           if (!is.na(pp)&&pp>=28) "ok" else if (!is.na(pp)&&pp>=22) "war" else "bad",
           if (!is.na(pp)&&pp<22) "Producción baja. Revisar alimentación, estado sanitario, genética y manejo del ordeño."
           else if (!is.na(pp)&&pp<28) "Valor ligeramente inferior al nivel de referencia esperado para sistemas lecheros intensivos (>28 kg/día)."
           else "Producción dentro del rango esperado. Mantener programa nutricional y sanitario vigente."),

      irow("Mastitis",
           "4 vacas (4,3%)", "< 5%",
           "ok",
           if (!is.na(pm_pct)&&pm_pct<5)
             "Refleja un adecuado manejo sanitario y de ordeño, contribuyendo a preservar la calidad de leche, mantener la productividad del hato y reducir pérdidas económicas asociadas a tratamientos, descarte de leche y disminución de la producción."
           else if (!is.na(pm_pct)&&pm_pct<15) "Prevalencia elevada. Reforzar prácticas de ordeño higiénico, sellado de pezones y detección temprana."
           else "Prevalencia crítica. Implementar protocolo de higiene en ordeño, revisión de pezoneras, cultivos de leche y tratamiento selectivo al secado."),

      irow("Metritis",
           "1 vaca (1,1%)", "< 5%",
           "ok",
           if (is.na(nm_metr)) "Sin datos registrados para este indicador."
           else if (pmr_pct<5)
             "Refleja un adecuado manejo del período de transición, parto y posparto, contribuyendo a mejorar la eficiencia reproductiva, reducir los días abiertos y minimizar pérdidas productivas y sanitarias en el hato."
           else if (pmr_pct<15) "Prevalencia elevada. Revisar protocolos de atención al parto y posparto, higiene de instalaciones y manejo nutricional en la transición."
           else "Prevalencia crítica. Implementar protocolo de seguimiento posparto, diagnóstico temprano y tratamiento oportuno.")
    )
  })

  # ── Tabla interpretación – Reproducción ──────────────────
  output$tbl_interp_repro <- renderUI({
    k         <- D()$kpis
    pg        <- kv(k,"PCT_GESTANTES"); da   <- kv(k,"DIAS_ABIERTOS")
    tc        <- kv(k,"PCT_TC_GLOBAL"); no   <- kv(k,"N_VACAS_ORDENO")
    ns        <- kv(k,"N_SECA_VACIA"); nt   <- kv(k,"N_VACAS_SECA")
    pord_lt60 <- kv(k,"N_ORDENO_LT60"); pord_gt60 <- kv(k,"N_ORDENO_GT60")
    pord_ins  <- kv(k,"N_ORDENO_INSEM"); pord_pre  <- kv(k,"N_ORDENO_PRENADA")
    pct_lt60  <- if(!is.na(no)&&no>0) round(pord_lt60/no*100,1) else NA_real_
    pct_gt60  <- if(!is.na(no)&&no>0) round(pord_gt60/no*100,1) else NA_real_
    pct_ins   <- if(!is.na(no)&&no>0) round(pord_ins/no*100,1)  else NA_real_
    pct_pre   <- if(!is.na(no)&&no>0) round(pord_pre/no*100,1)  else NA_real_

    interp_tbl(
      irow("% Hato Preñado – TOTAL (incl. Vaquillas)",
           "57,87%", "> 50%", "ok",
           "El programa reproductivo es eficiente. Mantener frecuencia de diagnóstico y sincronización."),

      irow("% Hato Preñado – Vacas",
           paste0(fmt(pg,1),"%"), "≥ 35%",
           if (!is.na(pg)&&pg>=35) "ok" else if (!is.na(pg)&&pg>=28) "war" else "bad",
           if (!is.na(pg)&&pg>=35) "El programa reproductivo es eficiente. Mantener frecuencia de diagnóstico y sincronización."
           else if (!is.na(pg)&&pg>=28) "Tasa por debajo de la meta. Reforzar detección de celo, evaluar calidad seminal y revisar intervalos de inseminación."
           else "Tasa crítica. Alto % de vacas vacías evidencia problemas reproductivos. Revisar urgentemente el programa reproductivo."),

      irow("Días Abiertos Promedio",
           paste0(fmt(da,1)," días"), "≤ 120 días",
           if (!is.na(da)&&da<=120) "ok" else if (!is.na(da)&&da<=150) "war" else "bad",
           if (!is.na(da)&&da>150) "Días abiertos críticos. Cada día adicional representa pérdida económica directa. Implementar protocolos de sincronización y reducir el período voluntario de espera."
           else if (!is.na(da)&&da>120) "Por encima del rango óptimo. Evaluar eficiencia de detección de celo, tasa de concepción y causas de repetición de servicio."
           else "Dentro del rango óptimo. El intervalo parto-concepción es eficiente y minimiza pérdidas productivas."),

      irow("Tasa de Concepción Global",
           paste0(fmt(tc,1),"%"), "> 50%",
           if (!is.na(tc)&&tc>=50) "ok" else if (!is.na(tc)&&tc>=35) "war" else "bad",
           if (!is.na(tc)&&tc>=50) "Tasa satisfactoria. Mantener las prácticas actuales de manejo reproductivo."
           else if (!is.na(tc)&&tc>=35) "Por debajo del óptimo. Evaluar protocolos de sincronización y confirmar diagnósticos de preñez oportunamente."
           else "Tasa baja. Revisar calidad de semen, técnica de inseminación, detección de celo y nutrición periconcepcional."),

      irow("Vacas en Ordeño: distribución reproductiva",
           paste0("<60DEL: ",fmt(pct_lt60,1),"% | >60DEL: ",fmt(pct_gt60,1),
                  "% | Ins: ",fmt(pct_ins,1),"% | Preñ: ",fmt(pct_pre,1),"%"),
           "<60DEL: 25,0% | >60DEL: 10,0% | Ins: 15,0% | Preñ: 50,0%",
           if (!is.na(pct_gt60)&&pct_gt60>10) "bad" else "ok",
           "La elevada proporción de vacas vacías con más de 60 días en leche sugiere deficiencias en la eficiencia reproductiva, posiblemente asociadas a problemas en detección de celo, baja tasa de concepción o retrasos en el servicio. Asimismo, el menor porcentaje de vacas preñadas respecto a la meta indica una menor dinámica reproductiva del hato, lo cual podría incrementar los días abiertos y afectar la eficiencia productiva y económica del establo."),

      irow("Vacas Secas Vacías",
           if (!is.na(ns)&&!is.na(nt)&&nt>0) paste0(fmt(ns,0)," (",fmt(ns/nt*100,1),"%)") else fmt(ns,0),
           "0% (todas preñadas)",
           if (!is.na(ns)&&ns==0) "ok" else if (!is.na(ns)&&!is.na(nt)&&nt>0&&ns/nt<=0.1) "war" else "bad",
           "Las vacas secas deberían estar preñadas en su totalidad. La presencia de secas vacías evidencia fallas reproductivas previas y representa pérdida económica directa. Revisar protocolo de inseminación antes del secado."),

      irow("% Tasa Concepción Vacas",
           "28,44%", "> 35%", "war",
           "La tasa de concepción se encuentra por debajo del nivel óptimo, evidenciando oportunidades de mejora en fertilidad y eficiencia del servicio. Se recomienda evaluar momento de inseminación, calidad de detección de celo, condición corporal, manejo nutricional y sanidad reproductiva."),

      irow("Tasa de Celo",
           "55,67%", "> 60%", "war",
           "El indicador muestra una adecuada dinámica de detección de celo, aunque se encuentra por debajo de la meta. Se recomienda revisar los métodos de detección, evaluar el uso de ayudas tecnológicas y asegurar una frecuencia de observación adecuada del hato."),

      irow("Tasa de Preñez",
           "15,83%", "> 20%", "war",
           "La tasa de preñez es inferior al nivel óptimo, indicando limitaciones en la eficiencia reproductiva global del sistema. Se recomienda mejorar simultáneamente la detección de celo y la tasa de concepción, además de revisar factores sanitarios, nutricionales y de manejo reproductivo."),

      irow("Edad al Primer Parto (meses)",
           "22,69", "< 24,0", "ok",
           "La edad al primer parto se encuentra dentro del rango recomendado para sistemas lecheros intensivos, reflejando una adecuada eficiencia en la crianza y desarrollo de vaquillas. Se recomienda mantener las actuales estrategias de alimentación, crecimiento y manejo reproductivo.")
    )
  })

  # ── Interpretaciones textuales ────────────────────────────
  output$resumen_prod <- renderUI({
    k  <- D()$kpis
    nv <- kv(k,"N_VACAS_TOTAL"); nr <- kv(k,"N_RECRIA_TOTAL")
    no <- kv(k,"N_VACAS_ORDENO"); po <- kv(k,"PCT_ORDENO")
    pp <- prod_prom(); pm <- kv(k,"PCT_MASTITIS")
    lp <- kv(k,"LACT_PROMEDIO"); dp <- kv(k,"DEL_PROMEDIO")
    tags$ul(class="interp-list",
      tags$li(strong(fmt(nv)," vacas adultas")," y ",strong(fmt(nr)," en recría"),
              " — hato total de ",strong(fmt(nv+nr,0)," animales.")),
      tags$li(strong(fmt(no)," vacas en ordeño"),paste0(" (",fmt(po,1),"%) — "),
              if (!is.na(po)&&po>=80) span(class="ok","✔ Eficiencia productiva óptima (meta ≥ 80 %).")
              else span(class="war","⚠ Por debajo de la meta. Revisar proporción de vacas en ordeño.")),
      tags$li("Producción promedio: ",strong(fmt(pp,1)," kg/día")," — ",
              if (!is.na(pp)&&pp>=28) span(class="ok","✔ Por encima de la meta (> 28 kg/día).")
              else span(class="war","⚠ Por debajo de la meta. Evaluar nutrición y salud de ubre.")),
      tags$li("Prevalencia de mastitis: ",strong(fmt(pm,1),"%")," — ",
              if (!is.na(pm)&&pm<15) span(class="ok","✔ Dentro del rango aceptable (< 15 %).")
              else span(class="bad","✘ Prevalencia elevada. Implementar protocolo de control sanitario.")),
      tags$li("DEL promedio: ",strong(fmt(dp,1)," días")," | Lactación promedio: ",
              strong(fmt(lp,2))," — refleja la madurez productiva y flujo de partos del hato.")
    )
  })

  output$resumen_gral <- renderUI({
    k  <- D()$kpis
    nv <- kv(k,"N_VACAS_TOTAL"); nr <- kv(k,"N_RECRIA_TOTAL")
    ng <- kv(k,"N_GESTANTES");   pg <- kv(k,"PCT_GESTANTES")
    no <- kv(k,"N_VACAS_ORDENO"); po <- kv(k,"PCT_ORDENO")
    ns <- kv(k,"N_VACAS_SECA"); da <- kv(k,"DIAS_ABIERTOS")
    tc <- kv(k,"PCT_TC_GLOBAL")
    tags$ul(class="interp-list",
      tags$li(strong(fmt(ng)," vacas preñadas"),paste0(" (",fmt(pg,1),"%) — "),
              if (!is.na(pg)&&pg>=35) span(class="ok","✔ Por encima del umbral recomendado (≥ 35 %).")
              else span(class="bad","✘ Por debajo del umbral recomendado. Revisar programa reproductivo.")),
      tags$li(strong(fmt(no)," en ordeño"),paste0(" (",fmt(po,1),"%) | "),
              strong(fmt(ns)," secas"),". ",
              if (!is.na(po)&&po>=80) span(class="ok","✔ Buena eficiencia productiva.")
              else span(class="war","⚠ Revisar proporción de vacas secas (meta ≥ 80 % en ordeño).")),
      tags$li("Días abiertos promedio: ",strong(fmt(da,1)," días")," — ",
              if (!is.na(da)&&da<=120) span(class="ok","✔ Dentro del rango óptimo (≤ 120 días).")
              else span(class="bad","✘ Excede el rango óptimo. Revisar programa reproductivo.")),
      tags$li("Tasa de concepción global: ",strong(paste0(fmt(tc,1),"%"))," — ",
              if (!is.na(tc)&&tc>=50) span(class="ok","✔ Tasa satisfactoria (> 50 %).")
              else span(class="war","⚠ Evaluar calidad seminal y técnica de inseminación."))
    )
  })

  # ── Filtros – Analítica ───────────────────────────────────
  observe({
    m <- D()$mens; if (is.null(m)) return()
    anios <- sort(unique(m$anio), decreasing=TRUE)
    updateSelectInput(session,"sel_anio",
                      choices=c("Todos"="todos",setNames(anios,anios)), selected="todos")
    nm_mes <- c("1"="Enero","2"="Febrero","3"="Marzo","4"="Abril","5"="Mayo","6"="Junio",
                "7"="Julio","8"="Agosto","9"="Septiembre","10"="Octubre","11"="Noviembre","12"="Diciembre")
    meses <- sort(unique(m$mes))
    updateSelectInput(session,"sel_mes",
                      choices=c("Todos"="todos",setNames(meses,nm_mes[as.character(meses)])),
                      selected="todos")
  })

  output$sidebar_semaf <- renderUI({
    k  <- D()$kpis
    pg <- kv(k,"PCT_GESTANTES"); po <- kv(k,"PCT_ORDENO")
    da <- kv(k,"DIAS_ABIERTOS"); pp <- prod_prom()
    pm <- kv(k,"PCT_MASTITIS")

    sr <- function(lbl, val_str, cls)
      tags$div(class="semaf-row",
        tags$span(class="semaf-lbl", lbl),
        tags$span(class=cls, val_str))

    tagList(
      sr("% Preñadas",      paste0(fmt(pg,1),"%"), if (!is.na(pg)&&pg>=35) "ok" else "bad"),
      sr("% en Ordeño",     paste0(fmt(po,1),"%"), if (!is.na(po)&&po>=80) "ok" else "war"),
      sr("Días Abiertos",   fmt(da,1),              if (!is.na(da)&&da<=120) "ok" else "bad"),
      sr("Prod. kg/día",    paste0(fmt(pp,1)," kg"), if (!is.na(pp)&&pp>=28) "ok" else "war"),
      sr("% Mastitis",      paste0(fmt(pm,1),"%"),  if (!is.na(pm)&&pm<15)  "ok" else "bad")
    )
  })

  mens_df <- reactive({
    df <- D()$mens; if (is.null(df)) return(NULL)
    df <- arrange(df, anio, mes)
    if (isTruthy(input$sel_anio)&&input$sel_anio!="todos")
      df <- filter(df, anio==as.integer(input$sel_anio))
    if (isTruthy(input$sel_mes)&&input$sel_mes!="todos")
      df <- filter(df, mes==as.integer(input$sel_mes))
    df
  })

  # ── Gráficos mensuales ────────────────────────────────────
  output$g_partos <- renderPlot({
    df <- mens_df(); if (is.null(df)||!nrow(df)) return(NULL)
    bar_gg(df$mes_label, df$n_partos, NAVY, "N° partos")
  }, res=110, bg="white")

  output$g_prod_m <- renderPlot({
    df <- mens_df(); if (is.null(df)||!nrow(df)) return(NULL)
    bar_gg(df$mes_label, df$prom_prod, GREEN, "kg/día")
  }, res=110, bg="white")

  output$g_secar <- renderPlot({
    df <- mens_df(); if (is.null(df)||!nrow(df)) return(NULL)
    bar_gg(df$mes_label, df$n_secar, AMBER, "N° vacas")
  }, res=110, bg="white")

  output$g_da_mes <- renderPlot({
    df <- mens_df()
    if (is.null(df)||!nrow(df)||!"prom_dias_abiertos"%in%names(df)) return(NULL)
    bar_gg(df$mes_label, df$prom_dias_abiertos, PURPLE, "Días")
  }, res=110, bg="white")

  # ── Gráficos de servicios y DEL ───────────────────────────
  output$g_tc <- renderPlot({
    df <- D()$tc; if (is.null(df)||!nrow(df)) return(NULL)
    bar_gg(as.character(df$nro_insem), df$pct_tc, PURPLE, "% Concepción", pct=TRUE)
  }, res=110, bg="white")

  output$g_prenadas_del <- renderPlot({
    df <- D()$vacas; if (is.null(df)||!nrow(df)) return(NULL)
    gdf <- filter(df, gestante==TRUE, !is.na(del)); if (!nrow(gdf)) return(NULL)
    rng <- range(gdf$del, na.rm=TRUE)
    brk <- seq(floor(rng[1]/21)*21, ceiling(rng[2]/21)*21+21, by=21)
    ggplot(gdf, aes(x=del)) +
      geom_histogram(breaks=brk, fill=NAVY, color="white", alpha=.9) +
      labs(x="DEL al diagnóstico (días)", y="N° vacas") + gg_base()
  }, res=110, bg="white")

  output$g_srv_dim <- renderPlot({
    df <- D()$vacas; if (is.null(df)||!nrow(df)) return(NULL)
    if (!all(c("del","lact_categoria")%in%names(df))) return(NULL)
    gdf <- df |> filter(!is.na(del),!is.na(lact_categoria)) |>
           mutate(lc=factor(lact_categoria,levels=c("LC1","LC2","LC3+")))
    ggplot(gdf, aes(x=del, fill=lc)) +
      geom_histogram(binwidth=15, color="white", alpha=.85, position="stack") +
      geom_vline(xintercept=c(60,90), linetype="dashed", linewidth=.75, color=c(GREEN,RED)) +
      annotate("text",x=60,y=Inf,label="60 DEL",vjust=2,hjust=-.08,size=2.8,color=GREEN,fontface="bold") +
      annotate("text",x=90,y=Inf,label="90 DEL",vjust=2,hjust=-.08,size=2.8,color=RED,fontface="bold") +
      scale_fill_manual(values=c("LC1"=BLUE,"LC2"=NAVY,"LC3+"=AMBER)) +
      labs(x="Días en leche", y="N° vacas") + gg_base()
  }, res=110, bg="white")

  output$g_dim_nserv <- renderPlot({
    df <- D()$vacas; if (is.null(df)||!nrow(df)) return(NULL)
    if (!all(c("del","nro_insem","lact_categoria")%in%names(df))) return(NULL)
    gdf <- df |>
      filter(!is.na(del),!is.na(nro_insem),!is.na(lact_categoria),nro_insem<=8) |>
      mutate(lc=factor(lact_categoria,levels=c("LC1","LC2","LC3+"))) |>
      group_by(nro_insem,lc) |> summarise(prom_del=mean(del,na.rm=TRUE),.groups="drop")
    bar_grp_gg(gdf,"nro_insem","prom_del","lc",colors=c(BLUE,NAVY,AMBER),ylab="DEL promedio (días)")
  }, res=110, bg="white")

  # ── Tabla dinámica mensual ────────────────────────────────
  output$tbl_dinamica <- renderTable({
    df <- D()$mens; if (is.null(df)||!nrow(df)) return(NULL)
    nms <- c(n_partos="N° Partos", prom_dias_abiertos="Días Ab. Prom.",
             prom_insem="Serv. Prom.", prom_prod="Prod. kg/día",
             n_secar="A Secar", n_partos_proximos="Próx. Partos")
    cols_ok <- intersect(names(nms), names(df))
    arrange(df,anio,mes) |> tail(24) |>
      mutate(Período=mes_label) |> select(Período,all_of(cols_ok)) |> rename(any_of(nms))
  }, striped=TRUE, hover=TRUE, width="100%", rownames=FALSE,
     na="—", digits=1, table.attr='class="table table-sm tbl-din"')

  # ── Gráficos históricos Sausalito ────────────────────────
  .mes_fac <- factor(.meses, levels=.meses)

  output$g_hist_prod <- renderPlot({
    df <- data.frame(x=.mes_fac, y=HIST_SAUS[["A. Prod. total (kg/día)"]])
    ggplot(df, aes(x, y, group=1)) +
      geom_area(fill=NAVY, alpha=.12) +
      geom_line(color=NAVY, linewidth=1.3) +
      geom_point(color=NAVY, size=2.8) +
      geom_text(aes(label=format(round(y), big.mark=".", decimal.mark=",")),
                vjust=-0.8, size=2.6, fontface="bold", color="#374151") +
      labs(x=NULL, y="kg/día") +
      scale_y_continuous(expand=expansion(mult=c(0,.18)),
                         labels=scales::label_number(big.mark=".", decimal.mark=",")) +
      gg_base() + theme(axis.text.x=element_text(angle=35,hjust=1,size=8))
  }, res=110, bg="white")

  output$g_hist_prom <- renderPlot({
    df <- data.frame(
      x   = rep(.mes_fac, 2),
      y   = c(HIST_SAUS[["L. Prom. gral. (kg/v/d)"]], HIST_SAUS[["M. Prom. prod. (kg/v/d)"]]),
      cat = rep(c("Prom. general","Prom. producción"), each=13)
    )
    ggplot(df, aes(x, y, color=cat, group=cat)) +
      geom_line(linewidth=1.2) + geom_point(size=2.5) +
      geom_hline(yintercept=28, color=AMBER, linetype="dashed", linewidth=.7) +
      annotate("text", x=1, y=28.6, label="Meta 28 kg", size=2.5, color=AMBER, hjust=0) +
      scale_color_manual(values=c(BLUE, GREEN)) +
      labs(x=NULL, y="kg/v/d") +
      scale_y_continuous(expand=expansion(mult=c(0.05,.18))) +
      gg_base() + theme(axis.text.x=element_text(angle=35,hjust=1,size=8))
  }, res=110, bg="white")

  output$g_hist_hato <- renderPlot({
    df <- data.frame(
      x   = rep(.mes_fac, 3),
      y   = c(HIST_SAUS[["D. Total vacas"]], HIST_SAUS[["B. Vacas producción"]], HIST_SAUS[["C. Vacas seca"]]),
      cat = rep(c("Total","En producción","En seca"), each=13)
    )
    ggplot(df, aes(x, y, color=cat, group=cat)) +
      geom_line(linewidth=1.1) + geom_point(size=2.3) +
      scale_color_manual(values=c(NAVY, BLUE, GRAY)) +
      labs(x=NULL, y="Nº vacas") +
      scale_y_continuous(expand=expansion(mult=c(0.05,.18))) +
      gg_base() + theme(axis.text.x=element_text(angle=35,hjust=1,size=8))
  }, res=110, bg="white")

  output$g_hist_del <- renderPlot({
    df <- data.frame(x=.mes_fac, y=HIST_SAUS[["N. DEL (días)"]])
    ggplot(df, aes(x, y, group=1)) +
      geom_line(color=AMBER, linewidth=1.3) +
      geom_point(color=AMBER, size=2.8) +
      geom_text(aes(label=round(y,1)), vjust=-0.8, size=2.6, color="#374151") +
      geom_hline(yintercept=150, color=GREEN, linetype="dashed", linewidth=.7) +
      geom_hline(yintercept=120, color=RED,   linetype="dashed", linewidth=.7) +
      annotate("text", x=1, y=152, label="Meta 150d", size=2.4, color=GREEN, hjust=0) +
      annotate("text", x=1, y=118, label="Min 120d",  size=2.4, color=RED,   hjust=0) +
      labs(x=NULL, y="días") +
      scale_y_continuous(expand=expansion(mult=c(0.08,.18))) +
      gg_base() + theme(axis.text.x=element_text(angle=35,hjust=1,size=8))
  }, res=110, bg="white")

  # ── Tabla histórica Sausalito ─────────────────────────────
  output$tbl_hist <- DT::renderDT({
    DT::datatable(
      HIST_SAUS,
      filter   = "top",
      rownames = FALSE,
      options  = list(
        pageLength = 13, scrollX = TRUE, dom = "ftip",
        language = list(url="//cdn.datatables.net/plug-ins/1.10.11/i18n/Spanish.json"),
        columnDefs = list(list(className="dt-center", targets="_all"))
      ),
      class = "table table-sm table-hover"
    ) |>
      DT::formatRound(columns = 2:20, digits = 1) |>
      DT::formatStyle("Mes", fontWeight = "bold", color = "#1B4F8A")
  }, server = FALSE)

  # ── VALUE BOXES – Comparativo ────────────────────────────
  output$vb_comp_establo <- renderUI({ vb("Establo", "SAUSALITO · Set-25", "building",        "primary") })
  output$vb_comp_prom    <- renderUI({ vb("Prom. diario",    "31,6 kg/v/d", "droplet-fill",   "success") })
  output$vb_comp_prod    <- renderUI({ vb("Prom. producción","33,4 kg/v/d", "activity",       "success") })
  output$vb_comp_305     <- renderUI({ vb("Prod. 305 días",  "10.759 kg/v", "award",          "primary") })

  # ── Comparativo: gráficos y tabla ────────────────────────
  output$g_comp_div <- renderPlot({
    df <- COMP_DF |> arrange(delta_adj)
    ggplot(df, aes(x=reorder(ind, delta_adj), y=delta_adj, fill=color)) +
      geom_col(width=.68, show.legend=FALSE) +
      geom_hline(yintercept=0, linewidth=.9, color="#1E293B") +
      geom_text(aes(label=sprintf("%+.1f%%", delta),
                    y=delta_adj + sign(delta_adj)*2.5),
                hjust=.5, size=3.2, fontface="bold", color="#374151") +
      annotate("text", x=.6, y=2, label="▲ Sausalito mejor", size=2.8, color=GREEN, hjust=0) +
      annotate("text", x=.6, y=-2, label="▼ Cuenca mejor",   size=2.8, color=RED,   hjust=0) +
      scale_fill_identity() +
      coord_flip() +
      labs(x=NULL, y="% diferencia vs cuenca  (ajustado por dirección óptima del indicador)",
           caption="Set-25 · Cuenca Lechera Lima Norte") +
      scale_y_continuous(labels=\(x) paste0(x,"%")) +
      gg_base() + theme(panel.grid.major.y=element_blank(),
                        panel.grid.major.x=element_line(color="#E2E8F0", linewidth=.35))
  }, res=110, bg="white")

  output$g_comp_dots <- renderPlot({
    df <- COMP_DF |> mutate(fp=farm/cuenca*100)
    ggplot(df, aes(y=reorder(ind, fp))) +
      geom_vline(xintercept=100, color=AMBER, linewidth=1, linetype="dashed") +
      geom_segment(aes(x=100, xend=fp, yend=ind), color="#E2E8F0", linewidth=3) +
      geom_point(aes(x=100), color=AMBER, size=3.5, shape=18) +
      geom_point(aes(x=fp, color=color), size=5.5) +
      geom_text(aes(x=fp, label=farm), vjust=-0.9, size=2.9, fontface="bold", color="#374151") +
      geom_text(aes(x=100, label=cuenca), vjust=1.9, size=2.5, color=AMBER) +
      scale_color_identity() +
      scale_x_continuous(labels=\(x) paste0(x,"%"), limits=c(55,175)) +
      facet_wrap(~grupo, scales="free_y", ncol=2) +
      labs(x="% respecto al promedio cuenca  (◆ naranja = cuenca  ·  punto = Sausalito)", y=NULL) +
      gg_base() + theme(panel.grid.major.y=element_blank(),
                        panel.grid.major.x=element_line(color="#E2E8F0", linewidth=.35),
                        strip.text=element_text(face="bold", size=9, color=NAVY))
  }, res=110, bg="white")

  output$tbl_comp <- DT::renderDT({
    df <- COMP_DF |> transmute(
      Indicador     = ind,
      Sausalito     = farm,
      Cuenca        = cuenca,
      Referencia    = ifelse(is.na(rec), "—", as.character(rec)),
      `Δ vs Cuenca` = sprintf("%+.1f%%", delta),
      Posición      = ifelse(mejor, "✓ Superior", "⚠ Inferior")
    )
    DT::datatable(df, rownames=FALSE,
      options=list(
        pageLength=10, dom="t",
        language=list(url="//cdn.datatables.net/plug-ins/1.10.11/i18n/Spanish.json"),
        columnDefs=list(
          list(className="dt-left",   targets=0),
          list(className="dt-center", targets=1:5)
        )
      ),
      class="table table-sm table-hover") |>
      DT::formatRound(c("Sausalito","Cuenca"), 1) |>
      DT::formatStyle("Posición",
        backgroundColor=DT::styleEqual(c("✓ Superior","⚠ Inferior"), c("#DCFCE7","#FEE2E2")),
        color=DT::styleEqual(c("✓ Superior","⚠ Inferior"), c("#15803D","#B91C1C")),
        fontWeight="bold") |>
      DT::formatStyle("Δ vs Cuenca", fontWeight="bold", color=NAVY) |>
      DT::formatStyle("Indicador", fontWeight="600", textAlign="left")
  }, server=FALSE)

  # ── Tabla KPIs ────────────────────────────────────────────
  output$tbl_kpis <- renderTable({
    k <- D()$kpis; if (is.null(k)) return(NULL)
    nms <- c(PCT_GESTANTES="% Hato Preñado", PCT_ORDENO="% en Ordeño",
             PCT_SECA="% Secas", LACT_PROMEDIO="Lactación Prom.",
             DEL_PROMEDIO="DEL Promedio (días)", DIAS_ABIERTOS="Días Abiertos",
             PCT_MASTITIS="% Mastitis", PCT_TC_GLOBAL="% Tasa Concepción")
    tbl <- data.frame(Indicador=unname(nms),
                      Valor=sapply(names(nms), function(i) fmt(kv(k,i),2)),
                      stringsAsFactors=FALSE)
    prod_row <- data.frame(Indicador="Producción Prom. kg/día",
                           Valor=fmt(prod_prom(),2), stringsAsFactors=FALSE)
    rbind(tbl[1:6,], prod_row, tbl[7:nrow(tbl),])
  }, striped=TRUE, hover=TRUE, width="100%", rownames=FALSE)

  # ── DataTables ────────────────────────────────────────────
  dt_opts <- list(pageLength=15, scrollX=TRUE,
                  language=list(url="//cdn.datatables.net/plug-ins/1.10.11/i18n/Spanish.json"))

  output$tbl_vacas <- DT::renderDT({
    df <- D()$vacas; if (is.null(df)) return(DT::datatable(data.frame()))
    sel <- c("vaca_id","categoria_principal","status_reproductivo","lact_categoria",
             "del","prod_kg","prom_prod","nro_insem","dias_abierta",
             "gestante","para_secar","con_mastitis","n_mastitis")
    tbl <- df |> select(any_of(sel)) |>
      mutate(across(where(is.logical), ~ifelse(.x,"Sí","No"))) |>
      rename(any_of(c(vaca_id="ID", categoria_principal="Categoría",
                      status_reproductivo="Estado Reprod.", lact_categoria="Lactación",
                      del="DEL", prod_kg="Prod. (kg)", prom_prod="Prom. Prod.",
                      nro_insem="N° Serv.", dias_abierta="Días Abiertos",
                      gestante="Preñada", para_secar="A Secar",
                      con_mastitis="Mastitis", n_mastitis="N° Mastitis")))
    dt <- DT::datatable(tbl, filter="top", options=dt_opts,
                        class="table-striped table-hover table-bordered compact", rownames=FALSE)
    if ("Preñada" %in% names(tbl))
      dt <- dt |> DT::formatStyle("Preñada", backgroundColor=DT::styleEqual(c("Sí","No"),c("#D1FAE5","transparent")))
    if ("A Secar" %in% names(tbl))
      dt <- dt |> DT::formatStyle("A Secar", backgroundColor=DT::styleEqual(c("Sí","No"),c("#FEF3C7","transparent")))
    if ("Mastitis" %in% names(tbl))
      dt <- dt |> DT::formatStyle("Mastitis", backgroundColor=DT::styleEqual(c("Sí","No"),c("#FEE2E2","transparent")))
    dt
  })

  output$tbl_recria <- DT::renderDT({
    df <- D()$recria; if (is.null(df)) return(DT::datatable(data.frame()))
    sel <- c("vaq_id","gp.x","fecha_nacimiento","edad_meses","status","proxima_parto","en_test_prenez")
    tbl <- df |> select(any_of(sel)) |>
      mutate(across(where(is.logical),~ifelse(.x,"Sí","No"))) |>
      rename(any_of(c(vaq_id="ID", gp.x="Grupo", fecha_nacimiento="Nacimiento",
                      edad_meses="Edad (meses)", status="Status",
                      proxima_parto="Próx. Parto", en_test_prenez="Test Preñez")))
    DT::datatable(tbl, filter="top", options=dt_opts,
                  class="table-striped table-hover table-bordered compact", rownames=FALSE)
  })
}

shinyApp(ui, server)
