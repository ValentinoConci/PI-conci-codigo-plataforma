# report_module_doc.R

# UI del módulo de reportes
reportModuleUIDoc <- function(id, ids_disponibles) {
  ns <- NS(id)
  bs4TabItem(
    tabName = "reports",
    ## 1) Selector + título dinámico
    fluidRow(
      column(
        width = 3,
        bs4Card(
          title       = "Seleccionar Paciente",
          status      = "info",
          solidHeader = TRUE,
          width       = NULL,
          div(style = "width: 50%;",
              selectizeInput(
                inputId   = ns("report_patient_id"),
                label     = "ID de Paciente:",
                choices   = ids_disponibles,
                selected  = NULL,
                multiple  = FALSE,
                options   = list(
                  placeholder = 'Elige un paciente…',
                  width       = '50%'
                )
              )
          )
        )
      ),
      column(
        width = 6,
        div(style = "padding-top: 4rem;",
            uiOutput(ns("report_header_ui"))
        )
      )
    ),
    ## 2) Metadatos clínicos
    fluidRow(
      bs4Card(
        title       = "Datos Demográficos y Clínica",
        status      = "primary",
        solidHeader = TRUE,
        width       = 12,
        uiOutput(ns("report_metadata"))
      )
    ),
    ## 3) QC Metrics
    fluidRow(
      bs4Card(
        title       = "Control de Calidad",
        status      = "warning",
        solidHeader = TRUE,
        width       = 12,
        bs4Card(
          title       = "Resultados FastQC",
          status      = "warning",
          solidHeader = FALSE,
          collapsible = FALSE,
          width       = 2,
          uiOutput(ns("report_qc_metrics_dl"))
        ),
        bs4Card(
          title       = "Secuenciación: GC% vs Counts",
          status      = "warning",
          solidHeader = FALSE,
          collapsible = FALSE,
          width       = 8,
          plotlyOutput(ns("report_qc_single"), height = "400px")
        ),
        actionButton(
          inputId = ns("qc_help_btn"),
          label   = "Interpretación Resultados",
          icon    = icon("question-circle"),
          style   = "material-flat",
          color   = "warning",
          size    = "lg"
        )
      )
    ),
    ## 4) Perfil Taxonómico
    fluidRow(
      bs4Card(
        title       = "Perfil Taxonómico",
        status      = "success",
        solidHeader = TRUE,
        width       = 12,
        fluidRow(
          column(
            width = 6,
            bs4Card(
              title       = "Filos",
              status      = "success",
              solidHeader = FALSE,
              collapsible = FALSE,
              width       = 12,
              DTOutput(ns("report_filo_rango"))
            ),
            bs4Card(
              title       = "Géneros",
              status      = "success",
              solidHeader = FALSE,
              collapsible = FALSE,
              width       = 12,
              DTOutput(ns("report_genus_rango"))
            )
          ),
          column(
            width = 6,
            bs4Card(
              title       = "Especies",
              status      = "success",
              solidHeader = FALSE,
              collapsible = FALSE,
              width       = 12,
              DTOutput(ns("report_species_rango"))
            )
          )
        ),
        fluidRow(
          column(width = 1),
          bs4Card(
            title       = "Filos",
            status      = "success",
            solidHeader = FALSE,
            collapsible = FALSE,
            width       = 3,
            plotlyOutput(ns("report_filo_top3_compare"), height = "450px")
          ),
          bs4Card(
            title       = "Géneros",
            status      = "success",
            solidHeader = FALSE,
            collapsible = FALSE,
            width       = 3,
            plotlyOutput(ns("report_genus_top3_compare"), height = "450px")
          ),
          bs4Card(
            title       = "Especies",
            status      = "success",
            solidHeader = FALSE,
            collapsible = FALSE,
            width       = 3,
            plotlyOutput(ns("report_species_top3_compare"), height = "450px")
          ),
          column(width = 2)
        )
      )
    ),
    ## 5) Vías Metabólicas
    fluidRow(
      bs4Card(
        title       = "Vías Metabólicas y Clasificaciones",
        status      = "info",
        solidHeader = TRUE,
        width       = 12,
        bs4Card(
          title = "Vías Metabólicas por Clasificación",
          footer = tags$p(
            "[AR = Aging Related] - [AntiAR = Anti-Aging Related]"
          ),
          status = "info",
          solidHeader = FALSE,
          width = 6,
          tabsetPanel(
            id = ns("report_pathways_tabs"),
            tabPanel("AR - NAD Consumo",             DTOutput(ns("report_pathways_NAD_consumo"))),
            tabPanel("AR - Inflamación",             DTOutput(ns("report_pathways_inflamacion"))),
            tabPanel("AR - Oxidación / Glicosilación", DTOutput(ns("report_pathways_oxidacion_glicosilacion"))),
            tabPanel("AntiAR - Anti-Aging",              DTOutput(ns("report_pathways_anti_aging"))),
            tabPanel("AntiAR - Biosíntesis",             DTOutput(ns("report_pathways_biosintesis"))),
            tabPanel("AntiAR - Anti-oxidation",          DTOutput(ns("report_pathways_anti_oxidation")))
          )
        ),
        bs4Card(
          title       = "Comparativa por Clasificación",
          status      = "info",
          solidHeader = FALSE,
          collapsible = FALSE,
          width       = 6,
          column(
            width = 12,
            bs4Card(
              title  = "Aging Related",
              footer = tags$p(
                "El valor del paciente debe encontrarse por ",
                tags$strong("debajo"),
                " de la referencia."
              ),
              status = "info",
              solidHeader = FALSE,
              collapsible = FALSE,
              width  = NULL,
              DTOutput(ns("report_pathways_ageing_related")),
              bs4Callout(
                width = 12,
                title       = "Ageing Related",
                status      = "info",
                solidHeader = FALSE,
                icon        = shiny::icon("chart-bar"),
                tags$p(
                  textOutput(ns("msgageing"))
                )
              )
            ),
            bs4Card(
              title  = "Anti‐Aging Related",
              footer = tags$p(
                "El valor del paciente debe encontrarse por ",
                tags$strong("arriba"),
                " de la referencia."
              ),
              status = "info",
              solidHeader = FALSE,
              collapsible = FALSE,
              width  = NULL,
              DTOutput(ns("report_pathways_antiaging_related")),
              bs4Callout(
                width = 12,
                title       = "Anti Aging Related",
                status      = "info",
                solidHeader = FALSE,
                icon        = shiny::icon("chart-bar"),
                tags$p(
                  textOutput(ns("msgantiaging"))
                )
              )
            )
          )
        )
      )
    ),
    ## 8) Virus
    fluidRow(
      bs4Card(
        title       = "Indicador Virus",
        status      = "purple",
        solidHeader = TRUE,
        width       = 12,
        column(
          width = 7,
          plotOutput(ns("plotVirus"), height = "120px"),
          br(),
          bs4Callout(
            width       = 12,
            title       = "Interpretación presencia de Virus",
            status      = "info",
            solidHeader = FALSE,
            icon        = icon("chart-bar"),
            htmlOutput(ns("mensajeVirus"))
          )
        ),
        column(
          width = 5,
          DTOutput(ns("tablaVirus"))
        )
      )
    ),
    ## INDICES
    fluidRow(
      column( #VARIABILIDAD + CANTIDAD
        width = 6,
        bs4Card(
          title       = "Índice Variabilidad",
          status      = "olive",
          solidHeader = TRUE,
          width       = 12,
          plotOutput(ns("plotVar"), height = "120px"),
          br(),
          bs4Callout(
            width       = 12,
            title       = "Interpretación estado taxonomia",
            status      = "info",
            solidHeader = FALSE,
            icon        = icon("chart-bar"),
            tags$p(textOutput(ns("msgVar"), inline = TRUE))
          )
        ),
        bs4Card(
          title       = "Índice Cantidad",
          status      = "olive",
          solidHeader = TRUE,
          width       = 12,
          
          # Gráfico
          plotOutput(ns("plotScore"), height = "120px"),
          br(),
          
          # Callout único con ambas oraciones
          bs4Callout(
            width = 12,
            title       = "Interpretación estado taxonomia",
            status      = "info",
            solidHeader = FALSE,
            icon        = shiny::icon("chart-bar"),
            tags$p(
              textOutput(ns("msgScore"), inline = TRUE)
            )
          )
        )
      ),
      column( #ENVEJECIMIENTO + TIPO DE PIEL
        width = 6,
        bs4Card(
          title       = "Índice Envejecimiento",
          status      = "olive",
          solidHeader = TRUE,
          width       = 12,
          plotOutput(ns("plotIndice"), height = "120px"),
          br(),
          bs4Callout(
            width       = 12,
            title       = "Interpretación estado microbioma",
            status      = "info",
            solidHeader = FALSE,
            icon        = icon("chart-bar"),
            tags$p(
              textOutput(ns("msgIndice"), inline = TRUE),
              textOutput(ns("subMensaje"), inline = TRUE)
            )
          )
        ),
        bs4Card(
          title       = "Índicador Tipo de Piel",
          status      = "olive",
          solidHeader = TRUE,
          width       = 12,
          plotOutput(ns("plotTipoPiel"), height = "120px"),
          br(),
          bs4Callout(
            width       = 12,
            title       = "Interpretación Indicador",
            status      = "info",
            solidHeader = FALSE,
            icon        = icon("chart-bar"),
            textOutput(ns("mensajeTipoPiel"), inline = TRUE)
          )
        )
      )
    ),
    ## 9) DEVOLUCIONES Y RECOMENDACIONES
    fluidRow(
        bs4Card(
          title       = "Devolución",
          status      = "olive",
          solidHeader = TRUE,
          width       = 12,
          bs4Callout(
            width       = 12,
            title       = "Basándonos en tus condiciones...",
            status      = "info",
            solidHeader = FALSE,
            icon        = icon("chart-bar"),
            tags$p(
              textOutput(ns("dev_cantidades"), inline = TRUE),
              textOutput(ns("devScore"), inline = TRUE),
              textOutput(ns("devEdad"), inline = TRUE),
              textOutput(ns("devPiel"), inline = TRUE),
              textOutput(ns("dev_virus"), inline = TRUE)
            )
          ),
          bs4Card(
            title       = "Recomendaciones Personalizadas",
            status      = "olive",
            solidHeader = TRUE,
            collapsible = TRUE,
            collapsed = TRUE,
            width       = 12,
            bs4Callout(
              width = 12,
              title       = "Descripción de la composición de tu microbioma",
              status      = "info",
              solidHeader = FALSE,
              tags$p(
                htmlOutput(ns("textoIndices"))
              )
            ),
            bs4Callout(
              width = 12,
              title       = "Envejecimiento de la Piel",
              status      = "info",
              solidHeader = FALSE,
              tags$p(
                htmlOutput(ns("textoEnvejecimiento"))
              )
            ),
            bs4Callout(
              width = 12,
              title       = "Rasgos de la Piel",
              status      = "info",
              solidHeader = FALSE,
              tags$p(
                htmlOutput(ns("textoPiel"))
              )
            ),
            bs4Callout(
              width = 12,
              title       = "Funciones claves para una piel Saludable",
              status      = "info",
              solidHeader = FALSE,
              tags$p(
                htmlOutput(ns("textoPathways"))
              )
            )
          )
        )
    ),
    ## 10) Descargar
    fluidRow(
      bs4Card(
        title       = "",
        status      = "orange",
        solidHeader = FALSE,
        width       = 12,
        align       = "center",
        downloadButton(
          outputId = ns("report_download"),
          label    = "Descargar Reporte PDF",
          class    = "btn btn-primary btn-lg"
        )
      )
    )
  )
}

# Server del módulo de reportes
reportModuleServerDoc <- function(id, ids_disponibles, tablas) {
  moduleServer(id, function(input, output, session) {
    # header
    output$report_header_ui <- renderUI({
      req(input$report_patient_id)
      tags$h1(
        "Informe Composición Microbioma ",
        tags$strong(paste0("ID ", input$report_patient_id)),
        style = "margin:0; font-size:4rem; font-weight: normal;"
      )
    })
    
    # datos reactivos
    paciente_sel <- reactive({
      req(input$report_patient_id)
      id <- input$report_patient_id
      list(
        meta      = tablas$metadata     %>% filter(id == !!id),
        qc        = tablas$gc_counts    %>% filter(id == !!id),
        species   = tablas$abundance_species %>% filter(id == !!id),
        paths_all = tablas$pathways_values   %>% filter(id == !!id)
      )
    })
    
    # metadata
    output$report_metadata <- renderUI({
      req(input$report_patient_id)
      pd_meta <- paciente_sel()$meta
      pd_pac  <- tablas$pacientes %>% filter(id == input$report_patient_id)
      tagList(
        # Datospaciente
        bs4Card(
          title       = "Datos del Paciente", status="primary",
          solidHeader = FALSE, width=4,
          style       = "font-size:1.28em; line-height:1.3;",
          fluidRow(
            column(
              width=6,
              tags$dl(
                tags$dt("Sexo:"), tags$dd(pd_pac$sexo),
                tags$dt("Edad:"), tags$dd(pd_meta$edad),
                tags$dt("Peso:"), tags$dd(paste0(pd_meta$peso," kg")),
                tags$dt("Altura:"), tags$dd(paste0(pd_meta$altura," cm"))
              )
            ),
            column(
              width=6,
              tags$dl(
                tags$dt("Fecha de Cita:"), tags$dd(as.character(pd_pac$fecha_cita)),
                tags$dt("Rango Etario:"), tags$dd(pd_pac$rango_etario)
              )
            )
          )
        ),
        # Historia Clínica
        bs4Card(
          title="Historia Clínica", status="primary",
          solidHeader=FALSE, width=4,
          fluidRow(
            column(
              width=12,
              tags$dl(
                tags$dt("Antecedentes:"), tags$dd(ifelse(pd_meta$antecedente_enfermedad==1,"Sí","No")),
                tags$dt("¿Cuál enfermedad?"), tags$dd(if (is.na(pd_meta$cual_enfermedad)) "-" else pd_meta$cual_enfermedad),
                tags$dt("Bajo Tratamiento:"), tags$dd(ifelse(pd_meta$tratamiento_medico==1,"Sí","No")),
                tags$dt("¿Cuál tratamiento?"), tags$dd(if (is.na(pd_meta$cual_tratamiento_medico)) "-" else pd_meta$cual_tratamiento_medico),
                tags$dt("Frecuencia Tratamiento:"), tags$dd(if (is.na(pd_meta$frecuencia_tratamiento_medico)) "-" else pd_meta$frecuencia_tratamiento_medico)
              )
            )
          )
        ),
        # Cuidados de Piel
        bs4Card(
          title="Cuidados de Piel", status="primary",
          solidHeader=FALSE, width=4,
          fluidRow(
            column(
              width=12,
              tags$dl(
                tags$dt("Tipo de Piel:"), tags$dd(pd_meta$tipo_de_piel),
                tags$dt("¿Cuándo limpia cara?"), tags$dd(pd_meta$cuando_limpia_cara),
                tags$dt("¿Con qué limpia cara?"), tags$dd(pd_meta$con_que_limpia_cara),
                tags$dt("Aplicación protector solar:"), tags$dd(pd_meta$aplicacion_protector_solar),
                tags$dt("Uso de Maquillaje:"), tags$dd(pd_meta$cuando_maquillaje)
              )
            )
          )
        )
      )
    })
    
    # 3.1) Gráfico único de QC para paciente seleccionado
    output$report_qc_single <- renderPlotly({
      req(input$report_patient_id)
      df_qc <- paciente_sel()$qc
      
      # divido en pre y post dehost
      df_pre  <- df_qc %>% filter(DHBo == 0)
      df_post <- df_qc %>% filter(DHBo == 1)
      
      # rango Y común
      y_rng <- c(0, max(df_qc$counts, na.rm = TRUE) + 5000)
      
      # Definimos los rectángulos y anotaciones
      shade0 <- list(
        type      = "rect",
        x0        = 30, x1 = 45,
        y0        = 0,  y1 = 1,
        xref      = "x", yref = "paper",
        fillcolor = "red",
        opacity   = 0.2,
        line      = list(width = 1)
      )
      ann0 <- list(
        x         = 37.5,
        y         = 1.05,
        xref      = "x",
        yref      = "paper",
        text      = "%GC humano",
        showarrow = FALSE,
        font      = list(color = "red", size = 14),
        bgcolor   = "rgba(255,255,255,0.7)"
      )
      
      shade1 <- list(
        type      = "rect",
        x0        = 50, x1 = 70,
        y0        = 0,  y1 = 1,
        xref      = "x", yref = "paper",
        fillcolor = "lightblue",
        opacity   = 0.3,
        line      = list(width = 1)
      )
      ann1 <- list(
        x         = 60,
        y         = 1.05,
        xref      = "x",
        yref      = "paper",
        text      = "%GC bacteria",
        showarrow = FALSE,
        font      = list(color = "blue", size = 14),
        bgcolor   = "rgba(255,255,255,0.7)"
      )
      
      # armo el plot
      plot_ly() %>%
        # pre-dehost en rojo
        add_trace(
          data = df_pre,
          x    = ~GC_content,
          y    = ~counts,
          type = "scatter",
          mode = "lines",
          name = "Pre Dehost",
          line = list(color = "red", width = 2)
        ) %>%
        # post-dehost en azul
        add_trace(
          data = df_post,
          x    = ~GC_content,
          y    = ~counts,
          type = "scatter",
          mode = "lines",
          name = "Post Dehost (DHBo)",
          line = list(color = "blue", width = 2)
        ) %>%
        layout(
          title = paste0("QC Paciente ID:", input$report_patient_id),
          margin = list(t = 50),
          xaxis = list(title = "GC Content (%)"),
          yaxis = list(title = "Counts", range = y_rng),
          legend = list(x = 0.8, y = 0.95),
          shapes      = list(shade0, shade1),
          annotations = list(ann0, ann1)
        )
    })
    
    #3.2) Datos de FASTQC
    # reactivo con métricas QC del paciente seleccionado
    qc_metrics_sel <- reactive({
      req(input$report_patient_id)
      tablas$qc_metrics %>% filter(id == input$report_patient_id)
    })
    
    output$report_qc_metrics_dl <- renderUI({
      req(input$report_patient_id)
      m <- qc_metrics_sel()
      fluidRow(
        column(
          12,
          tags$dl(
            tags$dt("Total Secuencias (mean):"), tags$dd(format(m$total_sequences_mean, big.mark = ",")),
            tags$dt("Total Bases [Mbp] (mean):"), tags$dd(format(m$total_bases_mean, big.mark = ",")),
            tags$dt("Longitud Seq (mean):"), tags$dd(
              round(m$seq_len_mean, 1),
              if (round(m$seq_len_mean, 1) == 147) icon("check-circle", style = "color: green; margin-left: 8px;")
            ),
            tags$dt("% > Q30 / R1:"), tags$dd(
              sprintf("%.1f%%", m$percentage_q30_r1),
              if (m$percentage_q30_r1 > 80) icon("check-circle", style = "color: green; margin-left: 8px;")
            ),
            tags$dt("% > Q30 / R2:"), tags$dd(
              sprintf("%.1f%%", m$percentage_q30_r2),
              if (m$percentage_q30_r2 > 80) icon("check-circle", style = "color: green; margin-left: 8px;")
            ),
            tags$dt("% Mapeo a Humano:"), tags$dd(sprintf("%.1f%%", m$porcentaje_mapeo)),
            tags$dt("% GC (mean):"), tags$dd(sprintf("%.1f%%", m$gcpercentage_mean))
          )
        )
      )
    })
    
    #SIGNO DE PREGUNTA PARA ENTEDER
    observeEvent(input$qc_help_btn, {
      showModal(
        modalDialog(
          title      = "Valores Esperados de QC",
          easyClose  = TRUE,
          footer     = NULL,
          tags$ul(
            tags$li(
              strong("Sequence length mean:"),
              " debe ser igual a 147 para asegurar la correcta secuenciación."
            ),
            tags$li(
              strong("% Q30:"),
              " deben ser mayores al 80% para garantizar la calidad de las muestras."
            ),
            tags$li(
              "Para comprender ", strong("%GC y %Mapeo"),
              ", integrar análisis con el gráfico de GC% vs Counts."
            )
          )
        )
      )
    })
    
    
    # 4.1) Abundancia Species
    # 4.1) Reactivo: Top-10 del paciente (sin especies que contengan "virus")
    patient_top10 <- reactive({
      req(input$report_patient_id)
      paciente_sel()$species %>%
        # excluimos cualquier specie cuyo nombre incluya "virus" (case-insensitive)
        filter(!grepl("virus", specie, ignore.case = TRUE)) %>%
        arrange(desc(abundancia_relativa)) %>%
        slice_head(n = 10)
    })
    # 4.2) Rango etario del paciente seleccionado
    patient_range <- reactive({
      req(input$report_patient_id)
      tablas$pacientes %>%
        filter(id == input$report_patient_id) %>%
        pull(rango_etario)
    })
    # 4.3) Cuantiles Q1/Q3 para esas especies y rango etario
    quantiles_top10 <- reactive({
      req(patient_top10(), patient_range())
      tablas$species_rango_etario %>%
        filter(
          rango_etario == patient_range(),
          specie %in% patient_top10()$specie
        ) %>%
        select(specie, Min = q1, Max = q3)
    })
    
    # 4.4) Unir todo y calcular el estado
    df_species_rango <- reactive({
      req(patient_top10(), quantiles_top10())
      left_join(patient_top10() %>% rename (AR = abundancia_relativa), quantiles_top10(), by = "specie") %>%
        mutate(
          Resultados = case_when(
            AR <  Min ~ "<span style='color:red;font-weight:bold;'>&#9632;</span> Bajo",
            AR >  Max ~ "<span style='color:red;font-weight:bold;'>&#9632;</span> Alto",
            TRUE      ~ "<span style='color:green;font-weight:bold;'>&#9632;</span> Equilibrado"
          )
        ) %>%
        select(specie, AR, Min, Max, Resultados)
    })
    
    # 4.5) Renderizamos la tabla minimalista con colores
    output$report_species_rango <- renderDT({
      datatable(
        df_species_rango(),
        colnames = c("Especie", "AR", "Min", "Max", "Resultados"),
        rownames = FALSE,
        escape   = FALSE,    # para que el HTML de 'Resultados' se renderice
        style    = 'bootstrap4',
        class    = 'table-sm table-hover table-borderless compact',
        options  = list(
          dom        = 't',         # solo la tabla
          paging     = FALSE,
          searching  = FALSE,
          info       = FALSE,
          columnDefs = list(
            list(className = 'dt-left',   targets = 0),      # especie alineada a la izquierda
            list(className = 'dt-center', targets = 1:3)     # el resto centrado
          )
        )
      ) %>%
        formatRound(columns = c("AR", "Min", "Max"), digits = 2) %>% 
        formatStyle(columns = names(df_species_rango()), target = 'cell', padding = '4px 8px')
    })
    
    # 4.6) Gráfico Report TOP 3
    output$report_species_top3_compare <- renderPlotly({
      df3 <- patient_top10() %>% slice_head(n = 3)
      q3 <- tablas$species_rango_etario %>%
        filter(
          rango_etario == patient_range(),
          specie %in% df3$specie
        ) %>%
        select(specie, media, q1, q3)
      df_left <- df3 %>%
        select(specie, value = abundancia_relativa) %>%
        mutate(
          bar  = "Muestra",
          text = paste0("<b>", round(value, 0), "</b>")
        )
      df_right <- q3 %>%
        rename(value = media) %>%
        mutate(
          bar  = "Referencia",
          text = paste0("<b>", round(q1, 0), " – ", round(q3, 0), "</b>")
        )
      df_both <- bind_rows(df_left, df_right)
      niveles <- df_left %>%
        arrange(value) %>%   # ascendente para que el mayor quede al final
        pull(specie)
      df_both <- df_both %>%
        mutate(specie = factor(specie, levels = niveles))
      pal <- rev(brewer.pal(3, "Greens"))
      plot_ly(
        df_both,
        x      = ~bar,
        y      = ~value,
        color  = ~specie,
        colors = pal,
        type   = 'bar',
        text   = ~text,
        textposition = 'inside',
        textangle = 0,
        insidetextanchor = 'middle',
        textfont       = list(color = 'black', size = 12),  # aquí el texto en negrita
        hoverinfo = 'none'
      ) %>%
        layout(
          barmode = 'stack',
          xaxis = list(title = "", showgrid = FALSE, tickfont = list(size = 14, family = "Arial Black")),
          yaxis = list(title = "Abundancia (%)", range = c(0, 100), tick0 = 0, dtick = 10, showgrid = FALSE),
          #uniformtext = list(minsize = 8, mode = "hide"),
          legend = list(
            orientation = "h",
            x           = 0.5,
            xanchor     = "center",
            y           = -0.1,
            yanchor     = "top"
          ),
          margin = list(t = 10, b = 30, l = 40, r = 10)
        )
    })
    
    # 4.2) Abundancia Genus
    # 1) Reactivo: Top-5 del paciente
    patient_top5_genus <- reactive({
      req(input$report_patient_id)
      tablas$abundance_genero %>%
        filter(id == input$report_patient_id) %>%
        filter(!grepl("virus", genero, ignore.case = TRUE)) %>%
        arrange(desc(abundancia_genero)) %>%
        slice_head(n = 5)
    })
    
    # 2) Rango etario del paciente
    patient_range <- reactive({
      req(input$report_patient_id)
      tablas$pacientes %>%
        filter(id == input$report_patient_id) %>%
        pull(rango_etario)
    })
    
    # 3) Cuantiles Q1/Q3 para esos géneros y rango etario
    quantiles_top5_genus <- reactive({
      req(patient_top5_genus(), patient_range())
      tablas$genus_rango_etario %>%
        filter(
          rango_etario == patient_range(),
          genero %in% patient_top5_genus()$genero
        ) %>%
        select(genero, Min = q1, Max = q3)
    })
    
    # 4) Unir todo y calcular el estado (Bajo/Alto/Equilibrado)
    df_genus_rango <- reactive({
      left_join(
        patient_top5_genus() %>% rename(AR = abundancia_genero),
        quantiles_top5_genus(),
        by = "genero"
      ) %>%
        mutate(
          Resultado = case_when(
            AR <  Min ~ "<span style='color:red;font-weight:bold;'>&#9632;</span> Bajo",
            AR >  Max ~ "<span style='color:red;font-weight:bold;'>&#9632;</span> Alto",
            TRUE      ~ "<span style='color:green;font-weight:bold;'>&#9632;</span> Equilibrado"
          )
        ) %>%
        select(genero, AR, Min, Max, Resultado)
    })
    
    # 5) Renderizar tabla
    output$report_genus_rango <- renderDT({
      datatable(
        df_genus_rango(),
        colnames   = c("Género", "AR", "Min", "Max", "Resultados"),
        rownames   = FALSE,
        escape     = FALSE,
        style      = 'bootstrap4',
        class      = 'table-sm table-hover table-borderless compact',
        options    = list(
          dom        = 't',
          paging     = FALSE,
          searching  = FALSE,
          info       = FALSE,
          columnDefs = list(
            list(className = 'dt-left',   targets = 0),
            list(className = 'dt-center', targets = 1:3)
          )
        )
      ) %>%
        formatRound(columns = c("AR", "Min", "Max"), digits = 2)%>% 
        formatStyle(columns = names(df_genus_rango()), target = 'cell', padding = '2px 4px')
    })
    
    # 6) Gráfico: Top-3 vs rango etario (media y Q1-Q3) — estética idéntica al de especies
    output$report_genus_top3_compare <- renderPlotly({
      df3 <- patient_top5_genus() %>% slice_head(n = 3)
      ref_stats <- tablas$genus_rango_etario %>%
        filter(
          rango_etario == patient_range(),
          genero %in% df3$genero
        ) %>%
        select(genero, media, q1, q3)
      # Datos paciente
      df_left <- df3 %>%
        select(genero, value = abundancia_genero) %>%
        mutate(
          bar  = "Muestra",
          text = paste0("<b>", round(value, 0), "</b>")
        )
      # Datos referencia (media y rango Q1-Q3)
      df_right <- ref_stats %>%
        rename(value = media) %>%
        mutate(
          bar  = "Referencia",
          text = paste0("<b>", round(q1, 0), " – ", round(q3, 0), "</b>")
        )
      df_both <- bind_rows(df_left, df_right)
      niveles <- df_left %>%
        arrange(value) %>%
        pull(genero)
      df_both <- df_both %>%
        mutate(genero = factor(genero, levels = niveles))
      pal <- rev(brewer.pal(3, "Blues"))
      plot_ly(
        df_both,
        x      = ~bar,
        y      = ~value,
        color  = ~genero,
        colors = pal,
        type   = 'bar',
        text   = ~text,
        textposition      = 'inside',
        textangle         = 0,
        insidetextanchor  = 'middle',
        textfont          = list(color = 'black', size = 12),
        hoverinfo         = 'none'
      ) %>%
        layout(
          barmode = 'stack',
          xaxis = list(
            title    = "",
            showgrid = FALSE,
            tickfont = list(size = 14, family = "Arial Black")
          ),
          yaxis = list(
            title   = "Abundancia (%)",
            range   = c(0, 100),
            tick0   = 0,
            dtick   = 10,
            showgrid= FALSE
          ),
          legend = list(
            orientation = "h",
            x           = 0.5,
            xanchor     = "center",
            y           = -0.1,
            yanchor     = "top"
          ),
          margin = list(t = 10, b = 30, l = 40, r = 10)
        )
    })
    
    # 4.3) Abundancia Filo
    # 1) Reactivo: Top-3 del paciente
    patient_top3_filo <- reactive({
      req(input$report_patient_id)
      tablas$abundance_filo %>%
        filter(id == input$report_patient_id) %>%
        arrange(desc(abundancia_filo)) %>%
        slice_head(n = 3)
    })
    # 2) Rango etario del paciente (reutiliza lógica previa)
    patient_range <- reactive({
      req(input$report_patient_id)
      tablas$pacientes %>%
        filter(id == input$report_patient_id) %>%
        pull(rango_etario)
    })
    # 3) Cuantiles Q1/Q3 para esos filos y rango etario
    quantiles_top3_filo <- reactive({
      req(patient_top3_filo(), patient_range())
      tablas$filo_rango_etario %>%
        filter(
          rango_etario == patient_range(),
          filo %in% patient_top3_filo()$filo
        ) %>%
        select(filo, Min = q1, Max = q3)
    })
    # 4) Unir todo y asignar estado
    df_filo_rango <- reactive({
      left_join(
        patient_top3_filo() %>% rename(AR = abundancia_filo),
        quantiles_top3_filo(),
        by = "filo"
      ) %>%
        mutate(
          Resultado = case_when(
            AR <  Min ~ "<span style='color:red;font-weight:bold;'>&#9632;</span> Bajo",
            AR >  Max ~ "<span style='color:red;font-weight:bold;'>&#9632;</span> Alto",
            TRUE      ~ "<span style='color:green;font-weight:bold;'>&#9632;</span> Equilibrado"
          )
        ) %>%
        select(filo, AR, Min, Max, Resultado)
    })
    # 5) Renderizar tabla DT
    output$report_filo_rango <- renderDT({
      datatable(
        df_filo_rango(),
        colnames   = c("Filo", "AR", "Min", "Max", "Resultado"),
        rownames   = FALSE,
        escape     = FALSE,
        style      = 'bootstrap4',
        class      = 'table-sm table-hover table-borderless compact',
        options    = list(
          dom        = 't',
          paging     = FALSE,
          searching  = FALSE,
          info       = FALSE,
          columnDefs = list(
            list(className = 'dt-left',   targets = 0),
            list(className = 'dt-center', targets = 1:3)
          )
        )
      ) %>%
        formatRound(columns = c("AR", "Min", "Max"), digits = 2)%>% 
        formatStyle(columns = names(df_filo_rango()), target = 'cell', padding = '2px 4px')
    })
    # 6) Gráfico: Top-3 vs rango etario — estética idéntica al de especies
    output$report_filo_top3_compare <- renderPlotly({
      df3 <- patient_top3_filo() %>% slice_head(n = 3)
      ref_stats <- tablas$filo_rango_etario %>%
        filter(
          rango_etario == patient_range(),
          filo %in% df3$filo
        ) %>%
        select(filo, media, q1, q3)
      df_left <- df3 %>%
        select(filo, value = abundancia_filo) %>%
        mutate(
          bar  = "Muestra",
          text = paste0("<b>", round(value, 0), "</b>")
        )
      df_right <- ref_stats %>%
        rename(value = media) %>%
        mutate(
          bar  = "Referencia",
          text = paste0("<b>", round(q1, 0), " – ", round(q3, 0), "</b>")
        )
      
      df_both <- bind_rows(df_left, df_right)
      niveles <- df_left %>%
        arrange(value) %>%
        pull(filo)
      df_both <- df_both %>%
        mutate(filo = factor(filo, levels = niveles))
      pal <- rev(brewer.pal(3, "Purples"))
      plot_ly(
        df_both,
        x      = ~bar,
        y      = ~value,
        color  = ~filo,
        colors = pal,
        type   = 'bar',
        text   = ~text,
        textposition      = 'inside',
        textangle         = 0,
        insidetextanchor  = 'middle',
        textfont          = list(color = 'black', size = 12),
        hoverinfo         = 'none'
      ) %>%
        layout(
          barmode = 'stack',
          xaxis = list(
            title    = "",
            showgrid = FALSE,
            tickfont = list(size = 14, family = "Arial Black")
          ),
          yaxis = list(
            title    = "Abundancia (%)",
            range    = c(0, 100),
            tick0    = 0,
            dtick    = 10,
            showgrid = FALSE
          ),
          legend = list(
            orientation = "h",
            x           = 0.5,
            xanchor     = "center",
            y           = -0.1,
            yanchor     = "top"
          ),
          margin = list(t = 10, b = 30, l = 40, r = 10)
        )
    })
    
    
    # 5) Vías Metabólicas
    df_pathways_all <- reactive({
      req(tablas$pathways_values, tablas$pathways_description,
          tablas$pacientes, tablas$metadata)
      tablas$pathways_values %>%
        left_join(tablas$pathways_description, by = "pathway") %>%
        left_join(tablas$pacientes %>% select(id, sexo, rango_etario), by = "id") %>%
        left_join(tablas$metadata %>% select(id, antecedente_enfermedad, tipo_de_piel),
                  by = "id")
    })
    
    # lista de clasificaciones y sufijos de output
    clases <- c(
      inflamacion               = "Inflamación",
      NAD_consumo               = "NAD Consumo",
      oxidacion_glicosilacion   = "Oxidación/Glicosilación",
      anti_aging                = "Anti-Aging",
      biosintesis               = "Biosíntesis",
      anti_oxidation            = "Anti-oxidation"
    )
    
    for (cls in names(clases)) {
      local({
        my_cls <- cls
        out_id  <- paste0("report_pathways_", my_cls)
        output[[out_id]] <- DT::renderDT({
          req(input$report_patient_id)
          # 1) rango etario del paciente
          rango <- tablas$pacientes %>%
            filter(id == input$report_patient_id) %>%
            pull(rango_etario)
          # 2) valor del paciente en esa clasificación
          df_p <- df_pathways_all() %>%
            filter(id == input$report_patient_id, clasificacion == my_cls) %>%
            select(Vía = pathway,
                   ValorPaciente = valor_via)
          # 3) min/max (Q1/Q3) desde tabla rango etario
          df_q <- tablas$pathways_rango_etario %>%
            filter(rango_etario == rango,
                   pathway %in% df_p$Vía) %>%
            select(pathway, Min = q1, Max = q3)
          # 4) unir y calcular estado
          df_cmp <- dplyr::left_join(df_p, df_q, by = c("Vía" = "pathway")) %>%
            dplyr::mutate(
              Estado = dplyr::case_when(
                ValorPaciente < Min ~ "<span style='color:black;font-weight:bold;'>Bajo</span>",
                ValorPaciente > Max ~ "<span style='color:black;font-weight:bold;'>Alto</span>",
                TRUE                ~ "<span style='color:green;font-weight:bold;'>Equilibrado</span>"
              )
            )
          # 5) renderizar
          DT::datatable(
            df_cmp,
            escape   = FALSE,
            rownames = FALSE,
            colnames = c("Vía", "Valor Paciente", "Min", "Max", "Estado"),
            style    = 'bootstrap4',
            class    = 'table-sm table-hover table-borderless compact',
            options  = list(
              dom        = 't',
              paging     = FALSE,
              searching  = FALSE,
              info       = FALSE,
              columnDefs = list(
                list(className = 'dt-left',   targets = 0),
                list(className = 'dt-center', targets = 1:4)
              )
            )
          ) %>%
            formatRound(
              columns = c("ValorPaciente", "Min", "Max"),
              digits  = 2
            ) %>%
            formatStyle(
              "Vía",
              fontWeight = "bold"
            )
        })
      })
    }
    
    #Introduccion a INDICADOR_PATHWAYS_DB
    
    res_pathways <- reactive({
      req(input$report_patient_id)
      indicador_pathways_db(id = input$report_patient_id, tablas = tablas)
    })
    # 5.3.1) Tabla Aging-Related
    output$report_pathways_ageing_related <- renderDT({
      # 1) Preparo el df y sobreescribo Estado con el cuadrado + texto
      df_ageing <- res_pathways()$ageing_related %>%
        mutate(
          Estado = ifelse(
            grepl("Equilibrado", Estado),
            paste0("<span style='color:green;'>&#9632;</span> Equilibrado"),
            ifelse(
              grepl("Alto", Estado),
              paste0("<span style='color:red;'>&#9632;</span> Alto"),
              Estado
            )
          )
        )
      
      # 2) Renderizo la tabla interpretando el HTML
      DT::datatable(
        df_ageing,
        escape   = FALSE,    # para que se renderice el HTML del cuadrado
        rownames = FALSE,
        style    = 'bootstrap4',
        class    = 'table-sm table-hover table-borderless compact',
        options  = list(
          dom        = 't',
          paging     = FALSE,
          searching  = FALSE,
          info       = FALSE,
          columnDefs = list(
            list(className = 'dt-left',   targets = 0),
            list(className = 'dt-center', targets = 1:3)
          )
        )
      ) %>%
        formatRound(columns = c("Paciente", "Referencia"), digits = 2) %>%
        formatStyle("Clasificación", fontWeight = "bold")
    })
    
    
    # 5.3.2) Tabla Anti-Aging-Related
    output$report_pathways_antiaging_related <- renderDT({
      # 1) Preparo el df y sobreescribo Estado con el cuadrado + texto
      df_antiaging <- res_pathways()$antiaging_related %>%
        mutate(
          Estado = ifelse(
            grepl("Equilibrado", Estado),
            paste0("<span style='color:green;'>&#9632;</span> Equilibrado"),
            ifelse(
              grepl("Bajo", Estado),
              paste0("<span style='color:red;'>&#9632;</span> Bajo"),
              Estado
            )
          )
        )
      
      # 2) Renderizo la tabla interpretando el HTML
      DT::datatable(
        df_antiaging,
        escape   = FALSE,    # para que el HTML del cuadrado se renderice
        rownames = FALSE,
        style    = 'bootstrap4',
        class    = 'table-sm table-hover table-borderless compact',
        options  = list(
          dom        = 't',
          paging     = FALSE,
          searching  = FALSE,
          info       = FALSE,
          columnDefs = list(
            list(className = 'dt-left',   targets = 0),
            list(className = 'dt-center', targets = 1:3)
          )
        )
      ) %>%
        formatRound(columns = c("Paciente", "Referencia"), digits = 2) %>%
        formatStyle("Clasificación", fontWeight = "bold")
    })
    
    
    output$msgageing  <- renderText({ res_pathways()$mensaje_ageing })
    output$msgantiaging  <- renderText({ res_pathways()$mensaje_antiaging })
    
    # 6) Indice Envejecimiento
    # Reactive que llama a tu función cada vez que cambie el input
    res_index <- reactive({
      req(input$report_patient_id)
      indicador_rango_etario_db(
        id      = input$report_patient_id,
        tablas  = tablas
      )
    })
    # Renderizar cada componente de la lista devuelta
    output$msgIndice  <- renderText({ res_index()$mensaje })
    output$subMensaje  <- renderText({ res_index()$sub_mensaje })
    output$plotIndice <- renderPlot({ res_index()$barra_plot })
    output$devEdad    <- renderText({ res_index()$dev_edad })
    
    # 7) Indice de Variabilidad
    # Reactive que llama a tu función cada vez que cambie el input
    res_var <- reactive({
      req(input$report_patient_id)
      indicador_variabilidad_db(
        id      = input$report_patient_id,
        tablas  = tablas
      )
    })
    # Renderizar cada componente de la lista devuelta
    output$msgVar  <- renderText({ res_var()$mensaje_cantidades })
    output$dev_cantidades <- renderText({ res_var()$dev_cantidades })
    output$plotVar <- renderPlot({ res_var()$bar_plot })
    
    # 8) Indicador de VIRUS
    # Reactive que llama a tu función cada vez que cambie el input
    res_virus <- reactive({
      req(input$report_patient_id)
      indicador_virus_db(
        id      = input$report_patient_id,
        tablas  = tablas
      )
    })
    # Renderizar cada componente de la lista devuelta
    output$mensajeVirus <- renderUI({
      HTML(res_virus()$mensajeVirus)
    })
    output$dev_virus <- renderText({ res_virus()$dev_virus })
    output$plotVirus <- renderPlot({
      res_virus()$plotVirus
    })
    
    output$tablaVirus <- DT::renderDT({
      # 1) Filtramos sólo las columnas deseadas
      df <- res_virus()$df_virus %>%
        dplyr::select(Specie, AR, Min, Max, Indicador) %>%
        # 2) Transformamos la columna Indicador a HTML
        mutate(
          Indicador = ifelse(
            Indicador == "Riesgo",
            "<span style='color:orange;font-weight:bold;'>Advertencia</span>",
            "<span style='color:green;'>&#9632;</span>"
          )
        )
      DT::datatable(
        df,
        colnames   = c("Especie", "AR", "Min", "Max", "Indicador"),
        rownames   = FALSE,
        escape     = FALSE,
        style      = 'bootstrap4',
        class      = 'table-sm table-hover table-borderless compact',
        options    = list(
          dom        = 't',
          paging     = FALSE,
          searching  = FALSE,
          info       = FALSE,
          columnDefs = list(
            list(className = 'dt-left',   targets = 0),
            list(className = 'dt-center', targets = 1:4)
          )
        )
      ) %>%
        DT::formatRound(columns = c("AR", "Min", "Max"), digits = 4) %>%
        DT::formatStyle(
          columns = names(df),
          target  = 'cell',
          padding = '2px 4px'
        )
    })
    
    
    # 9) INDICADOR Tipo de Piel
    res_piel <- reactive({
      req(input$report_patient_id)
      indicador_tipodepiel_db(
        id     = input$report_patient_id,
        tablas = tablas
      )
    })
    
    output$plotTipoPiel <- renderPlot({res_piel()[[3]]})
    output$mensajeTipoPiel <- renderText({res_piel()[[2]]})
    output$devPiel <- renderText({res_piel()[[4]]})
    
    # 10) INDICADOR SCORE CANTIDADES
    res_score <- reactive({
      req(input$report_patient_id)
      indicador_cantidad_db(
        id     = input$report_patient_id,
        tablas = tablas
      )
    })
    
    output$plotScore <- renderPlot({res_score()[[3]]})
    output$msgScore <- renderText({res_score()[[1]]})
    output$devScore <- renderText({res_score()[[2]]})
    
    # 11) MENSAJE RECOMENDACIONES GENERALES
    res_recos <- reactive({
      req(input$report_patient_id)
      recomendaciones_generales(input$report_patient_id, tablas)
    })
    
    output$textoIndices <- renderUI({HTML(res_recos()$mensaje_indices)})
    output$textoEnvejecimiento <- renderUI({HTML(res_recos()$mensaje_envejecimiento)})
    output$textoPiel <- renderUI({HTML(res_recos()$mensaje_piel)})
    output$textoPathways <- renderUI({HTML(res_recos()$reco_pathways)})
    
    # Descarga
    output$report_download <- downloadHandler(
      filename = function() {
        paste0("Reporte_Completo_Paciente_", input$report_patient_id, ".pdf")
      },
      content = function(file) {
        rmarkdown::render(
          input       = "report_template_completo.Rmd",
          output_file = file,
          params      = list(
            id_paciente = input$report_patient_id,
            tablas      = tablas
          ),
          envir       = new.env(parent = globalenv())
        )
      }
    )
  })
}
