library(shiny)
library(shinyjs)
library(bs4Dash)
library(DBI)
library(RMariaDB)
library(DT)
library(bslib)
library(ggplot2)
library(dplyr)
library(tidyr)
library(echarts4r)
library(plotly)
library(shinyWidgets)
library(RColorBrewer)
library(shinymanager)
library(rmarkdown)
library(knitr)
library(kableExtra)

#Conexión a la base de datos
con <- dbConnect(
  RMariaDB::MariaDB(),  # Usar MariaDB en vez de MySQL
  dbname = "Biota_83p_1_0",
  host = "localhost",
  user = "root",     # cambiá por tu user
  password = "Anclus_28" # cambiá por tu pass
)



# Obtener las tablas y guardarlas
tablas <- list(
  pacientes = dbReadTable(con, "pacientes"),
  metadata = dbReadTable(con, "metadata"),
  qc_metrics = dbReadTable(con, "qc_metrics"),
  abundance_genero = dbReadTable(con, "abundance_genero"),
  abundance_filo = dbReadTable(con, "abundance_filo"),
  abundance_species = dbReadTable(con, "abundance_species"),
  abundance_subspecies = dbReadTable(con, "abundance_subspecies"),
  abundance_virus = dbReadTable(con, "abundance_virus"),
  gc_counts = dbReadTable(con, "gc_counts"),
  pathways_values = dbReadTable(con, "pathways_values"),
  pathways_description = dbReadTable(con, "pathways_description"),
  species_rango_etario = dbReadTable(con, "species_rango_etario"),
  subspecies_rango_etario = dbReadTable(con, "subspecies_rango_etario"),
  pathways_rango_etario = dbReadTable(con, "pathways_rango_etario"),
  genus_rango_etario = dbReadTable(con, "genus_rango_etario"),
  filo_rango_etario = dbReadTable(con, "filo_rango_etario"),
  estado_muestras = dbReadTable(con, "estado_muestras"),
  cantidad_bacterias = dbReadTable(con, "cantidad_bacterias"),
  cantidad_rango_etario = dbReadTable(con, "cantidad_rango_etario"),
  biomarcadores_tipo_de_piel = dbReadTable(con, "biomarcadores_tipo_de_piel")
)

creds <- dbReadTable(con, "users")
set_labels(
  language = "en",
  `Please authenticate` = "Ingrese sus credenciales",
  `Username:`           = "Usuario:",
  `Password:`           = "Contraseña:"
)

lapply(list.files("R", full.names = TRUE), source)

#module render tablas
render_tabla <- function(data) {
  datatable(data, filter = 'top', extensions = 'Buttons',
            options = list(dom = 'Bfrtip',buttons = c('copy', 'csv', 'excel'), scrollX = TRUE, scrollY = '400px',
                           pageLength = 15, lengthMenu = c(5, 10, 15, 25, 50, 100), autoWidth = TRUE),
            class = 'display nowrap stripe hover', rownames = FALSE)
}


# INTERFACES --------------------------------------------------
login_ui <- fluidPage(
  useShinyjs(),
  tags$head(
    tags$style(HTML("
      .login-background {
        background-color: #e0f7fa;
        height: 100vh;
        display: flex;
        align-items: center;
        justify-content: center;
      }
      #login_card {
        background-color: white;
        padding: 30px;
        border-radius: 15px;
        box-shadow: 0 4px 10px rgba(0,0,0,0.1);
        max-width: 400px;
        margin: auto;
        text-align: center;
      }
      #login_logo {
        max-width: 200px;
        margin-bottom: 20px;
      }
    "))
  ),
  div(
    class = "login-background",
    div(
      id = "login_card",
      img(src = "biota_logo.png", id = "login_logo"),
      textInput("user", "Usuario"),
      passwordInput("password", "Contraseña"),
      actionButton("login", "Ingresar", class = "btn btn-primary")
    )
  )
)

biota_ui <- bs4DashPage(
  
  title = "BIOTA Dashboard",
  
  header = bs4DashNavbar(
    skin = "light",
    status = "white",
    border = TRUE,
    controlbarIcon = NULL,
    rightUi = NULL,
    title = tags$img(src = "biota_logo.png", height = "50px", style = "margin-left: 15px;")
  ),
  
  sidebar = bs4DashSidebar(
    skin = "dark",
    status = "primary",
    title = "Menú",
    brandColor = "primary",
    elevation = 3,
    opacity = 0.9,
    bs4SidebarMenu(
      id = "biota_menu",
      bs4SidebarMenuItem("Indicadores", tabName = "indicadores", icon = icon("dashboard")),
      bs4SidebarMenuItem("QC Warnings", tabName = "qc", icon = icon("exclamation-triangle")),
      bs4SidebarMenuItem("Abundancia de Especies", tabName = "abundance", icon = icon("leaf")),
      bs4SidebarMenuItem("Vías Metabólicas", tabName = "pathways", icon = icon("vials")),
      bs4SidebarMenuItem("Reportes Pacientes", tabName = "reports", icon = icon("user"))
      #bs4SidebarMenuItem("Estado de Muestras", tabName = "estado_muestra", icon = icon("table"))
    ),
    tags$div(
      style = "
        position: absolute;
        bottom: 3rem;
        width: 90%;
        text-align: center;
      ",
      actionButton(
        inputId = ".shinymanager_logout",
        label   = "Cerrar sesión",
        icon    = icon("sign-out-alt"),
        class   = "btn btn-primary btn-lg",
        style   = "
          width: 80% !important;
          font-size: 1.5rem !important;
          padding: 1rem 0 !important;
        "
      )
    )
  ),
  
  body = bs4DashBody(
    tags$head(
      tags$style(HTML("
      /* Estilo general de fuentes */
      body, .content-wrapper, .main-header, .main-sidebar {
        font-size: 16px !important;
      }
      
      .small-box .inner p {
        font-size: 1.5em !important;
      }
      
      /* Navegación */
      .nav-sidebar .nav-link {
        font-size: 1.1em !important;
      }
      
      /* Títulos de tarjetas */
      .card-title {
        font-size: 1.4em !important;
        font-weight: 600;
      }
      
      /* Plots */
      .plot-output {
        font-size: 1.1em;
      }
    "))
    ),
    
    
    
    ## === UI: pestaña INDICADORES ===
    bs4TabItems(
      bs4TabItem(
        tabName = "indicadores", 
        #h1("Dashboard de Indicadores"),
        hr(),
        fluidRow(
          bs4Card(
            title = "Cantidad de Pacientes",
            width = 6,
            collapsible = FALSE,
            solidHeader = TRUE,
            status = "primary",
            fluidRow(
              bs4ValueBoxOutput("vb_total_pacientes", width = 4),
          bs4ValueBoxOutput("vb_hombres", width = 4),
          bs4ValueBoxOutput("vb_mujeres", width = 4),
            )
          ),
          bs4Card(
            title = "Historía Clínica",
            width = 6,
            collapsible = FALSE,
            solidHeader = FALSE,
            status = "primary",
            fluidRow(
              bs4ValueBoxOutput("vb_antecedente", width = 6),
              bs4ValueBoxOutput("vb_tratamiento", width = 6)
            )
          ),
        ),
        fluidRow(
            bs4Card(
            title = "Distribución Rango Etario",
            width = 4,
            status = "info",
            solidHeader = TRUE,
            collapsible = TRUE,
            echarts4rOutput("pie_rangos", height = "400px")
          ),
          bs4Card(
            title = "Distribución de Edad por Sexo",
            width = 4,
            status = "info",
            solidHeader = TRUE,
            collapsible = TRUE,
            echarts4rOutput("plot_edad_promedio", height = '400px')
          ),
          bs4Card(
            title = "Distribución Tipo de Piel", width = 4,
            status = "info", 
            solidHeader = TRUE,
            collapsible = TRUE,
            echarts4rOutput("grafico_piel")
          )
        ),
        fluidRow(
          column(
            width = 6,
            box(title = "Pacientes Cargados por Fecha", 
                status = "primary", 
                # Filtro para el rango de fechas
                dateRangeInput("rango_fechas",
                           label = "Seleccionar rango de fechas",
                           start = as.Date("2023-01-01"),
                           end = Sys.Date(),
                           min = as.Date("2000-01-01"),
                           max = Sys.Date()),
            
                # Gráfico para mostrar la cantidad de pacientes por fecha
                plotlyOutput("plot_fecha_cita", height = "400px"),
                width = 12
                )
            
          ),
          column(
            width = 6,
            box(title = "Tabla de Pacientes", status = "primary", DTOutput("tabla_pacientes"), width = 12)
          )
        )
        
      ),
      
      ## === UI: pestaña QC Warnings ===
      bs4TabItem(
        tabName = "qc",
        h1("Gráficos de Calidad (QC)"),
        hr(),
        fluidRow(
          bs4Card(
            title = "Selección de Parámetros", width = 3,
            status = "primary",
            solidHeader = TRUE,
            collapsible = FALSE,
            selectInput(
              inputId   = "qc_id",
              label     = "Seleccionar ID de Paciente:",
              choices   = sort(unique(tablas$gc_counts$id)),
              selected  = NULL,
              selectize = TRUE
            ),
            checkboxInput(
              inputId = "qc_sync",
              label   = "Misma escala Y para ambos gráficos",
              value   = TRUE
            )
          ),
          bs4Card(
            title = "Picos Máximos (top 3 pacientes)", width = 4,
            status = "warning",
            solidHeader = TRUE,
            collapsible = FALSE,
            bs4InfoBoxOutput("ibox_dhbo0", width = 6),
            bs4InfoBoxOutput("ibox_dhbo1", width = 6)
          ),
          bs4Callout(
            title       = "¿Qué estoy viendo?", width = 5,
            status      = "info",
            solidHeader = TRUE,
            closable    = TRUE,
            tagList(
              # Primer párrafo
              tags$p("Estos gráficos muestran el contenido de GC (%) vs Counts para cada paciente,",
                     "pre y post proceso de dehosting."),
              # Espacio opcional
              tags$p(),
              # Lista de pasos
              tags$ul(
                tags$li("Selecciona un ID para resaltar su curva."),
                tags$li("Activa “Misma escala Y” para comparar bajo el mismo rango de counts."),
                tags$li("Las zonas sombreadas indican rangos críticos de GC."),
                tags$li("%GC Humano 41%, %GC Bacteria entre 50% y 70%.")
              )
          ))),
        fluidRow(
          bs4Card(
            title = "Pre Dehost", width = 6,
            status = "info", 
            solidHeader = TRUE,
            collapsible = TRUE,
            plotlyOutput("qc_plot_0", height = "500px")
          ),
          bs4Card(
            title = "Post Dehost (DHBo)", width = 6,
            status = "info", 
            solidHeader = TRUE,
            collapsible = TRUE,
            plotlyOutput("qc_plot_1", height = "500px")
          )
        )
      ),
      
      ## === UI: pestaña ABUNDANCE SPECIES ===
      bs4TabItem(
        tabName = "abundance",
        bs4Card(
          title = "Exploración por Abundancia de Especies",
          status = "primary",
          solidHeader = TRUE,
          collapsible = FALSE,
          width = 12,
          tabsetPanel(
            tabPanel("Individual",
                     fluidRow(
                        bs4Card(
                          title       = "Filtros",
                          status      = "info",
                          solidHeader = TRUE,
                          width       = 3,
                          # Selector de especie
                          selectInput(
                            inputId   = "abund_specie",
                            label     = "Seleccionar Especie:",
                            choices   = sort(unique(tablas$abundance_species$specie)),
                            selected  = "Cutibacterium granulosum",
                            selectize = TRUE
                          ),
                          # Selector de agrupación
                          selectInput(
                            inputId   = "abund_group",
                            label     = "Dividir por:",
                            choices   = c(
                              "Ninguno"           = "none",
                              "Sexo"              = "sexo",
                              "Rango Etario"      = "rango_etario",
                              "Enfermedad"        = "antecedente_enfermedad",
                              "Tipo de Piel"      = "tipo_de_piel"
                            ),
                            selected  = "none"
                          ),
                          selectizeInput(
                            inputId   = "abund_ids_ind",
                            label     = "Seleccionar ID(s) a resaltar:",
                            choices   = sort(unique(tablas$abundance_species$id)),
                            selected  = NULL,
                            multiple  = TRUE
                          )
                        ),
                        bs4Card(
                          title       = "Boxplot de Abundancia",
                          status      = "primary",
                          solidHeader = FALSE,
                          width       = 9,
                          plotlyOutput("abund_boxplot", height = "450px"),
                          maximizable = TRUE
                            
                        )
                      ),
                      fluidRow(
                        bs4Card(
                          title       = "Datos Filtrados",
                          status      = "primary",
                          solidHeader = FALSE,
                          width       = 12,
                          DTOutput("abund_table")
                        )
                      )
                    ),
          tabPanel("Grupal (máximo 3)",
                   fluidRow(
                      bs4Card(
                        title       = "Filtros",
                        status      = "info",
                        solidHeader = TRUE,
                        width       = 2,
                        # Ahora multiple, max 3
                        selectizeInput(
                          inputId   = "abund_specie_grupal",
                          label     = "Seleccionar hasta 3 Especies:",
                          choices   = sort(unique(tablas$abundance_species$specie)),
                          selected  = NULL,
                          multiple  = TRUE,
                          options   = list(
                            maxItems    = 3,
                            placeholder = 'Escribe para buscar…'
                          )
                        ),
                        selectInput(
                          inputId   = "abund_group_grupal",
                          label     = "Dividir por:",
                          choices   = c(
                            "Ninguno"            = "none",
                            "Sexo"               = "sexo",
                            "Rango Etario"       = "rango_etario",
                            "Antecedente Enfermedad" = "antecedente_enfermedad",
                            "Tipo de Piel"       = "tipo_de_piel"
                          ),
                          # selected  = "none"
                        ),
                        selectizeInput(
                          inputId   = "abund_ids_grp",
                          label     = "Seleccionar ID(s) a resaltar:",
                          choices   = sort(unique(tablas$abundance_species$id)),
                          selected  = NULL,
                          multiple  = TRUE
                        )
                      ),
            
                      bs4Card(
                        title       = "Comparación de Boxplots",
                        status      = "primary",
                        solidHeader = FALSE,
                        width       = 10,
                        collapsible = FALSE,
                        maximizable = TRUE,         # añade el botón de expandir a pantalla completa
                        plotlyOutput("abund_boxplot_multi", height = "450px")
                      )
                    ),
            
                    fluidRow(
                      bs4Card(
                        title       = "Datos Filtrados",
                        status      = "primary",
                        solidHeader = FALSE,
                        width       = 12,
                        DTOutput("abund_table_grupal")
                      )
                    )
                  )
          ))),
      
      ## === UI: pestaña VIAS METABOLICAS ===
      bs4TabItem(
        tabName = "pathways",
        bs4Card(
          title       = "Exploración por Vías Metabólicas",
          status      = "primary",
          solidHeader = TRUE,
          width       = 12,
          
          tabsetPanel(
            id   = "pathway_tabs",
            type = "tabs",
            
            ## 1) Sub‐pestaña “General”
            tabPanel(
              title = "Individual",
              value = "general",
              fluidRow(
                bs4Card(
                  title       = "Filtros",
                  status      = "info",
                  solidHeader = TRUE,
                  width       = 3,
                  # 1.1 Seleccionar vía a explorar
                  selectInput(
                    "pathway_sel",
                    "Seleccionar Vía:",
                    choices  = sort(unique(tablas$pathways_values$pathway)),
                    selected = sort(unique(tablas$pathways_values$pathway))[1]
                  ),
                  # 1.2 Agrupar por metadata
                  selectInput(
                    "pathway_group",
                    "Dividir por:",
                    choices   = c(
                      "Ninguno"            = "none",
                      "Sexo"               = "sexo",
                      "Rango Etario"       = "rango_etario",
                      "Enfermedad"         = "antecedente_enfermedad",
                      "Tipo de Piel"       = "tipo_de_piel"
                    ),
                    selected  = "none"
                  ),
                  # 1.3 Seleccionar ID(s) a resaltar
                  selectizeInput(
                    "pathway_ids",
                    "Seleccionar ID(s) a resaltar:",
                    choices  = sort(unique(tablas$pathways_values$id)),
                    multiple = TRUE
                  )
                ),
                bs4Card(
                  title       = "Distribución de Valor de Vía",
                  status      = "primary",
                  solidHeader = FALSE,
                  width       = 9,
                  plotlyOutput("pathway_plot_general", height = "450px")
                )
              ),
              fluidRow(
                bs4Card(
                  title       = "Datos Seleccionados",
                  status      = "primary",
                  solidHeader = FALSE,
                  width       = 12,
                  DTOutput("pathway_table_general")
                )
              )
            ),
            
            ## 2) Sub‐pestaña “Por Clasificación”
            tabPanel(
              title = "Por Clasificación",
              value = "clasificacion",
              fluidRow(
                bs4Card(
                  title       = "Filtros",
                  status      = "info",
                  solidHeader = TRUE,
                  width       = 2,
                  # 2.1 Elegir clasificación
                  selectInput(
                    "pathway_class",
                    "Seleccionar Clasificación:",
                    choices   = c(
                      "Anti Aging"        = "anti_aging",
                      "Inflamación"       = "inflamacion",
                      "Anti Oxidation"    = "anti_oxidation",
                      "NAD Consumo"       = "NAD_consumo",
                      "Biosíntesis"       = "biosintesis",
                      "Oxidación / Glicosilación"       = "oxidacion_glicosilacion"
                    ),
                    selected = NULL
                  ),
                  # 2.2 Agrupar por metadata
                  selectInput(
                    "pathway_group_cls",
                    "Dividir por:",
                    choices   = c(
                      "Ninguno"            = "none",
                      "Sexo"               = "sexo",
                      "Rango Etario"       = "rango_etario",
                      "Enfermedad"         = "antecedente_enfermedad",
                      "Tipo de Piel"       = "tipo_de_piel"
                    ),
                    selected  = "none"
                  ),
                  # 2.3 Seleccionar ID(s) a resaltar
                  selectizeInput(
                    "pathway_ids_grp",
                    "Seleccionar ID(s) a resaltar:",
                    choices  = sort(unique(tablas$pathways_values$id)),
                    multiple = TRUE
                  )
                ),
                bs4Card(
                  title       = "Distribución por Vías",
                  status      = "primary",
                  solidHeader = FALSE,
                  width       = 10,
                  plotlyOutput("pathway_plot_cls", height = "450px")
                )
              ),
              fluidRow(
                bs4Card(
                  title       = "Datos Seleccionados",
                  status      = "primary",
                  solidHeader = FALSE,
                  width       = 12,
                  DTOutput("pathway_table_cls")
                )
              )
            )
          )
        )
      ),
      
      ## === UI: pestaña REPORTES PACIENTES ==
      
      bs4TabItem(
        tabName = "reports",
        ## === UI: selector + título dinámico ===
        fluidRow(
          # Columna para el selector, más ancha
          column(
            width = 3,
            bs4Card(
              title       = "Seleccionar Paciente",
              status      = "info",
              solidHeader = TRUE,
              width       = NULL,  # ya está controlado por column()
              # Ojo: forzamos que el selectize ocupe todo el ancho
              div(style = "width: 50%;",
                  selectizeInput(
                    inputId   = "report_patient_id",
                    label     = "ID de Paciente:",
                    choices   = sort(unique(tablas$pacientes$id)),
                    selected  = NULL,
                    multiple  = FALSE,
                    options   = list(
                      placeholder = 'Elige un paciente…',
                      # aquí le decís a selectize que use todo el ancho
                      width = '50%'  
                    )
                  )
              )
            )
          ),
          # Columna para el título dinámico
          column(
            width = 6,
            # Ajusta el padding-top para bajarlo o subirlo
            div(style = "padding-top: 4rem;",
                uiOutput("report_header_ui")
            )
          )
        ),
        # 2) Metadatos clínicos
        fluidRow(
          bs4Card(
            title       = "Datos Demográficos y Clínica",
            status      = "primary",
            solidHeader = TRUE,
            width       = 12,
            uiOutput("report_metadata")    # aquí iremos metiendo valueBoxes o una DT
          )
        ),
        # 3) QC Metrics
        fluidRow(
          bs4Card(
            title = "Control de Calidad",
            status = "warning",
            solidHeader = TRUE,
            width = 12,
            bs4Card(
              title       = "Resultados FastQC",
              status      = "warning",
              solidHeader = FALSE,
              collapsible = FALSE,
              width       = 2,
              uiOutput("report_qc_metrics_dl")
            ),
            bs4Card(
              title       = "Secuenciación: GC% vs Counts",
              status      = "warning",
              solidHeader = FALSE,
              collapsible = FALSE,
              width       = 8,
              plotlyOutput("report_qc_single", height = "400px")
            ),
            actionButton(
              inputId = "qc_help_btn",
              label   = "Interpretación Resultados",
              icon    = icon("question-circle"),
              style   = "material-flat",
              color = "warning",
              size = "lg",
            )
          )
        ),
        
        # Perfil Taxonómico
        fluidRow(
          bs4Card(
            title       = "Perfil Taxonómico",
            status      = "success",
            solidHeader = TRUE,
            width       = 12,

            # — TABLAS: Filo sobre Género a la izq, Especies a la der —
            fluidRow(
              # Columna izquierda: Filo + Género
              column(
                width = 6,
                bs4Card(
                  title       = "Filos",
                  status      = "success",
                  solidHeader = FALSE,
                  collapsible = FALSE,
                  width       = 12,
                  DTOutput("report_filo_rango")
                ),
                bs4Card(
                  title       = "Géneros",
                  status      = "success",
                  solidHeader = FALSE,
                  collapsible = FALSE,
                  width       = 12,
                  DTOutput("report_genus_rango")
                )
              ),
              # Columna derecha: Especies
              column(
                width = 6,
                bs4Card(
                  title       = "Especies",
                  status      = "success",
                  solidHeader = FALSE,
                  collapsible = FALSE,
                  width       = 12,
                  DTOutput("report_species_rango")
                )
              )
            ),

            # — Gráficos abajo, centrados —
            fluidRow(
              column(width = 1),
              bs4Card(
                title       = "Filos",
                status      = "success",
                solidHeader = FALSE,
                collapsible = FALSE,
                width       = 3,
                plotlyOutput("report_filo_top3_compare", height = "450px")
              ),
              bs4Card(
                title       = "Géneros",
                status      = "success",
                solidHeader = FALSE,
                collapsible = FALSE,
                width       = 3,
                plotlyOutput("report_genus_top3_compare", height = "450px")
              ),
              bs4Card(
                title       = "Especies",
                status      = "success",
                solidHeader = FALSE,
                collapsible = FALSE,
                width       = 3,
                plotlyOutput("report_species_top3_compare", height = "450px")
              ),
              column(width = 2)
            )

          )
        ),
        
        
        # 5) Vías Metabólicas
        fluidRow(
          bs4Card(
            title = "Vías Metabólicas y Clasificaciones",
            status = "info",
            solidHeader = TRUE,
            width = 12,
            fluidRow(
              bs4Card(
                width = 6,
                title = "Vías Metabólicas por Clasificación",
                footer = tags$p(
                  "[AR = Aging Related] - [AntiAR = Anti-Aging Related]"
                ),
                status = "info",
                solidHeader = FALSE,
                tabsetPanel(
                  id = ("report_pathways_tabs"),
                  tabPanel("AR - NAD Consumo",             DTOutput("report_pathways_NAD_consumo")),
                  tabPanel("AR - Inflamación",             DTOutput("report_pathways_inflamacion")),
                  tabPanel("AR - Oxidación / Glicosilación", DTOutput("report_pathways_oxidacion_glicosilacion")),
                  tabPanel("AntiAR - Anti-Aging",              DTOutput("report_pathways_anti_aging")),
                  tabPanel("AntiAR - Biosíntesis",             DTOutput("report_pathways_biosintesis")),
                  tabPanel("AntiAR - Anti-oxidation",          DTOutput("report_pathways_anti_oxidation"))
                )),
              # Tabla comparativa
              bs4Card(
                width = 6,
                title       = "Top 10 Descripción",
                status      = "info",
                solidHeader = FALSE,
                collapsible = FALSE,
                DTOutput("report_pathways_compare")
              )),
            fluidRow(
              #Comparación segun CLASIFICACION
              bs4Card(
                title       = "Comparativa por Clasificación",
                status      = "info",
                solidHeader = FALSE,
                collapsible = FALSE,
                width       = 12,
                column(
                  width = 6,
                  bs4Card(
                    title       = "Aging Related",
                    footer = tags$p(
                      "El valor del paciente debe encontrarse por ",
                      tags$strong("debajo"),
                      " de la referencia."
                    ),
                    status      = "info",
                    solidHeader = FALSE,
                    collapsible = FALSE,
                    width       = NULL,
                    DTOutput("report_pathways_ageing_related"),
                    bs4Callout(
                      width = 12,
                      title       = "Ageing Related",
                      status      = "info",
                      solidHeader = FALSE,
                      icon        = shiny::icon("chart-bar"),
                      tags$p(
                        textOutput("msgageing", inline = TRUE)
                      )
                    )
                  )),
                column(
                  width = 6,
                  bs4Card(
                    title       = "Anti‐Aging Related",
                    footer = tags$p(
                      "El valor del paciente debe encontrarse por ",
                      tags$strong("arriba"),
                      " de la referencia."
                    ),
                    status      = "info",
                    solidHeader = FALSE,
                    collapsible = FALSE,
                    width       = NULL,
                    DTOutput("report_pathways_antiaging_related"),
                    bs4Callout(
                      width = 12,
                      title       = "Anti Aging Related",
                      status      = "info",
                      solidHeader = FALSE,
                      icon        = shiny::icon("chart-bar"),
                      tags$p(
                        textOutput("msgantiaging", inline = TRUE)
                      )
                    )
                  )
                ) 
              )
            )
          )
        ),
        # 8) Indicador VIRUS
        fluidRow(
          bs4Card(
            title       = "Indicador Virus",
            status      = "purple",    
            solidHeader = TRUE,
            width       = 12,
            column(
              width = 7,
              
              # Gráfico
              plotOutput("plotVirus", height = "120px"),
              br(),
              # Callout con mensaje y recomendaciones
              bs4Callout(
                width = 12,
                title       = "Interpretación presencia de Virus",
                status      = "info",
                solidHeader = FALSE,
                icon        = shiny::icon("chart-bar"),
                tags$p(
                  htmlOutput("mensajeVirus")
                )
              )
            ),
            column(
              width = 5,
              # Tabla de virus
              DT::DTOutput("tablaVirus")
            )
          )
        ),
        # INDICES
        fluidRow(
          # Columna izquierda: Índice CANTIDAD + VARIABILIDAD
          column(
            width = 6,
            bs4Card(
              title       = "Índice Variabilidad",
              status      = "olive",
              solidHeader = TRUE,
              width       = 12,
              
              # Gráfico
              plotOutput("plotVar", height = "120px"),
              br(),
              
              # Callout único con ambas oraciones
              bs4Callout(
                width = 12,
                title       = "Interpretación estado taxonomia",
                status      = "info",
                solidHeader = FALSE,
                icon        = shiny::icon("chart-bar"),
                tags$p(
                  textOutput("msgVar", inline = TRUE)
                )
              )
            ),
            bs4Card(
              title       = "Índice Cantidad",
              status      = "olive",
              solidHeader = TRUE,
              width       = 12,
              
              # Gráfico
              plotOutput("plotScore", height = "120px"),
              br(),
              
              # Callout único con ambas oraciones
              bs4Callout(
                width = 12,
                title       = "Interpretación estado taxonomia",
                status      = "info",
                solidHeader = FALSE,
                icon        = shiny::icon("chart-bar"),
                tags$p(
                  textOutput("msgScore", inline = TRUE)
                )
              )
            )
          ),
          
          # Columna derecha: ENVEJECIMIENTO + TIPO DE PIEL
          
          column(
            width = 6,
            bs4Card(
              title       = "Índice Envejecimiento",
              status      = "olive",
              solidHeader = TRUE,
              width       = 12,

              # Gráfico
              plotOutput("plotIndice", height = "120px"),
              br(),

              # Callout único con ambas oraciones
              bs4Callout(
                width = 12,
                title       = "Interpretación estado microbioma",
                status      = "info",
                solidHeader = FALSE,
                icon        = shiny::icon("chart-bar"),
                tags$p(
                  textOutput("msgIndice", inline = TRUE),
                  textOutput("subMensaje", inline = TRUE)
                )
              )
            ),
            bs4Card(
              title       = "Índicador Tipo de Piel",
              status      = "olive",
              solidHeader = TRUE,
              width       = 12,
              
              # Gráfico
              plotOutput("plotTipoPiel", height = "120px"),
              br(),
              
              # Callout único con ambas oraciones
              bs4Callout(
                width = 12,
                title       = "Interpretación Indicador",
                status      = "info",
                solidHeader = FALSE,
                icon        = shiny::icon("chart-bar"),
                tags$p(
                  textOutput("mensajeTipoPiel", inline = TRUE)
                )
              )
            )
          )
        ),
        # 9) INDICADOR tipo de piel y DEV PERSONALIZADA
        
        fluidRow(
          # DEVOLUCION + RECOMENDACIONES
            bs4Card(
              title       = "Devolución",
              status      = "olive",
              solidHeader = TRUE,
              width       = 12,
              
              # Callout único con oraciones
              bs4Callout(
                width = 12,
                title       = "Basándonos en tus condiciones...",
                status      = "info",
                solidHeader = FALSE,
                icon        = shiny::icon("chart-bar"),
                tags$p(
                  textOutput("dev_cantidades", inline = TRUE),
                  textOutput("devScore", inline = TRUE),
                  textOutput("devEdad",  inline = TRUE),
                  textOutput("devPiel", inline = TRUE),
                  textOutput("dev_virus", inline = TRUE)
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
                    htmlOutput("textoIndices")
                  )
                ),
                bs4Callout(
                  width = 12,
                  title       = "Envejecimiento de la Piel",
                  status      = "info",
                  solidHeader = FALSE,
                  tags$p(
                    htmlOutput("textoEnvejecimiento")
                  )
                ),
                bs4Callout(
                  width = 12,
                  title       = "Rasgos de la Piel",
                  status      = "info",
                  solidHeader = FALSE,
                  tags$p(
                    htmlOutput("textoPiel")
                  )
                ),
                bs4Callout(
                  width = 12,
                  title       = "Funciones claves para una piel Saludable",
                  status      = "info",
                  solidHeader = FALSE,
                  tags$p(
                    htmlOutput("textoPathways")
                  )
                )
              )
            )
        ),
        
        # 10) Botón de descarga al pie
        fluidRow(
          bs4Card(
            title       = "",
            status      = "orange",
            solidHeader = FALSE,
            width       = 12,
            align       = "center",
            downloadButton(
              outputId = ("report_download"),
              label    = "Descargar Reporte PDF",
              class    = "btn btn-primary btn-lg"
            )
          )
        )
      )
      
      # ## === UI: pestaña ESTADO DE MUESTRAS ===
      # bs4TabItem(
      #   tabName = "estado_muestra",
      #   fluidRow(
      #     bs4Card(
      #       title = "Control de Estado de Muestra",
      #       width = 12,
      #       # Botones para cambiar entre MODO LECTURA y MODO EDICIÓN
      #       actionButton("editar_estado",  "Editar Paciente",         icon = icon("edit"), width = "150px", status = "success", size = "lg"),
      #       br(), 
      #       # --- UI DINÁMICO para editar una sola fila (oculto inicialmente) ---
      #       div(
      #         id = "contenedor_form", 
      #         style = "display: none;",
      #         
      #         # 1) SelectInput para elegir qué ID editar
      #         selectInput(
      #           "id_to_edit",
      #           label   = "Seleccione el ID a editar:",
      #           choices = NULL  # se rellenará en server
      #         ),
      #         # 2) Aquí generaremos dinámicamente los 6 checkboxes
      #         uiOutput("checkboxes_unico"),
      #         # 3) Botón para guardar los cambios solo de ese paciente
      #         actionButton("guardar_unico", " Guardar cambio", icon = icon("save"), width = "120px", status = "danger", size = "lg"),
      #         tags$hr()
      #       ),
      #       # --- TABLA PRINCIPAL (read-only) ---
      #       DTOutput("tabla_estado")
      #     )
      #   )
      # )
    )
  ),
  
  controlbar = bs4DashControlbar(),
  footer = bs4DashFooter(left = "BIOTA © 2025", right = "v1.0"),
  fullscreen = TRUE
)



# UI de paciente
paciente_ui <- bs4DashPage(
  title = "Portal Paciente",

  header = bs4DashNavbar(
    skin = "light",
    status = "white",
    border = TRUE,
    controlbarIcon = NULL,
    rightUi = NULL,
    title = tags$img(src = "biota_logo.png", height = "50px", style = "margin-left: 15px;")
  ),

  sidebar = bs4DashSidebar(
    skin = "dark",
    status = "primary",
    title = "Menú",
    brandColor = "primary",
    elevation = 3,
    opacity = 0.9,
    bs4SidebarMenu(
      id = "biota_paciente",
      bs4SidebarMenuItem("Reporte Personal", tabName = "reporte", icon = icon("table")),
      bs4SidebarMenuItem("Ayuda", tabName = "ayuda", icon = icon("exclamation-triangle"))
    ),

    tags$div(
      style = "
        position: absolute;
        bottom: 3rem;
        width: 90%;
        text-align: center;
      ",
      actionButton(
        inputId = ".shinymanager_logout",
        label   = "Cerrar sesión",
        icon    = icon("sign-out-alt"),
        class   = "btn btn-primary btn-lg",
        style   = "
          width: 80% !important;
          font-size: 1.5rem !important;
          padding: 1rem 0 !important;
        "
      )
    )
  ),

  body = bs4DashBody(
    tags$head(
      tags$style(HTML("
      /* Estilo general de fuentes */
      body, .content-wrapper, .main-header, .main-sidebar {
        font-size: 16px !important;
      }

      .small-box .inner p {
        font-size: 1.5em !important;
      }

      /* Navegación */
      .nav-sidebar .nav-link {
        font-size: 1.1em !important;
      }

      /* Títulos de tarjetas */
      .card-title {
        font-size: 1.4em !important;
        font-weight: 600;
      }

      /* Plots */
      .plot-output {
        font-size: 1.1em;
      }
    "))
    ),
    bs4TabItems(
      bs4TabItem(
        tabName = "reporte",
        reportModuleUIPac("rep_mod_pac")
      ),
      bs4TabItem(
        tabName = "ayuda",
        h1("Ante cualquier consulta contactarse con la Ing. DANIELA ORSCHANSKI")
      )
    )
  )
)

doctor_ui <- bs4DashPage(
  
  title = "Reportes BiotaLife",
  
  header = bs4DashNavbar(
    skin = "light",
    status = "white",
    border = TRUE,
    controlbarIcon = NULL,
    rightUi = NULL,
    title = tags$img(src = "biota_logo.png", height = "50px", style = "margin-left: 15px;")
  ),
  
  sidebar = bs4DashSidebar(
    skin = "dark",
    status = "primary",
    title = "Menú",
    brandColor = "primary",
    elevation = 3,
    opacity = 0.9,
    bs4SidebarMenu(
      id = "biota_doctor",
      bs4SidebarMenuItem("Reportes", tabName = "reports", icon = icon("table")),
      bs4SidebarMenuItem("Ayuda", tabName = "ayuda", icon = icon("exclamation-triangle"))
    ),
    tags$div(
      style = "
        position: absolute;
        bottom: 3rem;
        width: 90%;
        text-align: center;
      ",
      actionButton(
        inputId = ".shinymanager_logout",
        label   = "Cerrar sesión",
        icon    = icon("sign-out-alt"),
        class   = "btn btn-primary btn-lg",
        style   = "
          width: 80% !important;
          font-size: 1.5rem !important;
          padding: 1rem 0 !important;
        "
      )
    )
  ),
  
  body = bs4DashBody(
    tags$head(
      tags$style(HTML("
      /* Estilo general de fuentes */
      body, .content-wrapper, .main-header, .main-sidebar {
        font-size: 16px !important;
      }
      
      .small-box .inner p {
        font-size: 1.5em !important;
      }
      
      /* Navegación */
      .nav-sidebar .nav-link {
        font-size: 1.1em !important;
      }
      
      /* Títulos de tarjetas */
      .card-title {
        font-size: 1.4em !important;
        font-weight: 600;
      }
      
      /* Plots */
      .plot-output {
        font-size: 1.1em;
      }
    "))
    ),
    bs4TabItems(
      bs4TabItem(
        tabName = "reports",
        reportModuleUIDoc("rep_mod_doc", ids_disponibles = sort(unique(tablas$pacientes$id)))
      ),
      bs4TabItem(
        tabName = "ayuda",
        h1("Ante cualquier consulta contactarse con la Ing. DANIELA ORSCHANSKI")
      )
    )
  )
)

#UI APP GENERAL
ui <- secure_app(
  # Tu UI “vacía” que luego rellena main_ui
  fluidPage(
    useShinyjs(),
    uiOutput("main_ui")
  ),
  
  theme = NULL,
  # — Forzar botón y header verde “success” —
  status = "success",
  
  # — Inyectar CSS que anula estilos y pone tu logo + colores —
  head_auth = tags$head(
    tags$style(HTML("
      /* 1) Fondo celeste de toda la página */
      html, body, .shinymanager-auth-container {
        background: #e0f7fa !important;
      }
      
      /* 3) Panel blanco (contenedor) */
      .panel-auth {
        background: white !important;
        border-radius: 20px !important;
        box-shadow: 0 4px 10px rgba(0,0,0,0.1) !important;
        width-max: 20% !important;
        margin: 100px auto !important;
        padding: 50px !important;
        text-align: center !important;
      }
      
      /* 4) Cabecera verde (“Please authenticate” o tu título) */
      .panel-auth .panel-heading {
        background-color: #1f7a1f !important;
        border-bottom: none !important;
        width: 100% !important;
      }
      .panel-auth .panel-heading .panel-title {
        color: white !important;
        font-size: 28px !important;
        text-align: center !important;
      }
      
      /* 5) Cuerpo del panel (inputs + botón) */
      .panel-auth .panel-body {
        width: 100% !important;
      }
      
      /* 6) Pseudo-elemento para el logo */
      .panel-auth:before {
        content: '';
        display: block;
        background: url('biota_logo.png') no-repeat center center !important;
        background-size: contain !important;
        height: 100px !important;
      }
      
      /* 7) Inputs, labels y botón */
      .panel-auth .form-group {
        margin-bottom: 10px !important;
        text-align: left !important;
      }
      .panel-auth label {
        font-size: 20px !important;
        font-weight: 600 !important;
      }
      .panel-auth input {
        font-size: 20px !important;
        height: 45px !important;
      }
      .panel-auth .btn-default {
        background-color: #1f7a1f !important;
        border-color: #1f7a1f !important;
        color: white !important;
        width: 60% !important;
        padding: 12px !important;
        font-size: 18px !important;
      }
      .panel-auth .btn-default:hover {
        background-color: #145c14 !important;
      }
    "))
  )
)

#SERVER ----------------------------------------------

server <- function(input, output, session) {
  
  # autenticación
  auth <- secure_server(check_credentials = check_credentials(creds))
  
  observe({
    session$userData$user_type <- auth$role
  session$userData$user_id   <- auth$user_id
  })
  
  
  # renderUI para cambiar pantallas según rol
  output$main_ui <- renderUI({
    switch(
      session$userData$user_type,
      biota    = biota_ui,
      doctor   = doctor_ui,
      paciente = paciente_ui
    )
  })
  
  reportModuleServerDoc(
    id = "rep_mod_doc",
    ids_disponibles = sort(unique(tablas$pacientes$id)),
    tablas = tablas
  )
  
  reportModuleServerPac(
    id = "rep_mod_pac",
    user_id = reactive(session$userData$user_id),
    tablas = tablas
  )
  
  # Render de tablas para BIOTA
  output$tabla_pacientes <- renderDT({ render_tabla(tablas$pacientes) })
  
  #cosas de server para TABITEM INDICADORES
  # 1. Total de pacientes
  output$vb_total_pacientes <- renderbs4ValueBox({
    total_pacientes <- nrow(tablas$pacientes)
    bs4ValueBox(
      value = HTML(sprintf("<span style='font-size: 40px; font-weight: bold;'>%s</span>", total_pacientes)),
      subtitle = "Total",
      icon = icon("users"),
      color = "primary"
    )
  })
  
  # 2. Número de hombres
  output$vb_hombres <- renderbs4ValueBox({
    hombres <- sum(tablas$pacientes$sexo == "Masculino", na.rm = TRUE)
    bs4ValueBox(
      value = HTML(sprintf("<span style='font-size: 30px; font-weight: bold;'>%s</span>", hombres)),
      subtitle = "Hombres",
      icon = icon("mars"),
      color = "lightblue"
    )
  })


  # 3. Número de mujeres
  output$vb_mujeres <- renderbs4ValueBox({
    mujeres <- sum(tablas$pacientes$sexo == "Femenino", na.rm = TRUE)
    bs4ValueBox(
      value = HTML(sprintf("<span style='font-size: 30px; font-weight: bold;'>%s</span>", mujeres)),
      subtitle = "Mujeres",
      icon = icon("venus"),
      color = "pink"
    )
  })
  
  # 5. de HISTORIAS CLINICAS
  # Antecedentes de enfermedad
  output$vb_antecedente <- renderbs4ValueBox({
    req(tablas$metadata)
    
    cantidad <- tablas$metadata %>%
      filter(antecedente_enfermedad == 1) %>%
      nrow()
    
    bs4ValueBox(
      value = HTML(sprintf("<span style='font-size: 28px; font-weight: bold;'>%s</span>", cantidad)),
      subtitle = "Antecedentes de enfermedad",
      icon = icon("notes-medical"),
      color = "danger"
    )
  })
  
  # Bajo tratamiento médico
  output$vb_tratamiento <- renderbs4ValueBox({
    req(tablas$metadata)
    
    cantidad <- tablas$metadata %>%
      filter(tratamiento_medico == 1) %>%
      nrow()
    
    bs4ValueBox(
      value = HTML(sprintf("<span style='font-size: 28px; font-weight: bold;'>%s</span>", cantidad)),
      subtitle = "Bajo tratamiento médico",
      icon = icon("user-md"),
      color = "warning"
    )
  })
  
  
  
  #4 Grafico de torta tipo de piel
  # Función para renderizar el gráfico de torta
  output$grafico_piel <- renderEcharts4r({
    req(tablas$metadata)
    
    # Reemplazamos NA por "No asignado" y contamos las ocurrencias por tipo de piel
    conteo <- tablas$metadata %>%
      mutate(tipo = ifelse(is.na(tipo_de_piel), "No asignado", tipo_de_piel)) %>%
      count(tipo)
    
    # Creamos el gráfico de torta
    conteo %>%
      e_charts(tipo) %>%
      e_pie(n, name = "Tipo de Piel", radius = c("30%", "70%"), itemStyle = list(borderRadius = 5),label = list(formatter = "{c}", fontSize = 18)) %>%
      e_tooltip(formatter = "{b}: {c} ({d}%)") %>%
      e_legend(position = "right") %>%
      e_color(c("#6c757d", "#17a2b8", "#ffc107", "#28a745")) %>%
      e_theme("infographic")
  })
  
    
  # 5 Edad promedio de hombres y mujeres (usamos la tabla "pacientes" y "metadata")
  output$plot_edad_promedio <- renderEcharts4r({
    req(tablas$pacientes, tablas$metadata)
    
    # Unimos pacientes y metadata por ID
    datos_completos <- merge(tablas$pacientes, tablas$metadata, by = "id", all.x = TRUE)
    
    # Filtramos datos válidos
    datos_completos <- datos_completos %>%
      filter(!is.na(edad), edad >= 10, edad <= 90, !is.na(sexo))
    
    # Definimos los cortes de edad (bins de 10 a 90)
    datos_completos <- datos_completos %>%
      mutate(rango_edad = cut(
        edad,
        breaks = seq(10, 90, by = 10),
        include.lowest = TRUE,
        right = FALSE,
        labels = paste(seq(10, 80, 10), seq(19, 89, 10), sep = "-")
      ))
    
    # Contamos pacientes por rango y sexo
    datos_completos %>%
      count(rango_edad, sexo) %>%
      tidyr::pivot_wider(names_from = sexo, values_from = n, values_fill = 0) %>%
      e_charts(rango_edad) %>%
      e_bar(Masculino, name = "Hombres", stack = "grupo", color = "#66c2ff") %>%
      e_bar(Femenino, name = "Mujeres", stack = "grupo", color = "#ff99cc") %>%
      e_tooltip(trigger = "axis") %>%
      e_legend(right = "10%") %>%
      e_y_axis(name = "Cantidad") %>%
      e_x_axis(name = "Edad (rango)", axisLabel = list(rotate = 45)) %>%
      e_theme("infographic")
  })
  
  # 6. Gráfico: PIE CHART rangos etarios (formato “infographic”)
  output$pie_rangos <- renderEcharts4r({
    req(tablas$pacientes)
    
    colores_coral <- c("#f9dcc4", "#f4a261", "#e76f51")
    
    tablas$pacientes %>%
      filter(!is.na(rango_etario)) %>%
      count(rango_etario, name = "Pacientes") %>%
      e_charts(rango_etario) %>%
      e_pie(
        Pacientes,
        name       = "Pacientes",
        radius     = c("30%", "70%"),
        itemStyle  = list(borderRadius = 5),
        label      = list(formatter = "{c}", fontSize = 18)
      ) %>%
      e_tooltip(formatter = "{b}: {c} ({d}%)") %>%
      e_legend(position = "right") %>%
      e_color(colores_coral) %>%
      e_theme("infographic")
  })
  
    
    #plot fecha cita
    #Observador para actualizar el rango de fechas automáticamente
    observe({
      req(tablas$pacientes)
      updateDateRangeInput(session, "rango_fechas",
                           start = min(tablas$pacientes$fecha_cita, na.rm = TRUE),
                           end = max(tablas$pacientes$fecha_cita, na.rm = TRUE))
    })
    
    # Gráfico: Fecha de Carga
    output$plot_fecha_cita <- renderPlotly({
      req(input$rango_fechas, tablas$pacientes)

      # Filtramos los datos por el rango de fechas seleccionado
      datos_filtrados <- tablas$pacientes %>%
        filter(fecha_cita >= input$rango_fechas[1], fecha_cita <= input$rango_fechas[2]) %>%
        count(fecha_cita)

      # Creamos el gráfico
      plot_ly(data = datos_filtrados, x = ~fecha_cita, y = ~n, type = 'bar', marker = list(color = "#1f77b4")) %>%
        layout(
          xaxis = list(title = "Fecha"),
          yaxis = list(title = "Cantidad de Pacientes")
        )
    })

    
  #Para pestaña de QC warnings -------------------------------------------------
    
    # Reactivo base que filtra DHBo=0 o 1
    qc_base <- reactive({
      req(tablas$gc_counts)
      tablas$gc_counts %>% filter(DHBo %in% c(0, 1, "0", "1"))
    })
    
    # 1) Reactive para rango Y compartido
    y_range <- reactive({
      # NO usamos req(input$qc_sync) aquí
      if (isTRUE(input$qc_sync)) {
        all_counts <- qc_base()$counts
        c(min(all_counts, na.rm = TRUE),
          max(all_counts, na.rm = TRUE))
      } else {
        NULL
      }
    })
    
    # rectángulo sombreado de 30 a 45 en GC_content
    shade0 <- list(
      type   = "rect",
      x0     = 30, x1 = 45,
      y0     = 0,  y1 = 1,
      xref   = "x", yref = "paper",
      fillcolor = "red",
      opacity   = 0.2,
      line      = list(width = 1)
    )
    # anotación fija
    ann0 <- list(
      x        = 37.5,             # posicion horizontal en GC_content
      y        = 1.05,           # un poquito arriba del panel (paper)
      xref     = "x",
      yref     = "paper",
      text     = "%GC humano",
      showarrow= FALSE,
      font     = list(color = "red", size = 15),
      bgcolor  = "rgba(255,255,255,0.7)"
    )
    
    # rectángulo sombreado de 55 a 70 en GC_content
    shade1 <- list(
      type   = "rect",
      x0     = 50, x1 = 70,
      y0     = 0,  y1 = 1,
      xref   = "x", yref = "paper",
      fillcolor = "lightblue",
      opacity   = 0.3,
      line      = list(width = 1)
    )
    # anotación fija
    ann1 <- list(
      x        = 60,             # punto medio del sombreado
      y        = 1.05,
      xref     = "x",
      yref     = "paper",
      text     = "%GC bacteria",
      showarrow= FALSE,
      font     = list(color = "blue", size = 15),
      bgcolor  = "rgba(255,255,255,0.7)"
    )
    
    
    # 2) Gráfico DHBo = 0 con área sombreada entre GC 30 y 45
    output$qc_plot_0 <- renderPlotly({
      req(input$qc_id)
      df0 <- qc_base() %>% filter(DHBo == 0)
      
      p <- plot_ly()
      
      # todas las líneas grises
      for(idv in setdiff(unique(df0$id), input$qc_id)) {
        tmp <- df0[df0$id == idv, ]
        p <- add_trace(
          p, data = tmp,
          x = ~GC_content, y = ~counts,
          type = "scatter", mode = "lines",
          line = list(color = "lightgray", width = 1),
          showlegend = FALSE
        )
      }
      
      # línea seleccionada en rojo
      df_sel <- df0[df0$id == input$qc_id, ]
      if (nrow(df_sel)) {
        p <- add_trace(
          p, data = df_sel,
          x = ~GC_content, y = ~counts,
          type = "scatter", mode = "lines",
          line = list(color = "red", width = 4),
          name = input$qc_id
        )
      }
      
      p %>% layout(
        shapes = list(shade0,shade1),
        annotations = list(ann0,ann1),
        xaxis  = list(title = "GC Content (%)"),
        yaxis  = if (isTRUE(input$qc_sync)) {
          list(title = "Counts", range = y_range())
        } else {
          list(title = "Counts")
        }
      )
    })
    
    # 3) Gráfico DHBo = 1 con área sombreada entre GC 55 y 70
    output$qc_plot_1 <- renderPlotly({
      req(input$qc_id)
      df1 <- qc_base() %>% filter(DHBo == 1)
      
      p <- plot_ly()
      
      # todas las líneas grises
      for(idv in setdiff(unique(df1$id), input$qc_id)) {
        tmp <- df1[df1$id == idv, ]
        p <- add_trace(
          p, data = tmp,
          x = ~GC_content, y = ~counts,
          type = "scatter", mode = "lines",
          line = list(color = "lightgray", width = 1),
          showlegend = FALSE
        )
      }
      
      # línea seleccionada en azul
      df_sel <- df1[df1$id == input$qc_id, ]
      if (nrow(df_sel)) {
        p <- add_trace(
          p, data = df_sel,
          x = ~GC_content, y = ~counts,
          type = "scatter", mode = "lines",
          line = list(color = "blue", width = 4),
          name = input$qc_id
        )
      }
      
      p %>% layout(
        shapes = list(shade1,shade0),
        annotations = list(ann1,ann0),
        xaxis  = list(title = "GC Content (%)"),
        yaxis  = if (isTRUE(input$qc_sync)) {
          list(title = "Counts", range = y_range())
        } else {
          list(title = "Counts")
        }
      )
    })
    
    
    #INFOBOXES DE DATOS PARTICULARES
    
    # InfoBox Top 3 para DHBo = 0
    output$ibox_dhbo0 <- renderbs4InfoBox({
      # Computar top 3 IDs por max(counts) en DHBo=0
      top3_0 <- qc_base() %>%
        filter(DHBo == 0) %>%
        group_by(id) %>%
        summarise(max_count = max(counts, na.rm = TRUE), .groups = "drop") %>%
        arrange(desc(max_count)) %>%
        slice_head(n = 3) %>%
        pull(id)
      
      bs4InfoBox(
        title      = "Pre Dehost",
        value      = paste("ID ", top3_0, collapse = ", "),
        icon       = icon("user-md"),
        color      = "navy",
        fill       = TRUE,
        gradient   = TRUE,
        elevation  = 2,
        width      = 6
      )
    })
    
    # InfoBox Top 3 para DHBo = 1
    output$ibox_dhbo1 <- renderbs4InfoBox({
      # Computar top 3 IDs por max(counts) en DHBo=1
      top3_1 <- qc_base() %>%
        filter(DHBo == 1) %>%
        group_by(id) %>%
        summarise(max_count = max(counts, na.rm = TRUE), .groups = "drop") %>%
        arrange(desc(max_count)) %>%
        slice_head(n = 3) %>%
        pull(id)
      
      bs4InfoBox(
        title      = "Post Dehost (DHBo)",
        value      = paste("ID ", top3_1, collapse = ", "),
        icon       = icon("bug"),
        color      = "navy",
        fill       = TRUE,
        gradient   = TRUE,
        elevation  = 2,
        width      = 6
      )
    })
    
    
  #Para pestaña de ABUNDANCIA SPECIES ------------------------------------------
    
    # Reactivo base: unen abundance + pacientes + metadata
    df_abund_all <- reactive({
      req(tablas$abundance_species, tablas$pacientes, tablas$metadata)
      tablas$abundance_species %>%
        left_join(tablas$pacientes %>% select(id, sexo, rango_etario),by = "id") %>%
        left_join(tablas$metadata %>% select(id, antecedente_enfermedad, tipo_de_piel),by = "id")
    })
    
    #SERVER PARA ABUNDANCIA INDIVIDUAL
    # Boxplot interactivo
    output$abund_boxplot <- renderPlotly({
      req(input$abund_specie)
      # Filtrar y normalizar con log10(x + 1)
      df <- df_abund_all() %>%
        filter(specie == input$abund_specie) %>%
        mutate(
          log_abund = log10(abundancia_relativa + 1)
        )
      # Definir grupo y títulos
      if (input$abund_group == "none") {
        df       <- df %>% mutate(group = "Todos los Pacientes")
        show_legend <- FALSE
        x_title  <- ""
      } else {
        df       <- df %>% mutate(group = as.character(.data[[input$abund_group]]))
        show_legend <- TRUE
        x_title  <- switch(
          input$abund_group,
          sexo                   = "Sexo",
          rango_etario           = "Rango Etario",
          antecedente_enfermedad = "Enfermedad",
          tipo_de_piel           = "Tipo de Piel"
        )
        #  forzamos el orden cuando agrupamos por rango_etario
        if (input$abund_group == "rango_etario") {
          df <- df %>%
            mutate(group = factor(group,
                                  levels = c("18-35", "35-55", ">55")))
        }
      }
      # Dibujar boxplot usando log_abund
      p <- plot_ly(
        data       = df,
        x          = ~group,
        y          = ~log_abund,
        type       = "box",
        color      = ~group,
        colors     = "Set2",
        showlegend = show_legend,
        hoverinfo  = "text",
        text       = ~paste0(
          "ID: ", id,
          "<br>Raw: ", round(abundancia_relativa, 5),
          "<br>Log10(x+1): ", round(log_abund, 3)
        )
      ) %>% layout(
        title = list(
          text    = paste0(
            "Abundancia Normalizada de «",
            input$abund_specie, "»"
          ),
          x       = 0.05,
          xanchor = "left"
        ),
        xaxis = list(title = x_title),
        yaxis = list(title = "Log10(x + 1)"),
        margin = list(t = 60, b = 100)
      )
      
      # 2.4) Si hay IDs seleccionados, los marcamos
      if (length(input$abund_ids_ind) > 0) {
        sel_pts <- df %>% filter(id %in% input$abund_ids_ind)
        
        # Añadimos los puntos seleccionados
        p <- add_trace(
          p,
          data = sel_pts,
          x    = ~group,
          y    = ~log_abund,
          type = "scatter",
          mode = "markers",
          marker = list(
            symbol = "circle-open",
            size   = 12,
            color  = "black",
            line   = list(width = 2, color = "white")
          ),
          showlegend = FALSE
        )
        
        # Anotación por cada ID
        ann_pts <- lapply(seq_len(nrow(sel_pts)), function(i) {
          list(
            x        = sel_pts$group[i],
            y        = sel_pts$log_abund[i],
            text     = sel_pts$id[i],
            xref     = "x",
            yref     = "y",
            showarrow= FALSE,
            xanchor  = "left",
            yanchor  = "bottom",
            font     = list(size = 15, color = "black"),
            bgcolor  = "rgba(255,255,255,0.7)"
          )
        })
        
        # **Reaplicamos layout para añadir SOLO esas anotaciones**  
        p <- layout(p,annotations = ann_pts)
      }
      
      p
    })
    # Tabla de detalle INDIVIDUAL
    output$abund_table <- renderDT({
      df_abund_all() %>%
        filter(specie == input$abund_specie,
               length(input$abund_ids_ind) == 0 | id %in% input$abund_ids_ind) %>%
        select(
          id, specie,
          abundancia_relativa,
          sexo, rango_etario,
          antecedente_enfermedad,
          tipo_de_piel
        )
    }, extensions = 'Buttons', options = list(
      dom = 'Bfrtip', buttons = c('copy','csv','excel'), scrollX = TRUE
    ))
    
    #Server para ABUNDANCIA GRUPAL
    output$abund_boxplot_multi <- renderPlotly({
      req(input$abund_specie_grupal)
      # 1) Lista de especies seleccionadas y dataframe base
      especies <- input$abund_specie_grupal
      df <- df_abund_all() %>%
        filter(specie %in% especies) %>%
        mutate(
          log_abund = log10(abundancia_relativa + 1),
          grp = if (input$abund_group_grupal == "none") {
            "Todos los Pacientes"
          } else {
            as.character(.data[[input$abund_group_grupal]])
          }
        ) %>%
        { 
          if (input$abund_group_grupal == "rango_etario")
            mutate(., grp = factor(grp, levels = c("18-35","35-55",">55")))
          else
            .
        }
      
      # 2) Paleta de colores: una por especie
      pal <- RColorBrewer::brewer.pal(max(length(especies), 3), "Set2")[seq_along(especies)]
      
      # 3) Rango Y compartido para todos los panels
      max_val <- max(df$log_abund, na.rm = TRUE)
      y_rng   <- c(0, max_val * 1.1)
      
      
      # 4) IDs a resaltar (si los hay)
      sel_df <- NULL
      if (length(input$abund_ids_grp) > 0) {
        sel_df <- df %>% filter(id %in% input$abund_ids_grp)
      }
      
      # 5) Construir un mini‐plot por cada especie
      plot_list <- lapply(seq_along(especies), function(i) {
        sp  <- especies[i]
        dfp <- df %>% filter(specie == sp)
        
        p_i <- plot_ly(
          data        = dfp,
          x           = ~grp,
          y           = ~log_abund,
          type        = "box",
          name        = sp,            # aparece en la leyenda global
          legendgroup = sp,
          marker      = list(color = pal[i]),
          line        = list(color = pal[i]),
          showlegend  = TRUE
        ) %>% layout(
          title = list(
            text    = sp,        # título encima de cada panel
            x       = 0.5,        # centrado horizontal
            xanchor = "center",
            y       = 1.02,       # un 2% por encima del panel
            yanchor = "bottom",
            font    = list(size = 14)
          ),
          xaxis = list(title = "", tickangle = 0),
          yaxis = list(range = y_rng, automargin = TRUE, title = ""),
          margin = list(t = 40, b = 40, l = 20, r = 20)
        )
        
        # 5.1) Si hay IDs para resaltar, los pintamos en negro con su etiqueta
        if (!is.null(sel_df)) {
          sel_sp <- sel_df %>% filter(specie == sp)
          if (nrow(sel_sp) > 0) {
            p_i <- add_trace(
              p_i,
              data        = sel_sp,
              x           = ~grp,
              y           = ~log_abund,
              type        = "scatter",
              mode        = "markers+text",
              text        = ~id,
              textposition= "top center",
              inherit     = FALSE,
              marker      = list(
                symbol = "circle-open",
                size   = 8,
                color  = "black",
                line   = list(width = 2, color = "white")
              ),
              showlegend  = FALSE
            )
          }
        }
        
        p_i
      })
      
      # 6) Combinar todos los panels en un solo row
      sp <- subplot(
        plot_list,
        nrows   = 1,
        shareX  = TRUE,
        shareY  = TRUE,
        titleX  = FALSE,
        titleY  = FALSE,
        margin  = 0.02
      )
      
      # 7) Título dinámico del eje X
      x_title <- if (input$abund_group_grupal == "none") {
        "Todos los Pacientes"
      } else {
        switch(input$abund_group_grupal,
               sexo                   = "Dividido por Sexo",
               rango_etario           = "Dividido por Rango Etario",
               antecedente_enfermedad = "Dividido por Enfermedad",
               tipo_de_piel           = "Dividido por Tipo de Piel"
        )
      }
      
      # 8) Layout final: leyenda vertical, títulos globales y márgenes altos
      sp %>% layout(
        title = list(
          text    = "Comparación de Abundancias por Especie",
          x       = 0.4,
          xanchor = "center"
        ),
        xaxis  = list(title = "", tickangle = 0),
        annotations = list(
          list(x = 0.5, y = -0.15, xref = "paper", yref = "paper", text = x_title, 
            showarrow= FALSE, xanchor  = "center", font = list(size = 14))),
        yaxis  = list(title = "Log10(X + 1)"),
        legend = list(
          title       = list(text = ""),  # sin título extra
          orientation = "v",
          x           = 1.02,
          xanchor     = "left",
          y           = 1,
          yanchor     = "top"
        ),
        margin = list(l = 50, r = 150, t = 50, b = 80)
      )
    })
    
    
    # Tabla de sólo las especies seleccionadas:
    output$abund_table_grupal <- renderDT({
      req(input$abund_specie_grupal)
      df_abund_all() %>%
        filter(
          specie %in% input$abund_specie_grupal,
          length(input$abund_ids_grp) == 0 | id %in% input$abund_ids_grp
        ) %>%
        select(
          id, specie,
          abundancia_relativa,
          sexo, rango_etario,
          antecedente_enfermedad,
          tipo_de_piel
        )
    }, extensions = 'Buttons', options = list(
      dom = 'Bfrtip', buttons = c('copy','csv','excel'), scrollX = TRUE
    ))
    
    
  #Para pestaña de VÍAS METABOLICAS --------------------------------------------
    # Reactivo base: unimos valores, pacientes, metadata y descripción (para clasificación)
    df_pathways_all <- reactive({
      req(tablas$pathways_values, tablas$pathways_description,
          tablas$pacientes, tablas$metadata)
      tablas$pathways_values %>%
        left_join(tablas$pathways_description, by = "pathway") %>%
        left_join(tablas$pacientes %>% select(id, sexo, rango_etario), by = "id") %>%
        left_join(tablas$metadata %>% select(id, antecedente_enfermedad, tipo_de_piel),
                  by = "id")
    })

    ### 1) General ----------------------------------------------------------
    
    # Boxplot general
    output$pathway_plot_general <- renderPlotly({
      req(input$pathway_sel)
      df <- df_pathways_all() %>%
        filter(pathway == input$pathway_sel) %>%
        mutate(log_val = log10(valor_via + 1))
      
      # variable de grupo
      if (input$pathway_group == "none") {
        df <- df %>% mutate(grp = "Todos")
        x_title <- ""
      } else {
        df <- df %>% mutate(grp = as.character(.data[[input$pathway_group]]))
        x_title <- names(
          c("none"                = "",
            "sexo"                = "Sexo",
            "rango_etario"        = "Rango Etario",
            "antecedente_enfermedad" = "Enfermedad",
            "tipo_de_piel"        = "Tipo de Piel")
        )[input$pathway_group]
        # Aquí fijamos niveles para rango_etario
        if (input$pathway_group == "rango_etario") {
          df <- df %>%
            mutate(grp = factor(grp,
                                levels = c("18-35", "35-55", ">55")))
        }
      }
      
      p <- plot_ly(
        data       = df,
        x          = ~grp,
        y          = ~log_val,
        type       = "box",
        color      = ~grp,
        colors     = "Set2",
        showlegend = TRUE
      ) %>% layout(
        title = paste0("Vía «", input$pathway_sel, "»"),
        xaxis = list(title = x_title),
        yaxis = list(title = "log10(x + 1)")
      )
      
      # resaltar IDs
      if (length(input$pathway_ids)) {
        sel <- df %>% filter(id %in% input$pathway_ids)
        p <- add_trace(
                p,
                data      = sel,
                x         = ~grp, 
                y         = ~log_val,
                type      = "scatter",
                mode      = "markers+text",
                text      = ~id,
                textposition = "top center",
                inherit   = FALSE,
                marker    = list(
                    symbol = "circle-open",
                    size   = 10,
                    color  = "black",
                    line   = list(width = 2, color = "black")
                    ),
                showlegend= FALSE
          )
      }
      p
    })
    
    # Tabla general
     output$pathway_table_general <- renderDT({
       req(input$pathway_sel)
       df <- df_pathways_all() %>%
         filter(pathway == input$pathway_sel)
         if (length(input$pathway_ids) > 0) {
           df <- df %>% filter(id %in% input$pathway_ids)
         }
       df %>%
         select(id, pathway, valor_via, sexo, rango_etario,
                                 antecedente_enfermedad, tipo_de_piel)
       }, extensions = 'Buttons',
          options = list(dom = 'Bfrtip', buttons = c('copy','csv','excel'),
                                             scrollX = TRUE))
    
    ### 2) Por Clasificación ------------------------------------------------
     
     output$pathway_plot_cls <- renderPlotly({
       req(input$pathway_class)
       
       # 1) Todas las vías de la clasificación
       vias <- df_pathways_all() %>% 
         filter(clasificacion == input$pathway_class) %>% 
         pull(pathway) %>% unique()
       
       # 2) Preparo el df con log10 + variable de grupo
       df <- df_pathways_all() %>%
         filter(pathway %in% vias) %>%
         mutate(
           log_val = log10(valor_via + 1),
           grp     = if (input$pathway_group_cls == "none")
             "Todos"
           else
             as.character(.data[[input$pathway_group_cls]])
         ) %>%
         { if (input$pathway_group_cls == "rango_etario")
           mutate(., grp = factor(grp, levels = c("18-35","35-55",">55")))
           else
             .
         }
       
       # 3) Paleta de colores por vía
       pal <- RColorBrewer::brewer.pal(length(vias), "Set2")
       
       # 4) Rango Y compartido
       y_rng <- range(df$log_val, na.rm = TRUE)
       
       # 5) Crear lista de mini-plots, uno por vía
       plot_list <- lapply(seq_along(vias), function(i) {
         sp  <- vias[i]
         dfp <- df %>% filter(pathway == sp)
         
         # Boxplot (una caja POR cada valor de grp)
         p_i <- plot_ly(
           data           = dfp,
           x              = ~grp,
           y              = ~log_val,
           type           = "box",
           name           = sp,
           legendgroup    = sp,
           marker         = list(color = pal[i]),
           line           = list(color = pal[i]),
           showlegend     = TRUE
         ) %>% layout(
           title = sp,
           xaxis = list(title = "", tickangle = 45),
           yaxis = list(automargin = TRUE),
           margin = list(t = 30, b = 40, l = 30, r = 10)
         )
         
         # Si hay IDs para resaltar, solo en este panel
         if (length(input$pathway_ids_grp) > 0) {
           sel_i <- dfp %>% filter(id %in% input$pathway_ids_grp)
           p_i <- add_trace(
             p_i,
             data    = sel_i,
             x       = ~grp,
             y       = ~log_val,
             type    = "scatter",
             mode    = "markers+text",
             text    = ~id,
             textposition = "top center",
             inherit     = FALSE,
             marker      = list(
               symbol = "circle-open",
               size   = 8,
               color  = "black",
               line   = list(width = 2, color = "black")
             ),
             showlegend = FALSE
           )
         }
         
         p_i
       })
       
       # 6) Combinar con subplot; shareY = TRUE para misma escala
       sp <- subplot(
         plot_list,
         nrows  = 1,
         shareY = TRUE,
         shareX = TRUE,
         titleX = FALSE,
         titleY = FALSE,
         margin = 0.02
       )
       
       # 7) Leyenda global y ejes únicos
       sp %>% layout(
         legend = list(x = 1.02, y = 1),
         title  = list(
           text    = paste0("Clasificación «", input$pathway_class, "»"),
           x       = 0.4,
           xanchor = "centre"
         ),
         yaxis = list(title = "log10(X + 1)"),
         margin = list(l = 50, r = 150, t = 80, b = 80)
       )
     })
     
     
     # Tabla clasificación
      output$pathway_table_cls <- renderDT({
         req(input$pathway_class)
         df <- df_pathways_all() %>%
           filter(clasificacion == input$pathway_class)
         if (length(input$pathway_ids_grp) > 0) {
           df <- df %>% filter(id %in% input$pathway_ids_grp)
         }
         df %>%
           select(id, pathway, valor_via, sexo, rango_etario,
                                  antecedente_enfermedad, tipo_de_piel)
        }, extensions = 'Buttons',
           options = list(dom = 'Bfrtip', buttons = c('copy','csv','excel'),
                                              scrollX = TRUE))
    
  #Para pestaña de REPORTES-----------------------------------------------------  
      output$report_header_ui <- renderUI({
        req(input$report_patient_id)
        tags$h1(
          # texto normal
          "Informe Composición Microbioma ",
          # sólo la parte del ID en negrita
          tags$strong(paste0("ID ", input$report_patient_id)),
          # fuerza un tamaño aún mayor que H1 por defecto
          style = "margin:0; font-size:4rem; font-weight: normal;"
        )
      })
      
      # 1) Reactivo: datos del paciente
      paciente_sel <- reactive({
        req(input$report_patient_id)
        id <- input$report_patient_id
        list(
          meta   = tablas$metadata   %>% filter(id == !!id),
          qc     = tablas$gc_counts  %>% filter(id == !!id),
          species= tablas$abundance_species %>% filter(id == !!id),
          paths  = tablas$pathways_values   %>% filter(id == !!id)
        )
      })
      
      # 2) Metadata: muestro listas
      output$report_metadata <- renderUI({
        req(input$report_patient_id)
        pd_meta <- paciente_sel()$meta
        pd_pac  <- tablas$pacientes   %>% filter(id == input$report_patient_id)
        
        tagList(
          # ── CARD 1: Datos básicos ──────────────────────────────────────────────
          bs4Card(
            title       = "Datos del Paciente",
            status      = "primary",
            solidHeader = FALSE,
            width = 4,
            style       = "font-size: 1.28em; line-height: 1.3;",
            fluidRow(
              column(
                width = 6,
                tags$dl(
                  tags$dt("Sexo:"),           tags$dd(pd_pac$sexo),
                  tags$dt("Edad:"),           tags$dd(pd_meta$edad),
                  tags$dt("Peso:"),           tags$dd(paste0(pd_meta$peso, " kg")),
                  tags$dt("Altura:"),         tags$dd(paste0(pd_meta$altura, " cm"))
                )
              ),
              column(6, tags$dl(tags$dt("Fecha de Cita:"),  tags$dd(as.character(pd_pac$fecha_cita))), tags$dt("Rango Etario:"),   tags$dd(pd_pac$rango_etario))
            )  # end fluidRow
          ), # end bs4Card 1
          
          # ── CARD 2: Historia Clínica ────────────────────────────────────────────
          bs4Card(
            title       = "Historia Clínica",
            status      = "primary",
            solidHeader = FALSE,
            width = 4,
            fluidRow(
              column(
                width = 12,
                tags$dl(
                  tags$dt("Antecedentes:"),           tags$dd(ifelse(pd_meta$antecedente_enfermedad == 1, "Sí", "No")),
                  tags$dt("¿Cuál enfermedad?"),       tags$dd(if (is.na(pd_meta$cual_enfermedad)) "-" else pd_meta$cual_enfermedad),
                  tags$dt("Bajo Tratamiento:"),       tags$dd(ifelse(pd_meta$tratamiento_medico == 1, "Sí", "No")),
                  tags$dt("¿Cuál tratamiento?"),      tags$dd(if (is.na(pd_meta$cual_tratamiento_medico)) "-" else pd_meta$cual_tratamiento_medico),
                  tags$dt("Frecuencia Tratamiento:"), tags$dd(if (is.na(pd_meta$frecuencia_tratamiento_medico)) "-" else pd_meta$frecuencia_tratamiento_medico)
                )
              )
            )  # end fluidRow
          ), # end bs4Card 2
          
          # ── CARD 3: Cuidados de Piel ─────────────────────────────────────────────
          bs4Card(
            title       = "Cuidados de Piel",
            status      = "primary",
            solidHeader = FALSE,
            width = 4,
            fluidRow(
              column(
                width = 12,
                tags$dl(
                  tags$dt("Tipo de Piel:"),             tags$dd(pd_meta$tipo_de_piel),
                  tags$dt("¿Cuándo limpia cara?"),      tags$dd(pd_meta$cuando_limpia_cara),
                  tags$dt("¿Con qué limpia cara?"),     tags$dd(pd_meta$con_que_limpia_cara),
                  tags$dt("Aplicación protector solar:"),tags$dd(pd_meta$aplicacion_protector_solar),
                  tags$dt("Uso de Maquillaje:"),        tags$dd(pd_meta$cuando_maquillaje)
                )
              )
            )  # end fluidRow
          )  # end bs4Card 3
        )    # end tagList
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
      # 5.1) Reactivo: Top-10 vías del paciente (ya con clase y description)
      patient_top10_pathways <- reactive({
        req(input$report_patient_id)
        df_pathways_all() %>%
          filter(id == input$report_patient_id) %>%
          arrange(desc(valor_via)) %>%
          slice_head(n = 10) %>%
          select(
            Vía           = pathway,
            Clase         = clase,
            Descripción   = description,
            ValorPaciente = valor_via
          )
      })
      
      # 5.2) Render DT con el resultado
      output$report_pathways_compare <- renderDT({
        datatable(
          patient_top10_pathways(),
          rownames = FALSE,
          colnames = c(
            "Vía",
            "Clase",
            "Descripción",
            "Valor"
          ),
          style   = 'bootstrap4',
          class   = 'table-sm table-hover table-borderless compact',
          options = list(
            dom        = 't',         # sólo la tabla
            paging     = FALSE,
            searching  = FALSE,
            info       = FALSE,
            columnDefs = list(
              list(className = 'dt-left',   targets = 0:2),   # texto alineado a la izquierda
              list(className = 'dt-center', targets = 3)      # valor centrado
            )
          )
        ) %>% 
          formatRound(columns = "ValorPaciente", digits = 2) %>% 
          formatStyle(columns = names(patient_top10_pathways()), target = 'cell', padding = '2px 8px') %>%
          formatStyle('Vía', fontWeight = 'bold')
      })
      
      #TABLA DE VIAS ESPECIFICAS POR CLASIFICACION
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
      # output$textoAgeing <- renderUI({HTML(res_recos()$reco_ageing)})
      # output$textoAntiAging <- renderUI({HTML(res_recos()$reco_antiaging)})
      output$textoPathways <- renderUI({HTML(res_recos()$reco_pathways)})
      
      # 11) Download handler (usa un RMarkdown plantilla, o junta todo en un PDF)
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
    
    
    
  # #Para pestaña de ESTADO MUESTRAS----------------------------------------------
  #     # ----------------------------------------------------
  #     # 1) Reactives para la tabla completa
  #     # ----------------------------------------------------
  #     df_original <- reactiveVal(tablas$estado_muestras)
  #     df_estado   <- reactiveVal(tablas$estado_muestras)
  # 
  #     # ----------------------------------------------------
  #     # 2) Para manejar la fila individual que vamos a editar
  #     # ----------------------------------------------------
  #     single_df <- reactiveVal(NULL)
  # 
  #     # ----------------------------------------------------
  #     # 3) Renderizar la TABLA PRINCIPAL (SOLO LECTURA) UNA VEZ
  #     # ----------------------------------------------------
  #     output$tabla_estado <- renderDT({
  #       dat <- df_estado()
  #       # Convertir a entero (0/1)
  #       for (col in c("formulario","extraccion","secuenciada",
  #                     "procesada","incorporada_bbdd","informe_reporte")) {
  #         dat[[col]] <- as.integer(dat[[col]])
  #       }
  #       # Renderer de iconos: “Completado” en verde o fa-times en rojo
  #       js_render_icons <- JS(
  #         "function(data, type, row, meta) {",
  #         "  if(type === 'display') {",
  #         "    return data == 1",
  #         "      ? '<span class=\"text-success\">Completado</span>'",
  #         "      : '<i class=\"fas fa-times fa-lg text-danger\"></i>';",
  #         "  }",
  #         "  return data;",
  #         "}"
  #       )
  #       # Opciones de DataTable: scroll, sin paginación, centrado, ID en negrita
  #       dt_options <- list(
  #         scrollX    = TRUE,
  #         scrollY    = "500px",
  #         paging     = FALSE,
  #         order      = list(list(7, "desc")),
  #         columnDefs = list(
  #           list(targets = 0, className = 'dt-center font-weight-bold'),
  #           list(targets = 1:6, render = js_render_icons, className = 'dt-center'),
  #           list(targets = 7, className = 'dt-center')
  #         )
  #       )
  #       datatable(
  #         dat,
  #         rownames = FALSE,
  #         escape   = FALSE,
  #         colnames = c(
  #           "ID",
  #           "Rellenó Formulario",
  #           "Muestra Extraida",
  #           "Secuenciación",
  #           "Procesada",
  #           "Cargada en BBDD",
  #           "Reporte Enviado",
  #           "Última Modificación"
  #         ),
  #         options = dt_options
  #       )
  #     }, server = FALSE)
  # 
  #     # ----------------------------------------------------
  #     # 4) Al presionar “Editar Paciente”: mostramos el formulario y
  #     #    cargamos el selectInput con los IDs disponibles
  #     # ----------------------------------------------------
  #     observeEvent(input$editar_estado, {
  #       # 4.1) Obtener IDs de df_estado()
  #       ids <- df_estado()$id
  #       if (length(ids) == 0) return()
  # 
  #       # 4.2) Actualizar choices del selectInput “id_to_edit”
  #       updateSelectInput(session, "id_to_edit", choices = ids, selected = ids[1])
  # 
  #       # 4.3) Tomar la primera fila por defecto para inicializar single_df
  #       primera_fila <- df_estado()[ df_estado()$id == ids[1], ]
  #       single_df(primera_fila)
  # 
  #       # 4.4) Mostrar el contenedor con el formulario
  #       shinyjs::show("contenedor_form")
  #     })
  # 
  #     # ----------------------------------------------------
  #     # 5) Cada vez que cambie el ID seleccionado, regeneramos los checkboxes
  #     # ----------------------------------------------------
  #     output$checkboxes_unico <- renderUI({
  #       req(input$id_to_edit)
  #       # Tomar la fila de df_estado() correspondiente al ID
  #       fila <- df_estado()[ df_estado()$id == input$id_to_edit, ]
  # 
  #       # Si no existe la fila (caso borde), salimos
  #       if (nrow(fila) == 0) return(NULL)
  # 
  #       # Valores lógicos actuales (TRUE/FALSE)
  #       val_formu  <- as.logical(fila$formulario)
  #       val_ext    <- as.logical(fila$extraccion)
  #       val_seq    <- as.logical(fila$secuenciada)
  #       val_proc   <- as.logical(fila$procesada)
  #       val_inc    <- as.logical(fila$incorporada_bbdd)
  #       val_infor  <- as.logical(fila$informe_reporte)
  # 
  #       # Creamos los checkboxes con esos valores iniciales
  #       tagList(
  #         checkboxInput("chk_formulario",   "Rellenó Formulario",  value = val_formu),
  #         checkboxInput("chk_extraccion",   "Muestra Extraida",    value = val_ext),
  #         checkboxInput("chk_secuenciada",  "Secuenciación",       value = val_seq),
  #         checkboxInput("chk_procesada",    "Procesada",           value = val_proc),
  #         checkboxInput("chk_incorporada",  "Cargada en BBDD",     value = val_inc),
  #         checkboxInput("chk_informe",      "Reporte Enviado",      value = val_infor)
  #       )
  #     })
  # 
  #     # ----------------------------------------------------
  #     # 6) Cuando presionamos “Guardar Cambio”
  #     #    → Se actualiza solo esa fila en la BD, se recarga df_estado() completo,
  #     #      y se oculta el formulario
  #     # ----------------------------------------------------
  #     observeEvent(input$guardar_unico, {
  #       req(input$id_to_edit)
  #       id_sel <- input$id_to_edit
  # 
  #       # 6.1) Reconectar si la conexión se perdió
  #       if (!DBI::dbIsValid(con)) {
  #         con <<- dbConnect(
  #           RMariaDB::MariaDB(),
  #           dbname   = "nombre_de_tu_bbdd",
  #           host     = "tu_host_mysql",
  #           user     = Sys.getenv("MYSQL_USER"),
  #           password = Sys.getenv("MYSQL_PASS"),
  #           port     = 3306
  #         )
  #         showNotification("Se perdió la conexión. Reconectando...", type = "warning", duration = 4)
  #       }
  # 
  #       # 6.2) Recoger valores de los checkboxes y convertir a 1/0
  #       new_formu  <- ifelse(isTRUE(input$chk_formulario),   1L, 0L)
  #       new_ext    <- ifelse(isTRUE(input$chk_extraccion),   1L, 0L)
  #       new_seq    <- ifelse(isTRUE(input$chk_secuenciada),  1L, 0L)
  #       new_proc   <- ifelse(isTRUE(input$chk_procesada),    1L, 0L)
  #       new_inc    <- ifelse(isTRUE(input$chk_incorporada),  1L, 0L)
  #       new_infor  <- ifelse(isTRUE(input$chk_informe),      1L, 0L)
  # 
  #       # 6.3) Ejecutar el UPDATE solo para ese ID
  #       SQL <- "
  #     UPDATE estado_muestras
  #        SET formulario       = ?,
  #            extraccion       = ?,
  #            secuenciada      = ?,
  #            procesada        = ?,
  #            incorporada_bbdd = ?,
  #            informe_reporte  = ?
  #      WHERE id = ?
  #   "
  #       params_list <- list(
  #         new_formu,
  #         new_ext,
  #         new_seq,
  #         new_proc,
  #         new_inc,
  #         new_infor,
  #         id_sel
  #       )
  # 
  #       tryCatch({
  #         DBI::dbExecute(con, SQL, params = params_list)
  #       }, error = function(e) {
  #         showNotification(
  #           paste0("Error al guardar ID ", id_sel, ": ", e$message),
  #           type = "error", duration = 8
  #         )
  #         return()
  #       })
  # 
  #       # 6.4) Si todo OK, recargamos la tabla completa desde MySQL
  #       nueva_tabla <- dbReadTable(con, "estado_muestras")
  #       df_original(nueva_tabla)
  #       df_estado(nueva_tabla)
  # 
  #       # 6.5) Ocultamos el formulario y limpiamos single_df
  #       single_df(NULL)
  #       shinyjs::hide("contenedor_form")
  # 
  #       showNotification(
  #         paste0("Se actualizó correctamente el ID ", id_sel),
  #         type = "message", duration = 10
  #       )
  #     })
      
    
  #PARA UI DE PACIENTE ---------------------------------------------------------

}


onStop(function() {
  dbDisconnect(con)
})



# Run the application 
shinyApp(ui = ui, server = server)


