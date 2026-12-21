# User Interface 
cat("Loading User Interface from ui.R...\n")
source("global.R")

ui <- 
  fluidPage(
    
  # HOJA DE ESTILOS GLOBAL
  tags$head(
    
    # HOJA DE ESTILOS GLOBAL
    tags$link(
      rel = "stylesheet",
      type = "text/css",
      href = "styles.css"
    ),
    
    
    # MANEJADORES GLOBALES DE LOS MAPAS LEAFLET
    tags$script(
      src = "map-handlers.js"
    )
    
  ),
  
  ### El theme (colores) de la app ###
  theme = shinytheme("sandstone"),
  
  tags$style(HTML("

    #scrollable-plot {
      overflow-y: scroll;
      height: 500px;
    }

    #plot-title {
      font-family: Arial;
      color: black;
      text-align: center;
      font-size: 16px;
      margin-bottom: 1px;
    }

  ")),
  
  tags$script(HTML("

    // --------------------------------------------------------
    // MOSTRAR / OCULTAR TABLA
    // --------------------------------------------------------

    $(document).on('change', '[id^=\"showTable_\"]', function() {

      var $toggle = $(this);

      // Buscar únicamente el tab donde está este switch
      var $tab = $toggle.closest('.tab-pane');

      // Buscar la fila de tabla correspondiente a ese tab
      var $bottomRow = $tab.find('.bottom-row');

      // Mostrar / ocultar tabla
      $bottomRow.toggleClass(
        'show-table',
        $toggle.is(':checked')
      );

    });


    // --------------------------------------------------------
    // VERIFICAR ESTADO INICIAL
    // --------------------------------------------------------

    $(document).ready(function() {

      $('[id^=\"showTable_\"]').each(function() {

        var $toggle = $(this);

        var $tab = $toggle.closest('.tab-pane');

        var $bottomRow = $tab.find('.bottom-row');

        $bottomRow.toggleClass(
          'show-table',
          $toggle.is(':checked')
        );

      });

    });

  ")),
  
  
  
  
  
  #### Encabezado ####
  div(
    tags$div(
      tags$title('Instituto de Estadísticas de Puerto Rico'),
      
      tags$ul(
        
        ### Foto con enlace a la página de IEPR ###
        embedImage("logo_IEPR", "imagenes/iepr_logo.png", "https://www.estadisticas.pr.gov/", "estadisticas.pr.gov"),
        
        ### Título de la App ###
        tags$li(
          style = 'display: inline-block;margin-bottom: 12px;margin-right: 25px;',
          div(
            tags$h3(
              'Estadísticas de Violencia de Género en Puerto Rico',
              style = 'font-family:"Arial Black",sans-serif;'
            )
          )
        ),
        
      style = 'list-style-type: none;
      display: flex;
      flex-wrap: wrap;
      justify-content: space-between;
      background: #8dc143;
      margin: 0px;
      padding-bottom: 10;
      border-radius: 0;'
      )
    ),
    style = "top: 1px;"
  ),
  
  # Titulo de la app
  navbarPage(
    
    title = "Estadísticas de Violencia de Género PR",
    windowTitle = "Estadísticas de Violencia de Género PR",
    
    # elimina el espacio vacío del título
    tags$style(HTML("
      .navbar-brand {
        display: none !important;
      }
    ")),
    # tags$style(HTML(".navbar-brand { display: none; } .navbar { min-height: 0; padding-top: 0; padding-bottom: 0; }")),
    
    
    
    #### TAB DE INDICADORES GENERALES ####
    # tabPanel(
    #   lowercaseTitle("Indicadores"),
    #   icon = icon("chart-line"),
    #   
    #   div(
    #     class = "dashboard-container",
    #     
    #     # =====================================================
    #     # 1. FILTROS GENERALES
    #     # =====================================================
    #     
    #     div(
    #       class = "dashboard-card filters-card",
    #       
    #       h4("Filtros generales"),
    #       
    #       div(
    #         class = "filters-row",
    #         
    #         div(
    #           class = "filter-box",
    #           "FILTRO: AÑO"
    #         ),
    #         
    #         div(
    #           class = "filter-box",
    #           "FILTRO: AGENCIA"
    #         ),
    #         
    #         div(
    #           class = "filter-box",
    #           "FILTRO: TIPO DE INDICADOR"
    #         ),
    #         
    #         div(
    #           class = "filter-box",
    #           "FILTRO: GRUPO DE EDAD"
    #         ),
    #         
    #         div(
    #           class = "filter-box",
    #           "FILTRO: SEXO"
    #         )
    #         
    #       )
    #     ),
    #     
    #     
    #     # =====================================================
    #     # 2. INDICADORES PRINCIPALES (KPI)
    #     # =====================================================
    #     
    #     fluidRow(
    #       
    #       column(
    #         width = 3,
    #         div(
    #           class = "dashboard-card kpi-card",
    #           "MUERTES VIOLENTAS"
    #         )
    #       ),
    #       
    #       column(
    #         width = 3,
    #         div(
    #           class = "dashboard-card kpi-card",
    #           "VÍCTIMAS"
    #         )
    #       ),
    #       
    #       column(
    #         width = 3,
    #         div(
    #           class = "dashboard-card kpi-card",
    #           "ÓRDENES DE PROTECCIÓN"
    #         )
    #       ),
    #       
    #       column(
    #         width = 3,
    #         div(
    #           class = "dashboard-card kpi-card",
    #           "SAK's"
    #         )
    #       )
    #       
    #     ),
    #     
    #     
    #     # =====================================================
    #     # 3. EVOLUCIÓN HISTÓRICA
    #     # =====================================================
    #     
    #     fluidRow(
    #       
    #       # MUERTES VIOLENTAS
    #       column(
    #         width = 6,
    #         
    #         div(
    #           class = "dashboard-card plot-card",
    #           
    #           h4("Muertes violentas por año"),
    #           
    #           "ESPACIO PARA GRÁFICA DE MUERTES VIOLENTAS"
    #         )
    #       ),
    #       
    #       # VÍCTIMAS
    #       column(
    #         width = 6,
    #         
    #         div(
    #           class = "dashboard-card plot-card",
    #           
    #           h4("Víctimas por año"),
    #           
    #           "ESPACIO PARA GRÁFICA DE VÍCTIMAS"
    #         )
    #       )
    #       
    #     ),
    #     
    #     
    #     # =====================================================
    #     # 4. DISTRIBUCIÓN DEMOGRÁFICA
    #     # =====================================================
    #     
    #     fluidRow(
    #       
    #       # DISTRIBUCIÓN POR SEXO
    #       column(
    #         width = 4,
    #         
    #         div(
    #           class = "dashboard-card plot-card",
    #           
    #           h4("Distribución por sexo"),
    #           
    #           "ESPACIO PARA GRÁFICA DE DISTRIBUCIÓN POR SEXO"
    #         )
    #       ),
    #       
    #       # DISTRIBUCIÓN POR EDAD
    #       column(
    #         width = 4,
    #         
    #         div(
    #           class = "dashboard-card plot-card",
    #           
    #           h4("Distribución por edad"),
    #           
    #           "ESPACIO PARA GRÁFICA DE DISTRIBUCIÓN POR EDAD"
    #         )
    #       ),
    #       
    #       # VIOLENCIA DOMÉSTICA
    #       column(
    #         width = 4,
    #         
    #         div(
    #           class = "dashboard-card plot-card",
    #           
    #           h4("Violencia doméstica"),
    #           
    #           "ESPACIO PARA GRÁFICA DE VIOLENCIA DOMÉSTICA"
    #         )
    #       )
    #       
    #     ),
    #     
    #     
    #     # =====================================================
    #     # 5. DISTRIBUCIÓN GEOGRÁFICA
    #     # =====================================================
    #     
    #     fluidRow(
    #       
    #       column(
    #         width = 12,
    #         
    #         div(
    #           class = "dashboard-card maps-card",
    #           
    #           h4("Distribución geográfica de los indicadores"),
    #           
    #           "ESPACIO PARA MAPA DE PUERTO RICO"
    #           
    #         )
    #       )
    #       
    #     ),
    #     
    #     
    #     # =====================================================
    #     # 6. COMPARACIÓN ENTRE AGENCIAS
    #     # =====================================================
    #     
    #     fluidRow(
    #       
    #       column(
    #         width = 6,
    #         
    #         div(
    #           class = "dashboard-card plot-card",
    #           
    #           h4("Comparación de indicadores por agencia"),
    #           
    #           "ESPACIO PARA GRÁFICA COMPARATIVA ENTRE AGENCIAS"
    #           
    #         )
    #       ),
    #       
    #       column(
    #         width = 6,
    #         
    #         div(
    #           class = "dashboard-card plot-card",
    #           
    #           h4("Distribución de indicadores por agencia"),
    #           
    #           "ESPACIO PARA GRÁFICA DE DISTRIBUCIÓN POR AGENCIA"
    #           
    #         )
    #       )
    #       
    #     ),
    #     
    #     
    #     # =====================================================
    #     # 7. DATOS DETALLADOS POR AGENCIA
    #     # =====================================================
    #     
    #     div(
    #       class = "dashboard-card",
    #       
    #       h4("Datos detallados por agencia"),
    #       
    #       div(
    #         class = "filters-row",
    #         
    #         "ESPACIO PARA SELECTOR DE AGENCIA"
    #       ),
    #       
    #       br(),
    #       
    #       "ESPACIO PARA TABLA DE DATOS DETALLADOS"
    #       
    #     ),
    #     
    #     
    #     # =====================================================
    #     # 8. INFORMACIÓN Y FUENTES
    #     # =====================================================
    #     
    #     fluidRow(
    #       
    #       column(
    #         width = 6,
    #         
    #         div(
    #           class = "info-card",
    #           
    #           h4("Información importante"),
    #           
    #           "ESPACIO PARA NOTAS METODOLÓGICAS"
    #         )
    #       ),
    #       
    #       column(
    #         width = 6,
    #         
    #         div(
    #           class = "source-card",
    #           
    #           h4("Fuentes de los datos"),
    #           
    #           "ESPACIO PARA FUENTES DE LAS AGENCIAS"
    #         )
    #       )
    #       
    #     )
    #     
    #   )
    # ),
    # 
    
    
    
    #### Tab del Sistema de Notificación de Muertes Violentas ####
    tabPanel(
      lowercaseTitle("Sistema de Notificación de Muertes Violentas"),
      icon = icon("exclamation-triangle"),
      tabsetPanel(
        
        #### tab con datos de Homicidios por grupo de Edad ####
        tabPanel(
          lowercaseTitle("Homicidios de mujeres por edad"),
          # CONTENEDOR GENERAL
          div(
            class = "dashboard-container",
            # GRÁFICA
            div(
              class = "dashboard-card plot-card",
    
              div(
                id = "plot-title",
                uiOutput("plot_title_homiEdad")
              ),
    
              plotlyOutput(
                "barPlot_snmv",
                height = "500px"
              )
            ),
            # FILTROS
            div(
              class = "dashboard-card filters-card",
    
              div(
                class = "filters-row",
                # GRUPO DE EDAD
                div(
                  class = "filter-box",
    
                  createPickerFilter(
                    label = HTML("Seleccione<br>Grupo(s) de Edad:"),
                    choices = homiEdad$Edad,
                    selected = homiEdad$Edad,
                    id = "snmv_homiEdad_edad"
                  )
                ),
                # AÑO
                div(
                  class = "filter-box",
    
                  createPickerFilter(
                    label = "Seleccione Año(s):",
                    choices = homiEdad$Año,
                    selected = NULL,
                    id = "snmv_homiEdad_año"
                  )
                ),
                # MOSTRAR DATOS
                div(
                  class = "filter-switch",
    
                  showDataToggle(
                    inputId = "showTable_snmv"
                  )
                )
    
              )
            ),
            # TABLA + INFORMACIÓN
            div(
              class = "bottom-row",
              # TABLA
              uiOutput(
                "dataTableUI_snmv"
              ),
              # INFORMACIÓN
              div(
                class = "info-column",
                # NOTA IMPORTANTE
                div(
                  class = "info-card",
    
                  h4(
                    class = "info-card-title",
                    actualizacion_snmv1
                  ),
    
                  p(
                    "Los datos representados en esta gráfica corresponden a los
                homicidios de mujeres por grupo de edad desde el año natural
                2017 al 2026. Los datos del año 2026 son preliminares hasta 
                    el mes de octubre."
                  )
                ),
                # FUENTE
                div(
                  class = "source-card",
    
                  h4(
                    class = "source-card-title",
                    "Fuente de los datos"
                  ),
    
                  p(
                    tags$a(
                      href = "https://stacks.cdc.gov/view/cdc/149761",
                      target = "_blank",
                      rel = "noopener noreferrer",
                      "Sistema Nacional de Notificación de Muertes Violentas, ",
                      class = "source-link"
                    ),
    
                    tags$a(
                      href = "https://estadisticas.pr/",
                      target = "_blank",
                      rel = "noopener noreferrer",
                      "Instituto de Estadísticas de Puerto Rico",
                      class = "source-link"
                    )
                  )
                )
    
              )
            )
    
          )
        ),

 

        #### tab con datos de Incidentes segun el año ####
        tabPanel(
          lowercaseTitle("Tipos de incidentes violentos"),
          
          # CONTENEDOR GENERAL
          div(
            class = "dashboard-container",
            
            # GRÁFICA
            div(
              class = "dashboard-card plot-card",
              
              div(
                id = "plot-title",
                uiOutput("plot_title_inci")
              ),
              
              plotlyOutput(
                "barPlot_snmv_inci",
                height = "500px"
              )
            ),
            
            # FILTROS
            div(
              class = "dashboard-card filters-card",
              
              div(
                class = "filters-row",
                
                # TIPO DE INCIDENTE
                div(
                  class = "filter-box",
                  
                  createPickerFilter(
                    label = HTML("Seleccione<br>Tipo(s) de Incidente:"),
                    choices = inci$Incidente,
                    selected = inci$Incidente[3],
                    id = "snmv_inci_tipo"
                  )
                ),
                
                # AÑO
                div(
                  class = "filter-box",
                  
                  createPickerFilter(
                    label = "Seleccione Año(s):",
                    choices = inci$Año,
                    selected = NULL,
                    id = "snmv_inci_año"
                  )
                ),
                
                # MOSTRAR DATOS
                div(
                  class = "filter-switch",
                  
                  showDataToggle("showTable_snmv_inci")
                )
              )
            ),
            
            # TABLA + INFORMACIÓN
            div(
              class = "bottom-row",
              
              # TABLA
              uiOutput(
                "dataTableUI_snmv_inci"
              ),
              
              # INFORMACIÓN
              div(
                class = "info-column",
                
                # NOTA IMPORTANTE
                div(
                  class = "info-card",
                  
                  h4(
                    class = "info-card-title",
                    actualizacion_snmv2
                  ),
                  
                  p(
                    "Los datos representados en esta gráfica corresponden al
                número de incidentes violentos, según su tipo, desde el año
                natural 2017 al 2026. Los datos del año 2026 son preliminares
                    el mes de septiembre."
                  )
                ),
                
                # FUENTE
                div(
                  class = "source-card",
                  
                  h4(
                    class = "source-card-title",
                    "Fuente de los datos"
                  ),
                  
                  p(
                    tags$a(
                      href = "https://stacks.cdc.gov/view/cdc/149761",
                      target = "_blank",
                      rel = "noopener noreferrer",
                      "Sistema Nacional de Notificación de Muertes Violentas",
                      class = "source-link"
                    ),
                    
                    tags$a(
                      href = "https://estadisticas.pr/",
                      target = "_blank",
                      rel = "noopener noreferrer",
                      "Instituto de Estadísticas de Puerto Rico",
                      class = "source-link"
                    )
                  )
                )
              )
            )
          )
        ),
        
        #### tab de Publicaciones del SNMV ####
        # tabPanel(
        #   lowercaseTitle("Publicaciones"),
        #   br(), br(),
        #   
        #   sidebarLayout(
        #     sidebarPanel(
        #       style = "display: flex; flex-direction: column; align-items: center;",
        #       
        #       # Radio buttons
        #       div(
        #         style = "width: 100%; margin-bottom: 20px;",
        #         h4("Seleccione el tipo de contenido:"),
        #         radioButtons(
        #           inputId = "snmv_view_option",
        #           label = NULL,
        #           choices = c("Publicaciones", "Dashboard de la Agencia"),
        #           selected = "Publicaciones",
        #           inline = FALSE
        #         )
        #       )
        #     ),
        #     
        #     mainPanel(
        #       style = "height: 100%; padding-bottom: 10px;",
        #       uiOutput("snmv_view_content")
        #     )
        #   )
        # ),
     
        #### tab de Definiciones y Metadatos ####
        tabPanel(
          lowercaseTitle("Definiciones y Metadatos"),
          br(),
          tags$ul(style = "list-style-type: none; text-align: center;",
                  sectionTitle("Sistema de Notificación de Muertes Violentas", "24px")),
          fluidRow(
            column(12, DTOutput("dataTable_Def_snmv"))
          )
        )
      )
    ),

    

    
    
    #### Tab del Departamento de la Familia ####
    tabPanel(
      lowercaseTitle("Departamento de la Familia"),
      icon = icon("users"),
      tabsetPanel(
        #### tab con datos de menores víctimas de maltrato (dfMalt)  ####
        
        tabPanel(
          lowercaseTitle("Maltrato de menores por sexo"),
          
          div(
            class = "dashboard-container",
            
            # GRÁFICA
            div(
              class = "dashboard-card plot-card",
              
              div(
                id = "plot-title",
                uiOutput("plot_title_dfMalt")
              ),
              
              # Contenedor con scroll vertical independiente
              div(
                # id = "scrollable-plot",
                # style = paste(
                #   "height: calc(100vh - 350px);",
                #   "min-height: 350px;",
                #   "overflow-y: auto;",
                #   "overflow-x: hidden;",
                #   "width: 100%;"
                # ),
                
                plotlyOutput(
                  "barPlot_fam",
                  height = "500px",
                  width = "100%"
                )
              )
            ),
            
            # FILTROS
            div(
              class = "dashboard-card filters-card",
              
              div(
                class = "filters-row",
                
                # TIPO DE MALTRATO
                div(
                  class = "filter-box",
                  
                  createPickerFilter(
                    label = HTML("Seleccione<br>Tipo(s) de Maltrato:"),
                    choices = dfMalt$Maltrato,
                    selected = dfMalt$Maltrato[1],
                    id = "fam_dfMalt_tipo"
                  )
                ),
                
                # SEXO DE LAS VÍCTIMAS
                div(
                  class = "filter-box",
                  
                  createPickerFilter(
                    label = HTML("Seleccione<br>Sexo de las Víctimas:"),
                    choices = dfMalt$Sexo,
                    selected = dfMalt$Sexo[3],
                    id = "fam_dfMalt_sexo"
                  )
                ),
                
                # AÑO
                div(
                  class = "filter-box",
                  
                  createPickerFilter(
                    label = "Seleccione Año(s):",
                    choices = dfMalt$Año,
                    selected = NULL,
                    id = "fam_dfMalt_año"
                  )
                ),
                
                # MOSTRAR DATOS
                div(
                  class = "filter-switch",
                  
                  showDataToggle("showTable_fam")
                )
              )
            ),
            
            # TABLA + INFORMACIÓN
            div(
              class = "bottom-row",
              
              # TABLA
              uiOutput("dataTableUI_fam"),
              
              # INFORMACIÓN
              div(
                class = "info-column",
                
                # NOTA IMPORTANTE
                div(
                  class = "info-card",
                  
                  h4(
                    class = "info-card-title",
                    actualizacion_familia
                  ),
                  
                  p(
                    "Los números podrían representar conteos duplicados de
                    las victimas de maltrato menores de edad .
                    Esto es, debido a que el menor se cuenta cada vez que él o ella son
                    parte de uno o múltiples referidos. Este conteo es conocido por el 
                    Departamento de la Familia como el pareo de menores-reportado. 
                    Estos datos están en proceso de revisión por el Instituto de 
                    Estadísticas de Puerto Rico."
                  )
                ),
                
                # FUENTE
                div(
                  class = "source-card",
                  
                  h4(
                    class = "source-card-title",
                    "Fuente de los datos"
                  ),
                  
                  p(
                    tags$a(
                      href = "https://www.familia.pr.gov/",
                      target = "_blank",
                      rel = "noopener noreferrer",
                      "Departamento de la Familia",
                      class = "source-link"
                    )
                  )
                )
              )
            )
          )
        ),
        
        
        #### tab de Publicaciones del Departamento de la Familia ####
        # tabPanel(
        #   lowercaseTitle("Publicaciones"),
        #   br(), br(),
        #   
        #   sidebarLayout(
        #     sidebarPanel(
        #       style = "display: flex; flex-direction: column; align-items: center;",
        #       
        #       # Radio buttons
        #       div(
        #         style = "width: 100%; margin-bottom: 20px;",
        #         h4("Seleccione el tipo de contenido:"),
        #         radioButtons(
        #           inputId = "fam_view_option",
        #           label = NULL,
        #           choices = c("Publicaciones", "Dashboard de la Agencia"),
        #           selected = "Publicaciones",
        #           inline = FALSE
        #         )
        #       )
        #     ),
        #     
        #     mainPanel(
        #       style = "height: 100%; padding-bottom: 10px;",
        #       uiOutput("fam_view_content")
        #     )
        #   )
        # ),
        #### tab de Definiciones y Metadatos ####
        tabPanel(
          lowercaseTitle("Definiciones y Metadatos"),
          br(),
          tags$ul(style = "list-style-type: none; text-align: center;",
                  sectionTitle("Departamento de la Familia", "24px")),
          fluidRow(
            column(12, DTOutput("dataTable_Def_fam"))
          )
        )
      )
    ),
    
    
    
    
    #### Tab del Departamento de Justicia ####
    tabPanel(
      lowercaseTitle("Departamento de Justicia"),
      icon = icon("balance-scale"),
      tabsetPanel(
        #### tab con datos de delitos de violencia doméstica (dfDeli) ####
        tabPanel(
          lowercaseTitle("Delitos Ley 54 por Distrito"),
          
          div(
            class = "dashboard-container",
            
            div(
              class = "dashboard-card plot-card",
              
              div(
                id = "plot-title",
                uiOutput("plot_title_dfDeli")
              ),
              
              # Contenedor con scroll vertical independiente
              div(
                id = "scrollable-plot",
                style = paste(
                  "height: calc(100vh - 350px);",
                  "min-height: 350px;",
                  "overflow-y: auto;",
                  "overflow-x: hidden;",
                  "width: 100%;"
                ),
                
                plotlyOutput(
                  "barPlot_just",
                  height = "auto",
                  width = "100%"
                )
              )
            ),
            
            # FILTROS
            div(
              class = "dashboard-card filters-card",
              
              div(
                class = "filters-row",
                
                # Filtro por artículo o delito de Ley 54
                div(
                  class = "filter-box",
                  
                  createPickerFilter(
                    label = HTML("Seleccione<br>Artículo(s) de Ley 54:"),
                    choices = dfDeli$Delito,
                    selected = dfDeli$Delito,
                    id = "just_dfDeli_delito"
                  )
                ),
                
                # Filtro por distrito fiscal
                div(
                  class = "filter-box",
                  
                  createPickerFilter_region(
                    label = HTML("Seleccione<br>Distrito Fiscal:"),
                    choices = dfDeli$Distrito,
                    selected = NULL,
                    id = "just_dfDeli_distrito"
                  )
                ),
                
                # Filtro por año
                div(
                  class = "filter-box",
                  
                  createPickerFilter(
                    label = "Seleccione Año(s):",
                    choices = dfDeli$Año,
                    selected = dfDeli$Año,
                    id = "just_dfDeli_año"
                  )
                ),
                
                # Mostrar u ocultar tabla
                div(
                  class = "filter-switch",
                  
                  showDataToggle("showTable_just")
                )
              )
            ),
            
            # TABLA DE DATOS Y NOTAS INFORMATIVAS
            
            div(
              class = "bottom-row",
              
              # Tabla de datos
              uiOutput("dataTableUI_just"),
              
              # Columna de información
              div(
                class = "info-column",
                
                # Nota de actualización y explicación
                div(
                  class = "info-card",
                  
                  h4(
                    class = "info-card-title",
                    actualizacion_justicia1
                  ),
                  
                  uiOutput("texto_Deli")
                ),
                
                # Fuente de los datos
                div(
                  class = "source-card",
                  
                  h4(
                    class = "source-card-title",
                    "Fuente de los datos"
                  ),
                  
                  p(
                    tags$a(
                      href = "https://www.justicia.pr.gov/",
                      target = "_blank",
                      rel = "noopener noreferrer",
                      "Departamento de Justicia",
                      class = "source-link"
                    )
                  )
                )
              )
            )
          )
        ),
        
        #### tab con datos del mapa delitos de violencia doméstica (mapaDeli) ####
        tabPanel(
          lowercaseTitle("Mapas de delitos Ley 54 por Distrito"),
          
          div(
            class = "dashboard-container",
            
            # MAPA
            div(
              class = "maps-card",
              
              div(
                class = "plot-title",
                uiOutput("plot_title_mapaDeli")
              ),
              
              div(
                class = "map-section",
                
                leafletOutput(
                  "map_just_mapaDeli",
                  height = "450px",
                  width = "100%"
                )
              )
            ),
            
            # FILTROS
            div(
              class = "dashboard-card filters-card",
              
              div(
                class = "filters-row",
                
                div(
                  class = "filter-box",
                  
                  selectInput(
                    "select_just_mapaDeli_delito",
                    "Seleccione Artículo de la Ley 54:",
                    choices = levels(mapaDeli$Delito),
                    selected = 2
                  )
                ),
                
                div(
                  class = "filter-box",
                  
                  selectInput(
                    "select_just_mapaDeli_año",
                    "Seleccione Año:",
                    choices = levels(mapaDeli$Año),
                    selected = "2026"
                  )
                )
              )
            ),
            
            # INFORMACIÓN
            div(
              class = "bottom-row",
              
              div(
                class = "info-column",
                
                # NOTA IMPORTANTE
                div(
                  class = "info-card",
                  
                  h4(
                    class = "info-card-title",
                    actualizacion_justicia2
                  ),
                  
                  p(
                    "Los datos representados en este mapa corresponden al
            número de casos radicados por distrito fiscal y Artículo
            de la Ley 54 desde el año natural 2020 al 2026. Los
            datos para el año 2026 son preliminares."
                  )
                ),
                
                # FUENTE
                div(
                  class = "source-card",
                  
                  h4(
                    class = "source-card-title",
                    "Fuente de los datos"
                  ),
                  
                  p(
                    tags$a(
                      href = "https://www.justicia.pr.gov/",
                      target = "_blank",
                      rel = "noopener noreferrer",
                      "Departamento de Justicia",
                      class = "source-link"
                    )
                  )
                )
              )
            )
          )
        ),
        
        #### tab de Publicaciones del Departamento de Justicia ####
        # tabPanel(
        #   lowercaseTitle("Publicaciones"),
        #   br(), br(),
        #   
        #   sidebarLayout(
        #     sidebarPanel(
        #       style = "display: flex; flex-direction: column; align-items: center;",
        #       
        #       # Radio buttons
        #       div(
        #         style = "width: 100%; margin-bottom: 20px;",
        #         h4("Seleccione el tipo de contenido:"),
        #         radioButtons(
        #           inputId = "just_view_option",
        #           label = NULL,
        #           choices = c("Publicaciones", "Dashboard de la Agencia"),
        #           selected = "Publicaciones",
        #           inline = FALSE
        #         )
        #       )
        #     ),
        #     
        #     mainPanel(
        #       style = "height: 100%; padding-bottom: 10px;",
        #       uiOutput("just_view_content")
        #     )
        #   )
        # ),
        #### tab de Definiciones y Metadatos ####
        tabPanel(
          lowercaseTitle("Definiciones y Metadatos"),
          br(),
          tags$ul(style = "list-style-type: none; text-align: center;",
                  sectionTitle("Artículos de la Ley 54", "24px")),
          fluidRow(
            column(12, DTOutput("dataTable_Def_just"))
          ),
          
          tags$div(
            style = "display: flex; justify-content: center; align-items: center; text-align: center;",
            tags$ul(
              style = "list-style-type: none; padding: 0; margin: 0;",
              sectionTitle("Fiscalías de Puerto Rico", "24px"),
              br(),
              embedImage(
                "Fiscalias_PR", 
                "imagenes/Fiscalias_PR.png", 
                "https://www.justicia.pr.gov/secretarias-y-oficinas/oficina-del-jefe-de-los-fiscales/listado-de-fiscalias/",
                "https://www.justicia.pr.gov/", 
                size = "250",
                padding_bottom = "20px"
              )
            )
          )
          # ,
          # # Sección principal con los gráficos
          # mainPanel(
          #   plotlyOutput("map_just_mapaFisc"),
          # )
        ),
      )
    ),
    
    
    
    
    
    #### Tab de la Administración de Vivienda Pública ####
    tabPanel(
      lowercaseTitle("Administración de Vivienda Pública"),
      icon = icon("house"),
      tabsetPanel(
        
        #### tab con datos de Adminsitración de Vivienda Públicas(dfAvp_region_soli) ####
        tabPanel(
          lowercaseTitle("Viviendas públicas solicitadas"),
          
          # CONTENEDOR GENERAL
          div(
            class = "dashboard-container",
            
            # GRÁFICA
            div(
              class = "dashboard-card plot-card",
              
              div(
                id = "plot-title",
                uiOutput("plot_title_dfAvp_soli")
              ),
              
              # CONTENEDOR CON SCROLL VERTICAL INDEPENDIENTE
              div(
                id = "scrollable-plot",
                style = paste(
                  "height: calc(100vh - 350px);",
                  "min-height: 350px;",
                  "overflow-y: auto;",
                  "overflow-x: hidden;",
                  "width: 100%;"
                ),
                
                plotlyOutput(
                  "barPlot_avp_dfAvp_soli",
                  height = "auto",
                  width = "100%"
                )
              )
            ),
            
            # FILTROS
            div(
              class = "dashboard-card filters-card",
              
              div(
                class = "filters-row",
                
                # REGIÓN DE VIVIENDA
                div(
                  class = "filter-box",
                  
                  createPickerFilter_region(
                    label = HTML("Seleccione<br>Región de Vivienda:"),
                    choices = dfAvp_region_soli$Región,
                    selected = NULL,
                    id = "avp_dfAvp_soli_región"
                  )
                ),
                
                # AÑO
                div(
                  class = "filter-box",
                  
                  createPickerFilter(
                    label = "Seleccione Año(s):",
                    choices = dfAvp_region_soli$Año,
                    selected = dfAvp_region_soli$Año,
                    id = "avp_dfAvp_soli_año"
                  )
                ),
                
                # MOSTRAR DATOS
                div(
                  class = "filter-switch",
                  
                  showDataToggle(
                    "showTable_avp_dfAvp_soli"
                  )
                )
              )
            ),
            
            # TABLA DE DATOS Y NOTAS INFORMATIVAS
            div(
              class = "bottom-row",
              
              # TABLA DE DATOS
              uiOutput(
                "dataTableUI_avp_dfAvp_soli"
              ),
              
              # COLUMNA DE INFORMACIÓN
              div(
                class = "info-column",
                
                # NOTA DE ACTUALIZACIÓN Y EXPLICACIÓN
                div(
                  class = "info-card",
                  
                  h4(
                    class = "info-card-title",
                    actualizacion_avp1
                  ),
                  
                  uiOutput("texto_dfAvp_region_soli")
                ),
                
                # FUENTE DE LOS DATOS
                div(
                  class = "source-card",
                  
                  h4(
                    class = "source-card-title",
                    "Fuente de los datos"
                  ),
                  
                  p(
                    tags$a(
                      href = "https://www.avp.pr.gov/",
                      target = "_blank",
                      rel = "noopener noreferrer",
                      "Administración de Vivienda Pública",
                      class = "source-link"
                    )
                  )
                )
              )
            )
          )
        ),
        
        
        #### tab con datos de Adminsitración de Vivienda Públicas(dfAvp_region_asig) ####
        tabPanel(
          lowercaseTitle("Viviendas públicas asignadas"),
          
          # CONTENEDOR GENERAL
          div(
            class = "dashboard-container",
            
            # GRÁFICA
            div(
              class = "dashboard-card plot-card",
              
              div(
                id = "plot-title",
                uiOutput("plot_title_dfAvp_asig")
              ),
              
              # CONTENEDOR CON SCROLL VERTICAL INDEPENDIENTE
              div(
                id = "scrollable-plot",
                style = paste(
                  "height: calc(100vh - 350px);",
                  "min-height: 350px;",
                  "overflow-y: auto;",
                  "overflow-x: hidden;",
                  "width: 100%;"
                ),
                
                plotlyOutput(
                  "barPlot_avp_dfAvp_asig",
                  height = "auto",
                  width = "100%"
                )
              )
            ),
            
            # FILTROS
            div(
              class = "dashboard-card filters-card",
              
              div(
                class = "filters-row",
                
                # REGIÓN DE VIVIENDA
                div(
                  class = "filter-box",
                  
                  createPickerFilter_region(
                    label = HTML("Seleccione<br>Región de Vivienda:"),
                    choices = dfAvp_region_asig$Región,
                    selected = NULL,
                    id = "avp_dfAvp_asig_región"
                  )
                ),
                
                # AÑO
                div(
                  class = "filter-box",
                  
                  createPickerFilter(
                    label = "Seleccione Año(s):",
                    choices = dfAvp_region_asig$Año,
                    selected = dfAvp_region_asig$Año,
                    id = "avp_dfAvp_asig_año"
                  )
                ),
                
                # MOSTRAR DATOS
                div(
                  class = "filter-switch",
                  
                  showDataToggle(
                    "showTable_avp_dfAvp_asig"
                  )
                )
              )
            ),
            
            # TABLA DE DATOS Y NOTAS INFORMATIVAS
            div(
              class = "bottom-row",
              
              # TABLA DE DATOS
              uiOutput(
                "dataTableUI_avp_dfAvp_asig"
              ),
              
              # COLUMNA DE INFORMACIÓN
              div(
                class = "info-column",
                
                # NOTA DE ACTUALIZACIÓN Y EXPLICACIÓN
                div(
                  class = "info-card",
                  
                  h4(
                    class = "info-card-title",
                    actualizacion_avp2
                  ),
                  
                  uiOutput("texto_dfAvp_region_asig")
                ),
                
                # FUENTE DE LOS DATOS
                div(
                  class = "source-card",
                  
                  h4(
                    class = "source-card-title",
                    "Fuente de los datos"
                  ),
                  
                  p(
                    tags$a(
                      href = "https://www.avp.pr.gov/",
                      target = "_blank",
                      rel = "noopener noreferrer",
                      "Administración de Vivienda Pública",
                      class = "source-link"
                    )
                  )
                )
              )
            )
          )
        ),
        
        
        
        #### tab para el mapa de Adminsitración de Vivienda Públicas (mapaAvp) ####
        tabPanel(
          lowercaseTitle("Mapas de viviendas públicas solicitadas y asignadas"),
          
          div(
            class = "dashboard-container",
            
            # MAPAS
            div(
              class = "maps-card",
              
              div(
                class = "plot-title",
                uiOutput("plot_title_mapaAvp")
              ),
              
              div(
                class = "map-section",
                
                div(
                  class = "map-title",
                  "Viviendas solicitadas"
                ),
                
                leafletOutput(
                  "map_avp_mapaAvp_solicitadas",
                  height = "350px",
                  width = "100%"
                )
              ),
              
              div(
                class = "map-section",
                
                div(
                  class = "map-title",
                  "Viviendas asignadas"
                ),
                
                leafletOutput(
                  "map_avp_mapaAvp_asignadas",
                  height = "350px",
                  width = "100%"
                )
              )
            ),
            
            # FILTROS
            div(
              class = "dashboard-card filters-card",
              
              div(
                class = "filters-row",
                
                # div(
                #   class = "filter-box",
                #   
                #   selectInput(
                #     "select_avp_mapaAvp_visualizacion",
                #     "Seleccione Visualización:",
                #     choices = c(
                #       "Región",
                #       "Municipios"
                #     ),
                #     selected = "Región"
                #   )
                # ),
                
                div(
                  class = "filter-box",
                  
                  selectInput(
                    "select_avp_mapaAvp_año",
                    "Seleccione Año:",
                    choices = levels(mapaAvp$Año),
                    selected = "2026"
                  )
                ),
                
                div(
                  class = "filter-switch",
                  
                  showDataToggle(
                    inputId = "showTable_avp_mapaAvp"
                  )
                )
                
              )
            ),
            # TABLA + INFORMACIÓN
            div(
              class = "bottom-row",
              
              uiOutput(
                "dataTableUI_avp_mapaAvp"
              ),
              
              div(
                class = "info-column",
                
                # NOTA IMPORTANTE
                div(
                  class = "info-card",
                  
                  h4(
                    class = "info-card-title",
                    actualizacion_avp3
                  ),
                  
                  p(
                    "Los datos representados en este mapa corresponden al
            total de viviendas públicas solicitadas y asignadas por
            violencia doméstica por región de la Administración de
            Vivienda Pública desde el año natural 2017 al 2026."
                  )
                ),
                
                # FUENTE
                div(
                  class = "source-card",
                  
                  h4(
                    class = "source-card-title",
                    "Fuente de los datos"
                  ),
                  
                  p(
                    tags$a(
                      href = "https://www.avp.pr.gov/",
                      target = "_blank",
                      rel = "noopener noreferrer",
                      "Administración de Vivienda Pública",
                      class = "source-link"
                    )
                  )
                )
                
              )
            )
            
          )
        ),
 
        
        #### tab de Publicaciones del AVP ####
        # tabPanel(
        #   lowercaseTitle("Publicaciones"),
        #   br(), br(),
        #   
        #   sidebarLayout(
        #     sidebarPanel(
        #       style = "display: flex; flex-direction: column; align-items: center;",
        #       
        #       # Radio buttons
        #       div(
        #         style = "width: 100%; margin-bottom: 20px;",
        #         h4("Seleccione el tipo de contenido:"),
        #         radioButtons(
        #           inputId = "avp_view_option",
        #           label = NULL,
        #           choices = c("Publicaciones", "Dashboard de la Agencia"),
        #           selected = "Publicaciones",
        #           inline = FALSE
        #         )
        #       )
        #     ),
        #     
        #     mainPanel(
        #       style = "height: 100%; padding-bottom: 10px;",
        #       uiOutput("avp_view_content")
        #     )
        #   )
        # ),
        #### tab para el Definiciones y Metadatos ####
        tabPanel(
          lowercaseTitle("Definiciones y Metadatos"),
          
          # Título del Tab 
          tags$ul(style = "list-style-type: none; text-align: center; padding: 5px; padding-top: 15px;",
                  sectionTitle("Regiones de la Adminsitración de Vivienda Pública", "24px")),
          fluidRow(
            column(12, DTOutput("dataTable_Def_avp"))
          ),
          
          tags$div(
            style = "display: flex; justify-content: center; align-items: center; text-align: center;",
            tags$ul(
              style = "list-style-type: none; padding: 0; margin: 0;",
              sectionTitle("Regiones de Administración de Vivienda Pública", "24px"),
              br(),
              embedImage(
                "RegionesVivienda", "imagenes/RegionesVivienda.png", 
                "https://www.avp.pr.gov/regiones-directorio.aspx",
                "https://www.avp.pr.gov/regiones-directorio.aspx", size = "250",
                padding_bottom = "20px"
              )
            )
          )
          
          
          # ,
          # # Sección principal con los gráficos
          # mainPanel(
          #   plotlyOutput("map_avp_mapaRegi")
          # )
        )
      )
    ),
    
    
    
    
    #### Tab de la Policía de Puerto Rico ####
    tabPanel(
      lowercaseTitle("Policía de Puerto Rico"),
      icon = icon("building-shield"),
      tabsetPanel(
        
        #### tab con datos de mujeres desaparecidas (despDF) ####
        tabPanel(
          lowercaseTitle("Mujeres desaparecidas y localizadas"),
          
          div(
            class = "dashboard-container",
            
            # GRÁFICA DE MUJERES ADULTAS
            div(
              class = "dashboard-card plot-card",
              
              div(
                id = "plot-title",
                uiOutput("plot_title_despDF_adultas")
              ),
              
              # Contenedor con scroll vertical independiente
              div(
                id = "scrollable-plot",
                style = paste(
                  "height: calc(100vh - 350px);",
                  "min-height: 350px;",
                  "overflow-y: auto;",
                  "overflow-x: hidden;",
                  "width: 100%;"
                ),
                
                plotlyOutput(
                  "barPlot_poli_despDF_adultas",
                  height = "auto",
                  width = "100%"
                )
              )
            ),
            
            # GRÁFICA DE MENORES
            div(
              class = "dashboard-card plot-card",
              
              div(
                id = "plot-title",
                uiOutput("plot_title_despDF_menores")
              ),
              
              # Contenedor con scroll vertical independiente
              div(
                id = "scrollable-plot",
                style = paste(
                  "height: calc(100vh - 350px);",
                  "min-height: 350px;",
                  "overflow-y: auto;",
                  "overflow-x: hidden;",
                  "width: 100%;"
                ),
                
                plotlyOutput(
                  "barPlot_poli_despDF_menores",
                  height = "auto",
                  width = "100%"
                )
              )
            ),
            
            # FILTROS
            div(
              class = "dashboard-card filters-card",
              
              div(
                class = "filters-row",
                
                # ESTADO DE LA VÍCTIMA: ADULTAS
                div(
                  class = "filter-box",
                  
                  createPickerFilter(
                    label = HTML("Seleccione<br>el Estado de la Víctima (Adultas):"),
                    choices = despDF_Adultas$Estado,
                    selected = despDF_Adultas$Estado,
                    id = "poli_despDF_categoría_adultas"
                  )
                ),
                
                # ESTADO DE LA VÍCTIMA: MENORES
                div(
                  class = "filter-box",
                  
                  createPickerFilter(
                    label = HTML("Seleccione<br>el Estado de la Víctima (Menores):"),
                    choices = despDF_Menores$Estado,
                    selected = despDF_Menores$Estado,
                    id = "poli_despDF_categoría_menores"
                  )
                ),
                
                # AÑO
                div(
                  class = "filter-box",
                  
                  createPickerFilter(
                    label = "Seleccione año(s):",
                    choices = despDF_Adultas$Año,
                    selected = despDF_Adultas$Año,
                    id = "poli_despDF_año"
                  )
                ),
                
                # MOSTRAR DATOS
                div(
                  class = "filter-switch",
                  
                  showDataToggle("showTable_poli_despDF")
                )
              )
            ),
            
            # TABLA + INFORMACIÓN
            div(
              class = "bottom-row",
              
              # TABLA DE DATOS
              uiOutput("dataTableUI_poli_despDF"),
              
              # INFORMACIÓN
              div(
                class = "info-column",
                
                # NOTA IMPORTANTE
                div(
                  class = "info-card",
                  
                  h4(
                    class = "info-card-title",
                    actualizacion_policia1
                  ),
                  
                  p(
                    "Los datos representados en estas gráficas corresponden al
                    número de mujeres desaparecidas y localizadas (adultas y menores)
                    desde el año natural 2020 al 2026. Los datos para el 2026 son 
                    preliminares hasta el mes de septiembre."
                  )
                ),
                
                # FUENTE DE LOS DATOS
                div(
                  class = "source-card",
                  
                  h4(
                    class = "source-card-title",
                    "Fuente de los datos"
                  ),
                  
                  p(
                    tags$a(
                      href = "https://www.dsp.pr.gov/negociados/negociado-de-la-policia-de-puerto-rico",
                      target = "_blank",
                      rel = "noopener noreferrer",
                      "Policía de Puerto Rico",
                      class = "source-link"
                    )
                  )
                )
              )
            )
          )
        ),
        
        
        #### tab para el barplot de incidentes de violencia doméstica por edad de la víctima (vEdad) ####
        tabPanel(
          lowercaseTitle("Violencia doméstica por edad"),

          div(
            class = "dashboard-container",

            # GRÁFICA
            div(
              class = "dashboard-card plot-card",

              div(
                id = "plot-title",
                uiOutput("plot_title_vEdad")
              ),

              # Contenedor con scroll vertical independiente
              div(
                # id = "scrollable-plot",
                # style = paste(
                #   "height: calc(100vh - 350px);",
                #   "min-height: 350px;",
                #   "overflow-y: auto;",
                #   "overflow-x: hidden;",
                #   "width: 100%;"
                # ),

                plotlyOutput(
                  "barPlot_poli_vEdad",
                  height = "500px",
                  width = "100%"
                )
              )
            ),

            # FILTROS
            div(
              class = "dashboard-card filters-card",

              div(
                class = "filters-row",

                # GRUPO DE EDAD
                div(
                  class = "filter-box",

                  createPickerFilter(
                    label = HTML("Seleccione<br>Grupo(s) de Edad:"),
                    choices = vEdad$Edad,
                    selected = vEdad$Edad,
                    id = "poli_vEdad_edad"
                  )
                ),

                # SEXO DE LAS VÍCTIMAS
                div(
                  class = "filter-box",

                  createPickerFilter(
                    label = HTML("Seleccione<br>Sexo de las Víctimas:"),
                    choices = vEdad$Sexo,
                    selected = vEdad$Sexo[5],
                    id = "poli_vEdad_sexo"
                  )
                ),

                # AÑO
                div(
                  class = "filter-box",

                  createPickerFilter(
                    label = "Seleccione año(s):",
                    choices = vEdad$Año,
                    selected = vEdad$Año,
                    id = "poli_vEdad_año"
                  )
                ),

                # MOSTRAR DATOS
                div(
                  class = "filter-switch",

                  showDataToggle("showTable_poli_vEdad")
                )
              )
            ),

            # TABLA + INFORMACIÓN
            div(
              class = "bottom-row",

              # TABLA DE DATOS
              uiOutput("dataTableUI_poli_vEdad"),

              # INFORMACIÓN
              div(
                class = "info-column",

                # NOTA IMPORTANTE
                div(
                  class = "info-card",

                  h4(
                    class = "info-card-title",
                    actualizacion_policia2
                  ),

                  p(
                    paste0(
                      "Los datos representados en esta gráfica corresponden a las ",
                      "víctimas de violencia doméstica por edad de la víctima, ",
                      "desde el año natural 2021 al 2026. Se reportaron otros casos: ",
                      "Hombre trans: para el 2024 (2 víctimas), 2025 (5 víctimas) ",
                      "y 2026 (4 víctimas); Mujer trans: para el 2024 (1 víctima) ",
                      "y 2025 (3 víctimas); y No binario: para el 2025 (1 víctima). ",
                      "Los datos para el 2026 son preliminares hasta el mes de septiembre."
                    )
                  )
                ),

                # FUENTE DE LOS DATOS
                div(
                  class = "source-card",

                  h4(
                    class = "source-card-title",
                    "Fuente de los datos"
                  ),

                  p(
                    tags$a(
                      href = "https://www.dsp.pr.gov/negociados/negociado-de-la-policia-de-puerto-rico",
                      target = "_blank",
                      rel = "noopener noreferrer",
                      "Policía de Puerto Rico",
                      class = "source-link"
                    )
                  )
                )
              )
            )
          )
        ),
        
        #### tab para el barplot de incidentes de maltrato por sexo de la víctima (maltPoli) ####
        tabPanel(
          lowercaseTitle("Tipos de Maltrato por género"),
          
          div(
            class = "dashboard-container",
            
            # GRÁFICA
            div(
              class = "dashboard-card plot-card",
              
              div(
                id = "plot-title",
                uiOutput("plot_title_maltPoli")
              ),
              
              # Contenedor con scroll vertical independiente
              div(
                # id = "scrollable-plot",
                # style = paste(
                #   "height: calc(100vh - 350px);",
                #   "min-height: 350px;",
                #   "overflow-y: auto;",
                #   "overflow-x: hidden;",
                #   "width: 100%;"
                # ),
                
                plotlyOutput(
                  "barPlot_poli_Malt",
                  height = "500px",
                  width = "100%"
                )
              )
            ),
            
            # FILTROS
            div(
              class = "dashboard-card filters-card",
              
              div(
                class = "filters-row",
                
                # TIPO DE MALTRATO
                div(
                  class = "filter-box",
                  
                  createPickerFilter(
                    label = HTML("Seleccione<br>Tipo(s) de Maltrato:"),
                    choices = maltPoli$Maltrato,
                    selected = maltPoli$Maltrato,
                    id = "poli_Malt"
                  )
                ),
                
                # SEXO DE LAS VÍCTIMAS
                div(
                  class = "filter-box",
                  
                  createPickerFilter(
                    label = HTML("Seleccione<br>Género de las Víctimas:"),
                    choices = maltPoli$Sexo,
                    selected = maltPoli$Sexo[1:2],
                    id = "poli_Malt_sexo"
                  )
                ),
                
                # AÑO
                div(
                  class = "filter-box",
                  
                  createPickerFilter(
                    label = "Seleccione año(s):",
                    choices = maltPoli$Año,
                    selected = maltPoli$Año,
                    id = "poli_Malt_año"
                  )
                ),
                
                # MOSTRAR DATOS
                div(
                  class = "filter-switch",
                  
                  showDataToggle("showTable_poli_Malt")
                )
              )
            ),
            
            # TABLA + INFORMACIÓN
            div(
              class = "bottom-row",
              
              # TABLA DE DATOS
              uiOutput("dataTableUI_poli_Malt"),
              
              # INFORMACIÓN
              div(
                class = "info-column",
                
                # NOTA IMPORTANTE
                div(
                  class = "info-card",
                  
                  h4(
                    class = "info-card-title",
                    actualizacion_policia3
                  ),
                  
                  p(
                    paste0(
                      "Los datos representados en esta gráfica corresponden a las ",
                      "víctimas de maltrato por sexo de la víctima desde el año ",
                      "natural 2021 al 2025. Los datos de los incidentes en mujeres ",
                      "trans, hombres trans, no binario y desconocido se visualizan ",
                      "independientemente de las categorías hombres y mujeres, debido ",
                      "a la gran diferencia en el número de casos entre las categorías."
                    )
                  )
                ),
                
                # FUENTE DE LOS DATOS
                div(
                  class = "source-card",
                  
                  h4(
                    class = "source-card-title",
                    "Fuente de los datos"
                  ),
                  
                  p(
                    tags$a(
                      href = "https://www.dsp.pr.gov/negociados/negociado-de-la-policia-de-puerto-rico",
                      target = "_blank",
                      rel = "noopener noreferrer",
                      "Policía de Puerto Rico",
                      class = "source-link"
                    )
                  )
                )
              )
            )
          )
        ),
        
        #### tab para el barplot de datos de víctimas de delitos sexuales (pprDS_totales_victima, pprDS_victima) ####
        tabPanel(
          lowercaseTitle("Víctimas de Delitos Sexuales"),
          
          div(
            class = "dashboard-container",
            
            # GRÁFICA DE TOTALES
            div(
              class = "dashboard-card plot-card",
              
              div(
                id = "plot-title",
                uiOutput("plot_title_pprDS_totales_victimas")
              ),
              
              plotlyOutput(
                "barPlot_pprDS_totales_victimas",
                height = "450px",
                width = "100%"
              )
            ),
            
            # GRÁFICA POR GRUPO DE EDAD
            div(
              class = "dashboard-card plot-card",
              
              div(
                id = "plot-title",
                uiOutput("plot_title_pprDS_victima")
              ),
              
              plotlyOutput(
                "barPlot_pprDS_victima",
                height = "500px",
                width = "100%"
              )
            ),
            
            # FILTROS
            div(
              class = "dashboard-card filters-card",
              
              div(
                class = "filters-row",
                
                # GRUPO DE EDAD
                div(
                  class = "filter-box",
                  
                  createPickerFilter(
                    label = HTML("Seleccione<br>Grupo(s) de Edad:"),
                    choices = pprDS_victima$Edad,
                    selected = pprDS_victima$Edad,
                    id = "pprDS_victimas_edad"
                  )
                ),
                
                # SEXO DE LAS VÍCTIMAS
                div(
                  class = "filter-box",
                  
                  createPickerFilter(
                    label = HTML("Seleccione<br>Sexo de las Víctimas:"),
                    choices = pprDS_victima$Sexo,
                    selected = pprDS_victima$Sexo,
                    id = "pprDS_victimas_sexo"
                  )
                ),
                
                # AÑO
                div(
                  class = "filter-box",
                  
                  createPickerFilter(
                    label = "Seleccione año(s):",
                    choices = pprDS_victima$Año,
                    selected = pprDS_victima$Año,
                    id = "pprDS_victimas_año"
                  )
                ),
                
                # MOSTRAR DATOS
                div(
                  class = "filter-switch",
                  
                  showDataToggle("showTable_pprDS_victimas")
                )
              )
            ),
            
            # TABLA + INFORMACIÓN
            div(
              class = "bottom-row",
              
              # TABLA DE DATOS
              uiOutput("dataTableUI_pprDS_victimas"),
              
              # INFORMACIÓN
              div(
                class = "info-column",
                
                # NOTA IMPORTANTE
                div(
                  class = "info-card",
                  
                  h4(
                    class = "info-card-title",
                    actualizacion_policia4
                  ),
                  
                  p(
                    paste(
                      "Los datos representados corresponden a las víctimas",
                      "de delitos sexuales por sexo y grupo de edad,",
                      "desde el año natural 2019 al 2026.",
                      "Los datos para el 2026 son preliminares hasta el mes de septiembre."
                    )
                  )
                ),
                
                # FUENTE DE LOS DATOS
                div(
                  class = "source-card",
                  
                  h4(
                    class = "source-card-title",
                    "Fuente de los datos"
                  ),
                  
                  p(
                    tags$a(
                      href = "https://www.dsp.pr.gov/negociados/negociado-de-la-policia-de-puerto-rico",
                      target = "_blank",
                      rel = "noopener noreferrer",
                      "Policía de Puerto Rico",
                      class = "source-link"
                    )
                  )
                )
              )
            )
          )
        ),
        
        #### tab para el barplot de datos de víctimas y ofensores de delitos sexuales (pprDS_totales_ofensores y pprDS_ofensores) ####
        tabPanel(
          lowercaseTitle("Ofensores de Delitos Sexuales"),
          
          div(
            class = "dashboard-container",
            
            # GRÁFICA DE TOTALES
            div(
              class = "dashboard-card plot-card",
              
              div(
                id = "plot-title",
                uiOutput("plot_title_pprDS_totales_ofensores")
              ),
              
              plotlyOutput(
                "barPlot_pprDS_totales_ofensores",
                height = "450px",
                width = "100%"
              )
            ),
            
            # GRÁFICA POR GRUPO DE EDAD
            div(
              class = "dashboard-card plot-card",
              
              div(
                id = "plot-title",
                uiOutput("plot_title_pprDS_ofensores")
              ),
              
              plotlyOutput(
                "barPlot_pprDS_ofensores",
                height = "500px",
                width = "100%"
              )
            ),
            
            # FILTROS
            div(
              class = "dashboard-card filters-card",
              
              div(
                class = "filters-row",
                
                # GRUPO DE EDAD
                div(
                  class = "filter-box",
                  
                  createPickerFilter(
                    label = HTML("Seleccione<br>Grupo(s) de Edad:"),
                    choices = pprDS_ofensores$Edad,
                    selected = pprDS_ofensores$Edad,
                    id = "pprDS_ofensores_edad"
                  )
                ),
                
                # SEXO DE LOS OFENSORES
                div(
                  class = "filter-box",
                  
                  createPickerFilter(
                    label = HTML("Seleccione<br>Sexo de los Ofensores:"),
                    choices = pprDS_ofensores$Sexo,
                    selected = pprDS_ofensores$Sexo,
                    id = "pprDS_ofensores_sexo"
                  )
                ),
                
                # AÑO
                div(
                  class = "filter-box",
                  
                  createPickerFilter(
                    label = "Seleccione año(s):",
                    choices = pprDS_ofensores$Año,
                    selected = pprDS_ofensores$Año,
                    id = "pprDS_ofensores_año"
                  )
                ),
                
                # MOSTRAR DATOS
                div(
                  class = "filter-switch",
                  
                  showDataToggle("showTable_pprDS_ofensores")
                )
              )
            ),
            
            # TABLA + INFORMACIÓN
            div(
              class = "bottom-row",
              
              # TABLA DE DATOS
              uiOutput("dataTableUI_pprDS_ofensores"),
              
              # INFORMACIÓN
              div(
                class = "info-column",
                
                # NOTA IMPORTANTE
                div(
                  class = "info-card",
                  
                  h4(
                    class = "info-card-title",
                    actualizacion_policia4
                  ),
                  
                  p(
                    paste(
                      "Los datos representados corresponden a los ofensores",
                      "de delitos sexuales por sexo y grupo de edad,",
                      "desde el año natural 2019 al 2026.",
                      "Los datos para el 2026 son preliminares hasta el mes de septiembre."
                    )
                  )
                ),
                
                # FUENTE DE LOS DATOS
                div(
                  class = "source-card",
                  
                  h4(
                    class = "source-card-title",
                    "Fuente de los datos"
                  ),
                  
                  p(
                    tags$a(
                      href = "https://www.dsp.pr.gov/negociados/negociado-de-la-policia-de-puerto-rico",
                      target = "_blank",
                      rel = "noopener noreferrer",
                      "Policía de Puerto Rico",
                      class = "source-link"
                    )
                  )
                )
              )
            )
          )
        ),
        
        
        #### tab para el barplot de datos de casos de delitos sexuales por tipo de delito y sexo (pprDS_victimas_agrupados y pprDS_ofensores_agrupados) ####
        tabPanel(
          lowercaseTitle("Delitos Sexuales por edad y sexo"),

          div(
            class = "dashboard-container",

            # GRÁFICA DE VÍCTIMAS POR GRUPO DE EDAD
            div(
              class = "dashboard-card plot-card",

              div(
                id = "plot-title",
                uiOutput("plot_title_pprDS_victimas_agrupados")
              ),

              plotlyOutput(
                "barPlot_pprDS_victimas_agrupados",
                height = "500px",
                width = "100%"
              )
            ),

            # GRÁFICA DE OFENSORES POR GRUPO DE EDAD
            div(
              class = "dashboard-card plot-card",

              div(
                id = "plot-title",
                uiOutput("plot_title_pprDS_ofensores_agrupados")
              ),

              plotlyOutput(
                "barPlot_pprDS_ofensores_agrupados",
                height = "500px",
                width = "100%"
              )
            ),

            # FILTROS
            div(
              class = "dashboard-card filters-card",

              div(
                class = "filters-row",

                # GRUPO DE EDAD
                div(
                  class = "filter-box",

                  createPickerFilter(
                    label = HTML("Seleccione<br>Grupo(s) de Edad:"),
                    choices = pprDS_victimas_agrupados$Edad,
                    selected = pprDS_victimas_agrupados$Edad,
                    id = "pprDS_victimas_agrupados_edad"
                  )
                ),

                # SEXO DE LAS VÍCTIMAS
                div(
                  class = "filter-box",

                  createPickerFilter(
                    label = HTML("Seleccione<br>Sexo de las Víctimas:"),
                    choices = pprDS_victimas_agrupados$Sexo,
                    selected = pprDS_victimas_agrupados$Sexo,
                    id = "pprDS_victimas_agrupados_sexo"
                  )
                ),

                # AÑO
                div(
                  class = "filter-box",

                  createPickerFilter(
                    label = "Seleccione año(s):",
                    choices = pprDS_victimas_agrupados$Año,
                    selected = pprDS_victimas_agrupados$Año,
                    id = "pprDS_victimas_agrupados_año"
                  )
                ),

                # MOSTRAR DATOS
                div(
                  class = "filter-switch",

                  showDataToggle("showTable_pprDS_victimas_agrupados")
                )
              )
            ),

            # TABLA + INFORMACIÓN
            div(
              class = "bottom-row",

              # TABLA DE DATOS
              uiOutput("dataTableUI_pprDS_victimas_agrupados"),

              # INFORMACIÓN
              div(
                class = "info-column",

                # NOTA IMPORTANTE
                div(
                  class = "info-card",

                  h4(
                    class = "info-card-title",
                    actualizacion_policia5
                  ),

                  p(
                    paste(
                      "Los datos representados corresponden a las víctimas",
                      "y ofensores de delitos sexuales por sexo y grupo de edad,",
                      "desde el año natural 2019 al 2026.",
                      "Los datos para el 2026 son preliminares hasta el mes de septiembre."
                    )
                  )
                ),

                # FUENTE DE LOS DATOS
                div(
                  class = "source-card",

                  h4(
                    class = "source-card-title",
                    "Fuente de los datos"
                  ),

                  p(
                    tags$a(
                      href = "https://www.dsp.pr.gov/negociados/negociado-de-la-policia-de-puerto-rico",
                      target = "_blank",
                      rel = "noopener noreferrer",
                      "Policía de Puerto Rico",
                      class = "source-link"
                    )
                  )
                )
              )
            )
          )
        ),
        
        #### tab para el barplot de datos de casos de delitos sexuales por region (pprDS_region) ####
        tabPanel(
          lowercaseTitle("Mapas de casos de delitos sexuales"),
          
          div(
            class = "dashboard-container",
            
            # MAPAS
            div(
              class = "maps-card",
              
              div(
                class = "plot-title",
                uiOutput("plot_title_pprDS_region")
              ),
              
              # MAPA 1: VÍCTIMAS MUJERES
              div(
                class = "map-section",
                
                h5(
                  "Víctimas: Mujeres",
                  style = "text-align: center; margin-top: 10px;"
                ),
                
                leafletOutput(
                  "map_pprDS_victimas_mujeres",
                  height = "300px",
                  width = "100%"
                )
              ),
              
              # MAPA 2: VÍCTIMAS HOMBRES
              div(
                class = "map-section",
                
                h5(
                  "Víctimas: Hombres",
                  style = "text-align: center; margin-top: 10px;"
                ),
                
                leafletOutput(
                  "map_pprDS_victimas_hombres",
                  height = "300px",
                  width = "100%"
                )
              ),
              
              # MAPA 3: OFENSORES MUJERES
              div(
                class = "map-section",
                
                h5(
                  "Ofensores: Mujeres",
                  style = "text-align: center; margin-top: 10px;"
                ),
                
                leafletOutput(
                  "map_pprDS_ofensores_mujeres",
                  height = "300px",
                  width = "100%"
                )
              ),
              
              # MAPA 4: OFENSORES HOMBRES
              div(
                class = "map-section",
                
                h5(
                  "Ofensores: Hombres",
                  style = "text-align: center; margin-top: 10px;"
                ),
                
                leafletOutput(
                  "map_pprDS_ofensores_hombres",
                  height = "300px",
                  width = "100%"
                )
              )
            ),
            
            # FILTROS
            div(
              class = "dashboard-card filters-card",
              
              div(
                class = "filters-row",
                
                # AÑO
                div(
                  class = "filter-box",
                  
                  selectInput(
                    "select_mapa_pprDS_region_año",
                    "Seleccione Año:",
                    choices = levels(mapa_pprDS_region$Año),
                    selected = "2026"
                  )
                )
              )
            ),
            
            # INFORMACIÓN
            div(
              class = "bottom-row",
              
              div(
                class = "info-column",
                
                # NOTA IMPORTANTE
                div(
                  class = "info-card",
                  
                  h4(
                    class = "info-card-title",
                    actualizacion_policia6
                  ),
                  
                  p(
                    "Los datos representados en estos mapas corresponden al
            total de casos de delitos sexuales por región la Policia de 
            Puerto Rico desde el año natural 2019 al 2026.
            Los datos para el 2026 son preliminares hasta el mes de septiembre."
                  )
                ),
                
                # FUENTE
                div(
                  class = "source-card",
                  
                  h4(
                    class = "source-card-title",
                    "Fuente de los datos"
                  ),
                  
                  p(
                    tags$a(
                      href = "https://www.dsp.pr.gov/negociados/negociado-de-la-policia-de-puerto-rico",
                      target = "_blank",
                      rel = "noopener noreferrer",
                      "Policía de Puerto Rico",
                      class = "source-link"
                    )
                  )
                )
              )
            )
          )
        ),
        
        
        
        
        #### tab para el barplot de datos de casos de delitos sexuales por relacion Ofensor/Victima (pprDS_relacion) ####
        tabPanel(
          lowercaseTitle("Delitos Sexuales por relación Ofensor/Víctima"),
          
          div(
            class = "dashboard-container",
            
            # GRÁFICA
            div(
              class = "dashboard-card plot-card",
              
              div(
                id = "plot-title",
                uiOutput("plot_title_pprDS_relacion")
              ),
              
              div(
                plotlyOutput(
                  "barPlot_pprDS_relacion",
                  height = "500px",
                  width = "100%"
                )
              )
            ),
            
            # FILTROS
            div(
              class = "dashboard-card filters-card",
              
              div(
                class = "filters-row",
                
                # REGIÓN
                div(
                  class = "filter-box",
                  
                  createPickerFilter_region(
                    label = HTML("Seleccione<br>Región:"),
                    choices = pprDS_relacion$Región,
                    selected = NULL,
                    id = "pprDS_relacion_region"
                  )
                ),
                
                # TIPO DE RELACIÓN
                div(
                  class = "filter-box",
                  
                  createPickerFilter(
                    label = HTML("Seleccione<br>Tipo de Relación:"),
                    choices = pprDS_relacion$Relación,
                    selected = pprDS_relacion$Relación,
                    id = "pprDS_relacion_relacion"
                  )
                ),
                
                # AÑO
                div(
                  class = "filter-box",
                  
                  createPickerFilter(
                    label = "Seleccione año(s):",
                    choices = pprDS_relacion$Año,
                    selected = pprDS_relacion$Año,
                    id = "pprDS_relacion_año"
                  )
                ),
                
                # MOSTRAR DATOS
                div(
                  class = "filter-switch",
                  
                  showDataToggle("showTable_pprDS_relacion")
                )
              )
            ),
            
            # TABLA + INFORMACIÓN
            div(
              class = "bottom-row",
              
              # TABLA DE DATOS
              uiOutput("dataTableUI_opm_opmFemiVD"),
              
              # INFORMACIÓN
              div(
                class = "info-column",
                
                # NOTA IMPORTANTE
                div(
                  class = "info-card",
                  
                  h4(
                    class = "info-card-title",
                    actualizacion_opm1
                  ),
                  
                  p(
                    "Los datos representados en esta gráfica corresponden a
                      la tasa de asesinatos de mujeres por violencia doméstica,
                      desde el año natural 1990 al 2025
                      (tasa por cada 100,000 mujeres). Los datos se encuentran
                    hasta 2025 pero la ultima actualización se realizo en 
                    el mes de septiembre de 2026."
                  )
                ),
                
                # FUENTE DE LOS DATOS
                div(
                  class = "source-card",
                  
                  h4(
                    class = "source-card-title",
                    "Fuente de los datos"
                  ),
                  
                  p(
                    tags$a(
                      href = "https://www.mujer.pr.gov/",
                      target = "_blank",
                      rel = "noopener noreferrer",
                      "Oficina de la Procuradora de las Mujeres",
                      class = "source-link"
                    )
                  )
                )
              )
            )
          )
        ),
        
        #### tab para el barplot de datos de casos de delitos sexuales por tipo de delito y sexo (pprDS_tiposdelitos) ####
        tabPanel(
          lowercaseTitle("Delitos Sexuales por tipo de delito y sexo"),
          
          div(
            class = "dashboard-container",
            
            # GRÁFICA
            div(
              class = "dashboard-card plot-card",
              
              div(
                id = "plot-title",
                uiOutput("plot_title_pprDS_tiposdelitos")
              ),
              
              div(
                plotlyOutput(
                  "barPlot_pprDS_tiposdelitos",
                  height = "500px",
                  width = "100%"
                )
              )
            ),
            
            # FILTROS
            div(
              class = "dashboard-card filters-card",
              
              div(
                class = "filters-row",
                
                # TIPO DE DELITO
                div(
                  class = "filter-box",
                  
                  createPickerFilter(
                    label = HTML("Seleccione<br>Delito:"),
                    choices = pprDS_tiposdelitos$Delitos,
                    selected = delitos_iniciales,
                    id = "pprDS_tiposdelitos_delito"
                  )
                ),
                
                # SEXO DE LAS VÍCTIMAS
                div(
                  class = "filter-box",
                  
                  createPickerFilter(
                    label = HTML("Seleccione<br>Sexo de las Víctimas:"),
                    choices = pprDS_tiposdelitos$Sexo,
                    selected = pprDS_tiposdelitos$Sexo,
                    id = "pprDS_tiposdelitos_sexo"
                  )
                ),
                
                # AÑO
                div(
                  class = "filter-box",
                  
                  createPickerFilter(
                    label = "Seleccione año(s):",
                    choices = pprDS_tiposdelitos$Año,
                    selected = pprDS_tiposdelitos$Año,
                    id = "pprDS_tiposdelitos_año"
                  )
                ),
                
                # MOSTRAR DATOS
                div(
                  class = "filter-switch",
                  
                  showDataToggle("showTable_pprDS_tiposdelitos")
                )
              )
            ),
            
            # TABLA + INFORMACIÓN
            div(
              class = "bottom-row",
              
              # TABLA DE DATOS
              uiOutput("dataTableUI_pprDS_tiposdelitos"),
              
              # INFORMACIÓN
              div(
                class = "info-column",
                
                # NOTA IMPORTANTE
                div(
                  class = "info-card",
                  
                  h4(
                    class = "info-card-title",
                    actualizacion_policia7
                  ),
                  
                  p(
                    paste0(
                      "Los datos representados en esta gráfica corresponden a los ",
                      "casos de víctimas de delitos sexuales por sexo y tipo de delito ",
                      "a nivel Isla, desde el año natural 2019 al 2026. ",
                      "Los datos para el 2026 son preliminares hasta el mes de septiembre."
                    )
                  )
                ),
                
                # FUENTE DE LOS DATOS
                div(
                  class = "source-card",
                  
                  h4(
                    class = "source-card-title",
                    "Fuente de los datos"
                  ),
                  
                  p(
                    tags$a(
                      href = "https://www.dsp.pr.gov/negociados/negociado-de-la-policia-de-puerto-rico",
                      target = "_blank",
                      rel = "noopener noreferrer",
                      "Policía de Puerto Rico",
                      class = "source-link"
                    )
                  )
                )
              )
            )
          )
        ),
        
        
        #### tab de Publicaciones de la Policia de Puerto Rico ####
        # tabPanel(
        #   lowercaseTitle("Publicaciones"),
        #   br(), br(),
        #   
        #   sidebarLayout(
        #     sidebarPanel(
        #       style = "display: flex; flex-direction: column; align-items: center;",
        #       
        #       # Radio buttons
        #       div(
        #         style = "width: 100%; margin-bottom: 20px;",
        #         h4("Seleccione el tipo de contenido:"),
        #         radioButtons(
        #           inputId = "snmv_view_option",
        #           label = NULL,
        #           choices = c("Publicaciones", "Dashboard de la Agencia"),
        #           selected = "Publicaciones",
        #           inline = FALSE
        #         )
        #       )
        #     ),
        #     
        #     mainPanel(
        #       style = "height: 100%; padding-bottom: 10px;",
        #       uiOutput("poli_view_content")
        #     )
        #   )
        # ),
        #### tab de Definiciones y Metadatos ####
        tabPanel(
          lowercaseTitle("Definiciones y Metadatos"),
          br(),
          tags$ul(style = "list-style-type: none; text-align: center;",
                  sectionTitle("Policía de Puerto Rico", "24px")),
          fluidRow(
            column(12, DTOutput("dataTable_Def_poli"))
          ),
          
          
          tags$div(
            style = "display: flex; justify-content: center; align-items: center; text-align: center;",
            tags$ul(
              style = "list-style-type: none; padding: 0; margin: 0;",
              sectionTitle("Regiones Policíacas", "24px"),
              br(),
              embedImage(
                "RegionesPoliciácas", "imagenes/RegionesPoliciacas.png", 
                "https://www.policia.pr.gov/",
                "https://www.policia.pr.gov/", size = "250",
                padding_bottom = "20px"
              )
            )
          )
          
          
        )
      )
    ),
    
    
    
    
    #### Tab de la Oficina de la Procuradora de las Mujeres ####
    tabPanel(
      lowercaseTitle("Oficina de la Procuradora de la Mujer"),
      icon = icon("person-dress"),
      tabsetPanel(
        
        #### tab con datos de violencia domestica (opmFemiVD) ####
        tabPanel(
          lowercaseTitle("Feminicidios por violencia doméstica"),
          
          div(
            class = "dashboard-container",
            
            # GRÁFICA
            div(
              class = "dashboard-card plot-card",
              
              div(
                id = "plot-title",
                uiOutput("plot_title_opmFemiVD")
              ),
              
              div(
                plotlyOutput("linePlot_opm_opmFemiVD",
                             height = "500px",
                             width = "100%")
              )
            ),
            
            # FILTROS
            div(
              class = "dashboard-card filters-card",
              
              div(
                class = "filters-row",
                
                # AÑO
                div(
                  class = "filter-box",
                  
                  createPickerFilter(
                    label = "Seleccione Año(s):",
                    choices = opmFemiVD$Año,
                    selected = opmFemiVD$Año,
                    id = "opm_opmFemiVD_año"
                  )
                ),
                
                # TOGGLE PARA MOSTRAR TABLA
                div(
                  class = "filter-switch",
                  
                  showDataToggle(
                    inputId = "showTable_opm_opmFemiVD"
                  )
                )
              )
            ),
            
            # TABLA, INFORMACIÓN Y FUENTE
            div(
              class = "bottom-row",
              
              # COLUMNA DE LA TABLA
              div(
                class = "data-column",
                
                uiOutput("dataTableUI_opm_opmFemiVD")
              ),
              
              # COLUMNA DE INFORMACIÓN
              div(
                class = "info-column",
                
                # NOTA IMPORTANTE
                div(
                  class = "info-card",
                  
                  h4(
                    class = "info-card-title",
                    actualizacion_opm1
                  ),
                  
                  p(
                    "Los datos representados en esta gráfica corresponden a
                    la tasa de asesinatos de mujeres por violencia doméstica,
                    desde el año natural 1990 al 2025
                    (tasa por cada 100,000 mujeres). Los datos se encuentran hasta 
                    el 2025 pero la ultima actualización de esta seccion se
                    realizo en el mes de agosto de 2026"
                  )
                ),
                
                # FUENTE DE LOS DATOS
                div(
                  class = "source-card",
                  
                  h4(
                    class = "source-card-title",
                    "Fuente de los datos"
                  ),
                  
                  p(
                    tags$a(
                      href = "https://www.mujer.pr.gov/",
                      target = "_blank",
                      rel = "noopener noreferrer",
                      "Oficina de la Procuradora de las Mujeres",
                      class = "source-link"
                    )
                  )
                )
              )
            )
          )
        ),
        
        #### tab con datos de agresores por tipo de situacion (opmAgresores) ####
        tabPanel(
          lowercaseTitle("Agresores según el tipo de situación"),
          
          div(
            class = "dashboard-container",
            
            # GRÁFICA
            div(
              class = "dashboard-card plot-card",
              
              div(
                id = "plot-title",
                uiOutput("plot_title_opmAgresores")
              ),
              
              div(
                plotlyOutput(
                  "barPlot_opm_opmAgresores",
                  width = "100%"
                )
              )
            ),
            
            # FILTROS
            div(
              class = "dashboard-card filters-card",
              
              div(
                class = "filters-row",
                
                # TIPO DE SITUACIÓN
                div(
                  class = "filter-box",
                  
                  createPickerFilter(
                    label = HTML("Seleccione<br>Tipo de Situación:"),
                    choices = opmAgresores$Razón,
                    selected = opmAgresores$Razón,
                    id = "opm_opmAgresores_tipo"
                  )
                ),
                
                # AÑO
                div(
                  class = "filter-box",
                  
                  createPickerFilter(
                    label = "Seleccione Año(s):",
                    choices = opmAgresores$Año,
                    selected = opmAgresores$Año,
                    id = "opm_opmAgresores_año"
                  )
                ),
                
                # MOSTRAR DATOS
                div(
                  class = "filter-switch",
                  
                  showDataToggle("showTable_opm_opmAgresores")
                )
              )
            ),
            
            # TABLA + INFORMACIÓN
            div(
              class = "bottom-row",
              
              # TABLA DE DATOS
              uiOutput("dataTableUI_opm_opmAgresores"),
              
              # INFORMACIÓN
              div(
                class = "info-column",
                
                # NOTA IMPORTANTE
                div(
                  class = "info-card",
                  
                  h4(
                    class = "info-card-title",
                    actualizacion_opm2
                  ),
                  
                  p(
                    "Los datos representados en esta gráfica corresponden a
            los agresores según el tipo de situación en el que
            estuvieron involucrados. Los datos para el
        2026 son preliminares hasta el mes de octubre."
                  )
                ),
                
                # FUENTE DE LOS DATOS
                div(
                  class = "source-card",
                  
                  h4(
                    class = "source-card-title",
                    "Fuente de los datos"
                  ),
                  
                  p(
                    tags$a(
                      href = "https://www.mujer.pr.gov/",
                      target = "_blank",
                      rel = "noopener noreferrer",
                      "Oficina de la Procuradora de las Mujeres",
                      class = "source-link"
                    )
                  )
                )
              )
            )
          )
        ),
        
        #### tab con datos de violencia domestica (opmCasos) ####
        tabPanel(
          lowercaseTitle("Casos según razón para consulta"),
          
          div(
            class = "dashboard-container",
            
            # GRÁFICA
            div(
              class = "dashboard-card plot-card",
              
              div(
                id = "plot-title",
                uiOutput("plot_title_opmCasos")
              ),
              
              div(
                plotlyOutput(
                  "barPlot_opm_opmCasos",
                  width = "100%"
                )
              )
            ),
            
            # FILTROS
            div(
              class = "dashboard-card filters-card",
              
              div(
                class = "filters-row",
                
                # RAZÓN PARA CONSULTA
                div(
                  class = "filter-box",
                  
                  createPickerFilter(
                    label = HTML("Seleccione<br>Razón para Consulta:"),
                    choices = opmCasos$Razón,
                    selected = opmCasos$Razón,
                    id = "opm_opmCasos_tipo"
                  )
                ),
                
                # AÑO
                div(
                  class = "filter-box",
                  
                  createPickerFilter(
                    label = "Seleccione Año(s):",
                    choices = opmCasos$Año,
                    selected = opmCasos$Año,
                    id = "opm_opmCasos_año"
                  )
                ),
                
                # MOSTRAR DATOS
                div(
                  class = "filter-switch",
                  
                  showDataToggle("showTable_opm_opmCasos")
                )
              )
            ),
            
            # TABLA + INFORMACIÓN
            div(
              class = "bottom-row",
              
              # TABLA DE DATOS
              uiOutput("dataTableUI_opm_opmCasos"),
              
              # INFORMACIÓN
              div(
                class = "info-column",
                
                # NOTA IMPORTANTE
                div(
                  class = "info-card",
                  
                  h4(
                    class = "info-card-title",
                    actualizacion_opm3
                  ),
                  
                  p(
                    "Los datos representados en esta gráfica corresponden a
                     la población atendida mediante el programa CRIAS según
                     razón para consulta.Los datos para el
                     2026 son preliminares hasta el mes de octubre."
                  )
                ),
                
                # FUENTE DE LOS DATOS
                div(
                  class = "source-card",
                  
                  h4(
                    class = "source-card-title",
                    "Fuente de los datos"
                  ),
                  
                  p(
                    tags$a(
                      href = "https://www.mujer.pr.gov/",
                      target = "_blank",
                      rel = "noopener noreferrer",
                      "Oficina de la Procuradora de las Mujeres",
                      class = "source-link"
                    )
                  )
                )
              )
            )
          )
        ),
        
        #### tab con datos del género de las víctimas (opmVic) ####
        tabPanel(
          lowercaseTitle("Género de las víctimas atendidas"),
          
          div(
            class = "dashboard-container",
            
            # GRÁFICA
            div(
              class = "dashboard-card plot-card",
              
              div(
                id = "plot-title",
                uiOutput("plot_title_opmVic")
              ),
              
              div(
                plotlyOutput(
                  "barPlot_opm_opmVic",
                  width = "100%"
                )
              )
            ),
            
            # FILTROS
            div(
              class = "dashboard-card filters-card",
              
              div(
                class = "filters-row",
                
                # GÉNERO
                div(
                  class = "filter-box",
                  
                  createPickerFilter(
                    label = "Seleccione Género(s):",
                    choices = opmVic$Género,
                    selected = opmVic$Género,
                    id = "opm_opmVic_género"
                  )
                ),
                
                # AÑO
                div(
                  class = "filter-box",
                  
                  createPickerFilter(
                    label = "Seleccione Año(s):",
                    choices = opmVic$Año,
                    selected = opmVic$Año,
                    id = "opm_opmVic_año"
                  )
                ),
                
                # MOSTRAR DATOS
                div(
                  class = "filter-switch",
                  
                  showDataToggle("showTable_opm_opmVic")
                )
              )
            ),
            
            # TABLA + INFORMACIÓN
            div(
              class = "bottom-row",
              
              # TABLA DE DATOS
              uiOutput("dataTableUI_opm_opmVic"),
              
              # INFORMACIÓN
              div(
                class = "info-column",
                
                # NOTA IMPORTANTE
                div(
                  class = "info-card",
                  
                  h4(
                    class = "info-card-title",
                    actualizacion_opm4
                  ),
                  
                  p(
                    "Los datos representados en esta gráfica corresponden a
                     la identidad de género de víctimas asistidas por el
                     programa CRIAS.Los datos para el
                     2026 son preliminares hasta el mes de octubre."
                  )
                ),
                
                # FUENTE DE LOS DATOS
                div(
                  class = "source-card",
                  
                  h4(
                    class = "source-card-title",
                    "Fuente de los datos"
                  ),
                  
                  p(
                    tags$a(
                      href = "https://www.mujer.pr.gov/",
                      target = "_blank",
                      rel = "noopener noreferrer",
                      "Oficina de la Procuradora de las Mujeres",
                      class = "source-link"
                    )
                  )
                )
              )
            )
          )
        ),
        
        #### tab con datos de orientaciones medio de comunicación (opmMedio) ####
        tabPanel(
          lowercaseTitle("Medio de orientación a las víctimas"),
          
          div(
            class = "dashboard-container",
            
            # GRÁFICA
            div(
              class = "dashboard-card plot-card",
              
              div(
                id = "plot-title",
                uiOutput("plot_title_opmMedio")
              ),
              
              div(
                plotlyOutput(
                  "barPlot_opm_opmMedio",
                  width = "100%"
                )
              )
            ),
            
            # FILTROS
            div(
              class = "dashboard-card filters-card",
              
              div(
                class = "filters-row",
                
                # MEDIO DE ORIENTACIÓN
                div(
                  class = "filter-box",
                  
                  createPickerFilter(
                    label = HTML("Seleccione<br>el Medio de Orientación:"),
                    choices = opmMedio$Orientación,
                    selected = opmMedio$Orientación,
                    id = "opm_opmMedio_medio"
                  )
                ),
                
                # AÑO
                div(
                  class = "filter-box",
                  
                  createPickerFilter(
                    label = "Seleccione Año(s):",
                    choices = opmMedio$Año,
                    selected = opmMedio$Año,
                    id = "opm_opmMedio_año"
                  )
                ),
                
                # MOSTRAR DATOS
                div(
                  class = "filter-switch",
                  
                  showDataToggle("showTable_opm_opmMedio")
                )
              )
            ),
            
            # TABLA + INFORMACIÓN
            div(
              class = "bottom-row",
              
              # TABLA DE DATOS
              uiOutput("dataTableUI_opm_opmMedio"),
              
              # INFORMACIÓN
              div(
                class = "info-column",
                
                # NOTA IMPORTANTE
                div(
                  class = "info-card",
                  
                  h4(
                    class = "info-card-title",
                    actualizacion_opm5
                  ),
                  
                  p(
                    "Los datos representados en esta gráfica corresponden a
                     las orientaciones ofrecidas mediante el programa CRIAS. Los datos para el
                     2026 son preliminares hasta el mes de octubre."
                  )
                ),
                
                # FUENTE DE LOS DATOS
                div(
                  class = "source-card",
                  
                  h4(
                    class = "source-card-title",
                    "Fuente de los datos"
                  ),
                  
                  p(
                    tags$a(
                      href = "https://www.mujer.pr.gov/",
                      target = "_blank",
                      rel = "noopener noreferrer",
                      "Oficina de la Procuradora de las Mujeres",
                      class = "source-link"
                    )
                  )
                )
              )
            )
          )
        ),
        
        #### tab con datos de los servicios ofrecidos por mes (opmServiciosMes) ####
        tabPanel(
          lowercaseTitle("Servicios y alcance de la OPM"),
          
          div(
            class = "dashboard-container",
            
            # GRÁFICA
            div(
              class = "dashboard-card plot-card",
              
              div(
                id = "plot-title",
                uiOutput("plot_title_opmServiciosMes")
              ),
              
              div(
                plotlyOutput(
                  "barPlot_opm_opmServiciosMes",
                  width = "100%"
                )
              )
            ),
            
            # FILTROS
            div(
              class = "dashboard-card filters-card",
              
              div(
                class = "filters-row",
                
                # TIPO DE SERVICIO
                div(
                  class = "filter-box",
                  
                  createPickerFilter(
                    label = HTML("Seleccione<br>el Tipo de Servicio:"),
                    choices = opmServiciosMes$Servicio,
                    selected = opmServiciosMes$Servicio,
                    id = "opm_opmServiciosMes_tipo"
                  )
                ),
                
                # AÑO
                div(
                  class = "filter-box",
                  
                  createPickerFilter(
                    label = "Seleccione Año(s):",
                    choices = opmServiciosMes$Año,
                    selected = opmServiciosMes$Año,
                    id = "opm_opmServiciosMes_año"
                  )
                ),
                
                # MOSTRAR DATOS
                div(
                  class = "filter-switch",
                  
                  showDataToggle("showTable_opm_opmServiciosMes")
                )
              )
            ),
            
            # TABLA + INFORMACIÓN
            div(
              class = "bottom-row",
              
              # TABLA DE DATOS
              uiOutput("dataTableUI_opm_opmServiciosMes"),
              
              # INFORMACIÓN
              div(
                class = "info-column",
                
                # NOTA IMPORTANTE
                div(
                  class = "info-card",
                  
                  h4(
                    class = "info-card-title",
                    actualizacion_opm6
                  ),
                  
                  p(
                    "Los datos representados en esta gráfica corresponden a
                     la población atendida, servicios ofrecidos y seguimientos
                     de casos mediante el programa CRIAS. Una misma persona
                     pudo haber recibido más de un servicio a lo largo de los años.
                    Los datos para el 2026 son preliminares hasta el mes de octubre."
                  )
                ),
                
                # FUENTE DE LOS DATOS
                div(
                  class = "source-card",
                  
                  h4(
                    class = "source-card-title",
                    "Fuente de los datos"
                  ),
                  
                  p(
                    tags$a(
                      href = "https://www.mujer.pr.gov/",
                      target = "_blank",
                      rel = "noopener noreferrer",
                      "Oficina de la Procuradora de las Mujeres",
                      class = "source-link"
                    )
                  )
                )
              )
            )
          )
        ),
        
        #### tab de Publicaciones de la OPM ####
        # tabPanel(
        #   lowercaseTitle("Publicaciones"),
        #   br(), br(),
        #   
        #   sidebarLayout(
        #     sidebarPanel(
        #       style = "display: flex; flex-direction: column; align-items: center;",
        #       
        #       # Radio buttons
        #       div(
        #         style = "width: 100%; margin-bottom: 20px;",
        #         h4("Seleccione el tipo de contenido:"),
        #         radioButtons(
        #           inputId = "opm_view_option",
        #           label = NULL,
        #           choices = c("Publicaciones", "Dashboard de la Agencia"),
        #           selected = "Publicaciones",
        #           inline = FALSE
        #         )
        #       )
        #     ),
        #     
        #     mainPanel(
        #       style = "height: 100%; padding-bottom: 10px;",
        #       uiOutput("opm_view_content")
        #     )
        #   )
        # ),
        #### tab de Definiciones y Metadatos ####
        tabPanel(
          lowercaseTitle("Definiciones y Metadatos"),
          br(),
          tags$ul(style = "list-style-type: none; text-align: center;",
                  sectionTitle("Oficina de la Procuradora de la Mujer", "24px")),
          fluidRow(
            column(12, DTOutput("dataTable_Def_opm"))
          )
        )
      )
    ),
    
    
    
    
    #### Tab del Departamento de Corrección y Rehabilitación ####
    tabPanel(
      lowercaseTitle("Departamento de Corrección y Rehabilitación"),
      icon = icon("door-open"),
      tabsetPanel(
       
    #### tab con datos de Programas Alternos al Confinamiento (Comunidad) (dcrAlternos) ####
    tabPanel(
      lowercaseTitle("Programas Alternos al Confinamiento (Comunidad)"),
      
      div(
        class = "dashboard-container",
        
        # GRÁFICA
        div(
          class = "dashboard-card plot-card",
          
          div(
            id = "plot-title",
            uiOutput("plot_title_dcrAlternos")
          ),
          
          div(
            plotlyOutput(
              "barPlot_dcr_dcrAlternos",
              height = "500px",
              width = "100%"
            )
          )
        ),
        
        # FILTROS
        div(
          class = "dashboard-card filters-card",
          
          div(
            class = "filters-row",
            
            # TIPO DE DELITO
            div(
              class = "filter-box",
              
              createPickerFilter(
                label = "Seleccione el Sexo:",
                choices = dcrAlternos$Sexo,
                selected = dcrAlternos$Sexo[1],
                id = "dcr_dcrAlternos_sexo"
              )
            ),
            
            # SEXO DE LAS VÍCTIMAS
            div(
              class = "filter-box",
              
              createPickerFilter(
                label = HTML("Seleccione  el<br> Tipo de Supervisión:"),
                choices = dcrAlternos$Tipo,
                selected = dcrAlternos$Tipo,
                id = "dcr_dcrAlternos_tipo"
              )
            ),
            
            # AÑO
            div(
              class = "filter-box",
              
              createPickerFilter(
                label = "Seleccione Año(s):",
                choices = dcrAlternos$Año,
                selected = dcrAlternos$Año,
                id = "dcr_dcrAlternos_year"
              )
            ),
            
            # MOSTRAR DATOS
            div(
              class = "filter-switch",
              
              showDataToggle("showTable_dcr_dcrAlternos")
            )
          )
        ),
        
        # TABLA + INFORMACIÓN
        div(
          class = "bottom-row",
          
          # TABLA DE DATOS
          uiOutput("dataTableUI_dcr_dcrAlternos"),
          
          # INFORMACIÓN
          div(
            class = "info-column",
            
            # NOTA IMPORTANTE
            div(
              class = "info-card",
              
              h4(
                class = "info-card-title",
                actualizacion_dcr3
              ),
              
              p(
                paste0(
                  "Los datos representados en esta gráfica corresponden al ",
                  "promedio anual de confinados por delito de violencia doméstica ",
                  "y tipo de supervisión bajo Programas Alternos al Confinamiento ",
                  "(Comunidad) desde el año natural 2024 al 2026.Los datos para el
                   2026 son preliminares hasta el mes de julio."
                )
              )
            ),
           
            
            # FUENTE DE LOS DATOS
            div(
              class = "source-card",
              
              h4(
                class = "source-card-title",
                "Fuente de los datos"
              ),
              
              p(
                tags$a(
                  href = "https://dcr.pr.gov/",
                  target = "_blank",
                  rel = "noopener noreferrer",
                  "Departamento de Corrección y Rehabilitación",
                  class = "source-link"
                )
              )
            )
          )
        )
      )
    ),
    
    
    #### tab con datos de Programa de Servicios con Antelación al Juicio (dcr_PSAJ) ####
    tabPanel(
      lowercaseTitle("Programa de Servicios con Antelación al Juicio"),
      
      div(
        class = "dashboard-container",
        
        # GRÁFICA
        div(
          class = "dashboard-card plot-card",
          
          div(
            id = "plot-title",
            uiOutput("plot_title_dcrPSAJ")
          ),
          
          div(
            plotlyOutput(
              "barPlot_dcr_dcrPSAJ",
              height = "500px",
              width = "100%"
            )
          )
        ),
        
        # FILTROS
        div(
          class = "dashboard-card filters-card",
          
          div(
            class = "filters-row",
            
            # TIPO DE DELITO
            div(
              class = "filter-box",
              
              createPickerFilter(
                label = "Seleccione el Sexo:",
                choices = dcrPSAJ$Sexo,
                selected = dcrPSAJ$Sexo[1],
                id = "dcr_dcrPSAJ_sexo"
              )
            ),
            
            # SEXO DE LAS VÍCTIMAS
            div(
              class = "filter-box",
              
              createPickerFilter(
                label = HTML("Seleccione  el<br> Tipo de Supervisión:"),
                choices = dcrPSAJ$Tipo,
                selected = dcrPSAJ$Tipo,
                id = "dcr_dcrPSAJ_tipo"
              )
            ),
            
            # AÑO
            div(
              class = "filter-box",
              
              createPickerFilter(
                label = "Seleccione Año(s):",
                choices = dcrPSAJ$Año,
                selected = dcrPSAJ$Año,
                id = "dcr_dcrPSAJ_year"
              )
            ),
            
            # MOSTRAR DATOS
            div(
              class = "filter-switch",
              
              showDataToggle("showTable_dcr_dcrPSAJ")
            )
          )
        ),
        
        # TABLA + INFORMACIÓN
        div(
          class = "bottom-row",
          
          # TABLA DE DATOS
          uiOutput("dataTableUI_dcr_dcrPSAJ"),
          
          # INFORMACIÓN
          div(
            class = "info-column",
            
            # NOTA IMPORTANTE
            div(
              class = "info-card",
              
              h4(
                class = "info-card-title",
                actualizacion_dcr4
              ),
              
              p(
                paste0(
                  "Los datos representados en esta gráfica corresponden al ",
                  "promedio anual de confinados por delito de violencia doméstica ",
                  "y tipo de supervisión bajo Programa de Servicios con Antelación ",
                  "al Juicio desde el año natural 2024 al 2026.Los datos para el
                  2026 son preliminares hasta el mes de octubre."
                )
              )
            ),
            
            
            # FUENTE DE LOS DATOS
            div(
              class = "source-card",
              
              h4(
                class = "source-card-title",
                "Fuente de los datos"
              ),
              
              p(
                tags$a(
                  href = "https://dcr.pr.gov/",
                  target = "_blank",
                  rel = "noopener noreferrer",
                  "Departamento de Corrección y Rehabilitación",
                  class = "source-link"
                )
              )
            )
          )
        )
      )
    ),
    
        #### tab con datos de casos activos al finalizar año del Programa de Evaluación y Asesoramiento (dcrPEA) ####
  tabPanel(
      lowercaseTitle("Casos activos del Programa de Evaluación y Asesoramiento"),
      
      div(
        class = "dashboard-container",
        
        # GRÁFICA
        div(
          class = "dashboard-card plot-card",
          
          div(
            id = "plot-title",
            uiOutput("plot_title_dcrPEA")
          ),
          
          div(
            plotlyOutput(
              "barPlot_dcr_dcrPEA",
              width = "100%"
            )
          )
        ),
        
        # FILTROS
        div(
          class = "dashboard-card filters-card",
          
          div(
            class = "filters-row",
            
            # TIPO DE SERVICIO
            div(
              class = "filter-box",
              
              createPickerFilter(
                label = "Seleccione el Programa:",
                choices = dcrPEA$Programa,
                selected = dcrPEA$Programa,
                id = "dcr_dcrPEA_programa"
              )
            ),
            
            # AÑO
            div(
              class = "filter-box",
              
              createPickerFilter(
                label = "Seleccione Año(s):",
                choices = dcrPEA$Año,
                selected = dcrPEA$Año,
                id = "dcr_dcrPEA_year"
              )
            ),
            
            # MOSTRAR DATOS
            div(
              class = "filter-switch",
              
              showDataToggle("showTable_dcr_dcrPEA")
            )
          )
        ),
        
        # TABLA + INFORMACIÓN
        div(
          class = "bottom-row",
          
          # TABLA DE DATOS
          uiOutput("dataTableUI_dcr_dcrPEA"),
          
          # INFORMACIÓN
          div(
            class = "info-column",
            
            # NOTA IMPORTANTE
            div(
              class = "info-card",
              
              h4(
                class = "info-card-title",
                actualizacion_dcr5
              ),
              
              p(
                "Los datos representados en esta gráfica corresponden al
            resumen de casos activos al finalizar el año para el 
            Programa de Evaluación y Asesoramiento y los cuatro
            tipos de tratamientos grupales e individuales. Los datos para el
            2026 son preliminares hasta el mes de julio."
              )
            ),
            
            
            
            # FUENTE DE LOS DATOS
            div(
              class = "source-card",
              
              h4(
                class = "source-card-title",
                "Fuente de los datos"
              ),
              
              p(
                tags$a(
                  href = "https://dcr.pr.gov/",
                  target = "_blank",
                  rel = "noopener noreferrer",
                  "Departamento de Corrección y Rehabilitación",
                  class = "source-link"
                )
              )
            )
          )
        )
      )
    ),
    
        #### tab con datos de casos activos al finalizar año de Aprendiendo a Vivir sin Violencia (dcrAAVSV) ####
    tabPanel(
      lowercaseTitle("Aprendiendo a Vivir sin Violencia"),

      div(
        class = "dashboard-container",

        # GRÁFICA
        div(
          class = "dashboard-card plot-card",

          div(
            id = "plot-title",
            uiOutput("plot_title_dcrAAVSV")
          ),

          div(
            plotlyOutput(
              "barPlot_dcr_dcrAAVSV",
              height = "500px",
              width = "100%"
            )
          )
        ),

        # FILTROS
        div(
          class = "dashboard-card filters-card",

          div(
            class = "filters-row",

            # REGION
            div(
              class = "filter-box",

              createPickerFilter_region(
                label = HTML("Seleccione <br> Región:"),
                choices = dcrAAVSV$Región,
                selected = dcrAAVSV$Región[1],
                id = "dcr_dcrAAVSV_region"
              )
            ),

            # TIPO DE DELITO
            div(
              class = "filter-box",

              createPickerFilter(
                label = HTML("Seleccione <br>Tipo(s) de Delito:"),
                choices = dcrAAVSV$Delito,
                selected = dcrAAVSV$Delito,
                id = "dcr_dcrAAVSV_tipo"
              )
            ),

            # SEXO
            div(
              class = "filter-box",

              createPickerFilter(
                label = HTML("Seleccione <br> Sexo del Participante:"),
                choices = dcrAAVSV$Sexo,
                selected = dcrAAVSV$Sexo[1],
                id = "dcr_dcrAAVSV_sexo"
              )
            ),

            # AÑO
            div(
              class = "filter-box",

              createPickerFilter(
                label = "Seleccionar Año:",
                choices = dcrAAVSV$Año,
                selected = NULL,
                id = "dcr_dcrAAVSV_año"
              )
            ),

            # MOSTRAR DATOS
            div(
              class = "filter-switch",

              showDataToggle("showTable_dcr_dcrAAVSV")
            )
          )
        ),

        # TABLA + INFORMACIÓN
        div(
          class = "bottom-row",

          # TABLA DE DATOS
          uiOutput("dataTableUI_dcr_dcrAAVSV"),

          # INFORMACIÓN
          div(
            class = "info-column",

            # NOTA IMPORTANTE
            div(
              class = "info-card",

              h4(
                class = "info-card-title",
                actualizacion_dcr6
              ),

              p(
                paste0(
                  "Los datos representados en esta gráfica corresponden al ",
                  "resumen de casos activos al finalizar el año para el ",
                  "tratamiento Aprendiendo a Vivir sin Violencia (AAVSV) bajo ",
                  "el Programa de Evaluación y Asesoramiento. ",
                  "Los datos del 2025 son preliminares (junio) pero la última
                  actualización de este sección se realizó en el mes de julio de 2026."
                )
              )
            ),


            # FUENTE DE LOS DATOS
            div(
              class = "source-card",

              h4(
                class = "source-card-title",
                "Fuente de los datos"
              ),

              p(
                tags$a(
                  href = "https://dcr.pr.gov/",
                  target = "_blank",
                  rel = "noopener noreferrer",
                  "Departamento de Corrección y Rehabilitación",
                  class = "source-link"
                )
              )
            )
          )
        )
      )
    ),
        
    #### tab con datos de casos activos al finalizar año de Conviviendo sin Violencia en Comunidad (dcrCSVC)####
    tabPanel(
      lowercaseTitle("Conviviendo sin Violencia en Comunidad"),
      
      div(
        class = "dashboard-container",
        
        # GRÁFICA
        div(
          class = "dashboard-card plot-card",
          
          div(
            id = "plot-title",
            uiOutput("plot_title_dcrCSVC")
          ),
          
          div(
            plotlyOutput(
              "barPlot_dcr_dcrCSVC",
              height = "500px",
              width = "100%"
            )
          )
        ),
        
        # FILTROS
        div(
          class = "dashboard-card filters-card",
          
          div(
            class = "filters-row",
            
            # REGION
            div(
              class = "filter-box",
              
              createPickerFilter_region(
                label = HTML("Seleccione <br> Región:"),
                choices = dcrCSVC$Región,
                selected = dcrCSVC$Región[1],
                id = "dcr_dcrCSVC_region"
              )
            ),
            
            # TIPO DE DELITO
            div(
              class = "filter-box",
              
              createPickerFilter(
                label = HTML("Seleccione <br>Tipo(s) de Delito:"),
                choices = dcrCSVC$Delito,
                selected = dcrCSVC$Delito,
                id = "dcr_dcrCSVC_tipo"
              )
            ),
            
            # SEXO
            div(
              class = "filter-box",
              
              createPickerFilter(
                label = HTML("Seleccione <br> Sexo del Participante:"),
                choices = dcrCSVC$Sexo,
                selected = dcrCSVC$Sexo[1],
                id = "dcr_dcrCSVC_sexo"
              )
            ),
            
            # AÑO
            div(
              class = "filter-box",
              
              createPickerFilter(
                label = "Seleccionar Año:",
                choices = dcrCSVC$Año,
                selected = NULL,
                id = "dcr_dcrCSVC_año"
              )
            ),
            
            # MOSTRAR DATOS
            div(
              class = "filter-switch",
              
              showDataToggle("showTable_dcr_dcrCSVC")
            )
          )
        ),
        
        # TABLA + INFORMACIÓN
        div(
          class = "bottom-row",
          
          # TABLA DE DATOS
          uiOutput("dataTableUI_dcr_dcrCSVC"),
          
          # INFORMACIÓN
          div(
            class = "info-column",
            
            # NOTA IMPORTANTE
            div(
              class = "info-card",
              
              h4(
                class = "info-card-title",
                actualizacion_dcr8
              ),
              
              p(
                paste0(
                  "Los datos representados en esta gráfica corresponden al ",
                  "resumen de casos activos al finalizar el año para el ",
                  "tratamiento Conviviendo sin Violencia en Comunidad (CSVC) bajo ",
                  "el Programa de Evaluación y Asesoramiento. ",
                  "Los datos del 2025 son preliminares (junio) pero la última
                  actualización de este sección se realizó en el mes de julio de 2026."
                )
              )
            ),

            # FUENTE DE LOS DATOS
            div(
              class = "source-card",
              
              h4(
                class = "source-card-title",
                "Fuente de los datos"
              ),
              
              p(
                tags$a(
                  href = "https://dcr.pr.gov/",
                  target = "_blank",
                  rel = "noopener noreferrer",
                  "Departamento de Corrección y Rehabilitación",
                  class = "source-link"
                )
              )
            )
          )
        )
      )
    ),
    
        #### tab de Publicaciones del Departamento de Correccion ####
        # tabPanel(
        #   lowercaseTitle("Publicaciones"),
        #   br(), br(),
        #   
        #   sidebarLayout(
        #     sidebarPanel(
        #       style = "display: flex; flex-direction: column; align-items: center;",
        #       
        #       # Radio buttons
        #       div(
        #         style = "width: 100%; margin-bottom: 20px;",
        #         h4("Seleccione el tipo de contenido:"),
        #         radioButtons(
        #           inputId = "dcr_view_option",
        #           label = NULL,
        #           choices = c("Publicaciones", "Dashboard de la Agencia"),
        #           selected = "Publicaciones",
        #           inline = FALSE
        #         )
        #       )
        #     ),
        #     
        #     mainPanel(
        #       style = "height: 100%; padding-bottom: 10px;",
        #       uiOutput("dcr_view_content")
        #     )
        #   )
        # ),
        #### tab de Definiciones y Metadatos ####
    tabPanel(
      lowercaseTitle("Definiciones y Metadatos"),
      br(),
      tags$ul(style = "list-style-type: none; text-align: center;",
              sectionTitle("Departamento de Corrección y Rehabilitación", "24px")),
      fluidRow(
        column(12, DTOutput("dataTable_Def_dcr"))
          )
        )
      )
    ),
  
      
    
    
    
    
    
    
    #### Tab de la Administración de Tribunales ####
  tabPanel(
    lowercaseTitle("Administración de Tribunales"),
    icon = icon("building-circle-exclamation"),
    tabsetPanel(
      
        #### tab con datos de ley 148 - Violencia Sexual por grupo de edad (OP_148_SoliGrupEdad) ####
        tabPanel(
          lowercaseTitle("Órdenes de protección solicitadas por grupo de edad"),
          
          div(
            class = "dashboard-container",
            
            # GRÁFICA
            div(
              class = "dashboard-card plot-card",
              
              div(
                id = "plot-title",
                uiOutput("plot_title_OP_148_SoliGrupEdad")
              ),
              
              # CONTENEDOR CON SCROLL VERTICAL INDEPENDIENTE
              div(
                id = "scrollable-plot",
                style = paste(
                  "height: calc(100vh - 350px);",
                  "min-height: 350px;",
                  "overflow-y: auto;",
                  "overflow-x: hidden;",
                  "width: 100%;"
                ),
                
                plotlyOutput(
                  "barPlot_OP_148_SoliGrupEdad",
                  height = "auto",
                  width = "100%"
                )
              )
            ),
            
            # FILTROS
            div(
              class = "dashboard-card filters-card",
              
              div(
                class = "filters-row",
                
                # GRUPO DE EDAD
                div(
                  class = "filter-box",
                  
                  createPickerFilter(
                    label = HTML("Seleccione <br> Grupo(s) de Edad:"),
                    choices = OP_148_SoliGrupEdad$Edad,
                    selected = OP_148_SoliGrupEdad$Edad,
                    id = "trib_OP_148_SoliGrupEdad_Edad"
                  )
                ),
                
                # REGIÓN JUDICIAL
                div(
                  class = "filter-box",
                  
                  createPickerFilter_region(
                    label = HTML("Seleccione <br> Región Judicial:"),
                    choices = OP_148_SoliGrupEdad$Región,
                    selected = NULL,
                    id = "trib_OP_148_SoliGrupEdad_Región"
                  )
                ),
                
                # AÑO FISCAL
                div(
                  class = "filter-box",
                  
                  createPickerFilter_añoFiscal(
                    label = HTML("Seleccione <br> Año(s) Fiscal:"),
                    choices = OP_148_SoliGrupEdad$AñoFiscal,
                    selected = OP_148_SoliGrupEdad$AñoFiscal,
                    id = "trib_OP_148_SoliGrupEdad_AñoFiscal"
                  )
                ),
                
                # MOSTRAR DATOS
                div(
                  class = "filter-switch",
                  
                  showDataToggle("showTable_OP_148_SoliGrupEdad")
                )
              )
            ),
            
            # TABLA + INFORMACIÓN
            div(
              class = "bottom-row",
              
              # TABLA DE DATOS
              uiOutput("dataTableUI_OP_148_SoliGrupEdad"),
              
              # COLUMNA DE INFORMACIÓN
              div(
                class = "info-column",
                
                # NOTA IMPORTANTE
                div(
                  class = "info-card",
                  
                  h4(
                    class = "info-card-title",
                    actualizacion_tribunales1
                  ),
                  
                  uiOutput("texto_Solicitadas")
                ),
                
                # FUENTE DE LOS DATOS
                div(
                  class = "source-card",
                  
                  h4(
                    class = "source-card-title",
                    "Fuente de los datos"
                  ),
                  
                  p(
                    tags$a(
                      href = "https://poderjudicial.pr/mision-y-vision-de-la-rama-judicial/",
                      target = "_blank",
                      rel = "noopener noreferrer",
                      "Oficina de Administración de los Tribunales, Directoría de Operaciones, Oficina de Estadísticas",
                      class = "source-link"
                    )
                  )
                )
              )
            )
          )
        ),
        
        #### tab con datos de ley 148 - Violencia Sexual por grupo de edad (OP_Ley148_ex_parteEmitidas) ####
        tabPanel(
          lowercaseTitle("Órdenes de protección ex parte emitidas por delito cometido"),
          
          div(
            class = "dashboard-container",
            
            # GRÁFICA
            div(
              class = "dashboard-card plot-card",
              
              div(
                id = "plot-title",
                uiOutput("plot_title_OP_Ley148_ex_parteEmitidas")
              ),
              
              # CONTENEDOR CON SCROLL VERTICAL INDEPENDIENTE
              div(
                id = "scrollable-plot",
                style = paste(
                  "height: calc(100vh - 350px);",
                  "min-height: 350px;",
                  "overflow-y: auto;",
                  "overflow-x: hidden;",
                  "width: 100%;"
                ),
                
                plotlyOutput(
                  "barPlot_OP_Ley148_ex_parteEmitidas",
                  height = "auto",
                  width = "100%"
                )
              )
            ),
            
            # FILTROS
            div(
              class = "dashboard-card filters-card",
              
              div(
                class = "filters-row",
                
                # DELITO COMETIDO
                div(
                  class = "filter-box",
                  
                  createPickerFilter(
                    label = HTML("Seleccione <br> Delito(s) Cometido:"),
                    choices = OP_Ley148_ex_parteEmitidas$Delito,
                    selected = OP_Ley148_ex_parteEmitidas$Delito,
                    id = "trib_OP_Ley148_ex_parteEmitidas_Delito"
                  )
                ),
                
                # REGIÓN JUDICIAL
                div(
                  class = "filter-box",
                  
                  createPickerFilter_region(
                    label = HTML("Seleccione <br> Región Judicial:"),
                    choices = OP_Ley148_ex_parteEmitidas$Región,
                    selected = NULL,
                    id = "trib_OP_Ley148_ex_parteEmitidas_Región"
                  )
                ),
                
                # AÑO FISCAL
                div(
                  class = "filter-box",
                  
                  createPickerFilter_añoFiscal(
                    label = HTML("Seleccione <br> Año(s) Fiscal:"),
                    choices = OP_Ley148_ex_parteEmitidas$AñoFiscal,
                    selected = OP_Ley148_ex_parteEmitidas$AñoFiscal,
                    id = "trib_OP_Ley148_ex_parteEmitidas_AñoFiscal"
                  )
                ),
                
                # MOSTRAR DATOS
                div(
                  class = "filter-switch",
                  
                  showDataToggle("showTable_OP_Ley148_ex_parteEmitidas")
                )
              )
            ),
            
            # TABLA + INFORMACIÓN
            div(
              class = "bottom-row",
              
              # TABLA DE DATOS
              uiOutput("dataTableUI_OP_Ley148_ex_parteEmitidas"),
              
              # COLUMNA DE INFORMACIÓN
              div(
                class = "info-column",
                
                # NOTA IMPORTANTE
                div(
                  class = "info-card",
                  
                  h4(
                    class = "info-card-title",
                    actualizacion_tribunales2
                  ),
                  
                  uiOutput("texto_exparteEmitidas")
                ),
                
                # FUENTE DE LOS DATOS
                div(
                  class = "source-card",
                  
                  h4(
                    class = "source-card-title",
                    "Fuente de los datos"
                  ),
                  
                  p(
                    tags$a(
                      href = "https://poderjudicial.pr/mision-y-vision-de-la-rama-judicial/",
                      target = "_blank",
                      rel = "noopener noreferrer",
                      "Oficina de Administración de los Tribunales, Directoría de Operaciones, Oficina de Estadísticas",
                      class = "source-link"
                    )
                  )
                )
              )
            )
          )
        ),
        
        
        #### tab con datos de solicitudes de órdenes de protección archivadas (OP_LEY148Archivadas) ####
        tabPanel(
          lowercaseTitle("Órdenes de protección ex parte archivadas por razón y región"),
          
          div(
            class = "dashboard-container",
            
            # GRÁFICA
            div(
              class = "dashboard-card plot-card",
              
              div(
                id = "plot-title",
                uiOutput("plot_title_OP_LEY148Archivadas")
              ),
              
              # CONTENEDOR CON SCROLL VERTICAL INDEPENDIENTE
              div(
                id = "scrollable-plot",
                style = paste(
                  "height: calc(100vh - 350px);",
                  "min-height: 350px;",
                  "overflow-y: auto;",
                  "overflow-x: hidden;",
                  "width: 100%;"
                ),
                
                plotlyOutput(
                  "barPlot_OP_LEY148Archivadas",
                  height = "auto",
                  width = "100%"
                )
              )
            ),
            
            # FILTROS
            div(
              class = "dashboard-card filters-card",
              
              div(
                class = "filters-row",
                
                # RAZÓN DE ARCHIVADO
                div(
                  class = "filter-box",
                  
                  createPickerFilter(
                    label = "Seleccione Razón(s):",
                    choices = OP_LEY148Archivadas$Razón,
                    selected = OP_LEY148Archivadas$Razón,
                    id = "trib_OP_LEY148Archivadas_Razón"
                  )
                ),
                
                # REGIÓN JUDICIAL
                div(
                  class = "filter-box",
                  
                  createPickerFilter_region(
                    label = "Seleccione Distrito(s) Fiscal:",
                    choices = OP_LEY148Archivadas$Región,
                    selected = NULL,
                    id = "trib_OP_LEY148Archivadas_Región"
                  )
                ),
                
                # AÑO FISCAL
                div(
                  class = "filter-box",
                  
                  createPickerFilter_añoFiscal(
                    label = HTML("Seleccione <br> Año(s) Fiscal:"),
                    choices = OP_LEY148Archivadas$AñoFiscal,
                    selected = OP_LEY148Archivadas$AñoFiscal,
                    id = "trib_OP_LEY148Archivadas_AñoFiscal"
                  )
                ),
                
                # MOSTRAR DATOS
                div(
                  class = "filter-switch",
                  
                  showDataToggle("showTable_OP_LEY148Archivadas")
                )
              )
            ),
            
            # TABLA + INFORMACIÓN
            div(
              class = "bottom-row",
              
              # TABLA DE DATOS
              uiOutput("dataTableUI_OP_LEY148Archivadas"),
              
              # COLUMNA DE INFORMACIÓN
              div(
                class = "info-column",
                
                # NOTA IMPORTANTE
                div(
                  class = "info-card",
                  
                  h4(
                    class = "info-card-title",
                    actualizacion_tribunales3
                  ),
                  
                  uiOutput("texto_exparteArchivadas")
                ),
                
                # FUENTE DE LOS DATOS
                div(
                  class = "source-card",
                  
                  h4(
                    class = "source-card-title",
                    "Fuente de los datos"
                  ),
                  
                  p(
                    tags$a(
                      href = "https://poderjudicial.pr/mision-y-vision-de-la-rama-judicial/",
                      target = "_blank",
                      rel = "noopener noreferrer",
                      "Oficina de Administración de los Tribunales, Directoría de Operaciones, Oficina de Estadísticas",
                      class = "source-link"
                    )
                  )
                )
              )
            )
          )
        ),
        
        #### tab con datos de solicitudes de órdenes de protección denegadas (OP_LEY148Denegadas) ####
        tabPanel(
          lowercaseTitle("Órdenes de protección denegadas por razón de denegación y región"),
          
          div(
            class = "dashboard-container",
            
            # GRÁFICA
            div(
              class = "dashboard-card plot-card",
              
              div(
                id = "plot-title",
                uiOutput("plot_title_OP_LEY148Denegadas")
              ),
              
              # CONTENEDOR CON SCROLL VERTICAL INDEPENDIENTE
              div(
                id = "scrollable-plot",
                style = paste(
                  "height: calc(100vh - 350px);",
                  "min-height: 350px;",
                  "overflow-y: auto;",
                  "overflow-x: hidden;",
                  "width: 100%;"
                ),
                
                plotlyOutput(
                  "barPlot_OP_LEY148Denegadas",
                  height = "auto",
                  width = "100%"
                )
              )
            ),
            
            # FILTROS
            div(
              class = "dashboard-card filters-card",
              
              div(
                class = "filters-row",
                
                # RAZÓN DE DENEGACIÓN
                div(
                  class = "filter-box",
                  
                  createPickerFilter(
                    label = "Seleccione Razón(s):",
                    choices = OP_LEY148Denegadas$Razón,
                    selected = OP_LEY148Denegadas$Razón,
                    id = "trib_OP_LEY148Denegadas_Razón"
                  )
                ),
                
                # REGIÓN JUDICIAL
                div(
                  class = "filter-box",
                  
                  createPickerFilter_region(
                    label = "Seleccione Región Judicial:",
                    choices = OP_LEY148Denegadas$Región,
                    selected = NULL,
                    id = "trib_OP_LEY148Denegadas_Región"
                  )
                ),
                
                # AÑO FISCAL
                div(
                  class = "filter-box",
                  
                  createPickerFilter_añoFiscal(
                    label = HTML("Seleccione <br> Año(s) Fiscal:"),
                    choices = OP_LEY148Denegadas$AñoFiscal,
                    selected = OP_LEY148Denegadas$AñoFiscal,
                    id = "trib_OP_LEY148Denegadas_AñoFiscal"
                  )
                ),
                
                # MOSTRAR DATOS
                div(
                  class = "filter-switch",
                  
                  showDataToggle("showTable_OP_LEY148Denegadas")
                )
              )
            ),
            
            # TABLA + INFORMACIÓN
            div(
              class = "bottom-row",
              
              # TABLA DE DATOS
              uiOutput("dataTableUI_OP_LEY148Denegadas"),
              
              # COLUMNA DE INFORMACIÓN
              div(
                class = "info-column",
                
                # NOTA IMPORTANTE
                div(
                  class = "info-card",
                  
                  h4(
                    class = "info-card-title",
                    actualizacion_tribunales4
                  ),
                  
                  uiOutput("texto_Denegadas")
                ),
                
                # FUENTE DE LOS DATOS
                div(
                  class = "source-card",
                  
                  h4(
                    class = "source-card-title",
                    "Fuente de los datos"
                  ),
                  
                  p(
                    tags$a(
                      href = "https://poderjudicial.pr/mision-y-vision-de-la-rama-judicial/",
                      target = "_blank",
                      rel = "noopener noreferrer",
                      "Oficina de Administración de los Tribunales, Directoría de Operaciones, Oficina de Estadísticas",
                      class = "source-link"
                    )
                  )
                )
              )
            )
          )
        ),
        
        #### tab con datos de solicitudes de órdenes de protección finales emitidas (OP_LEY148FinalEmitidas) ####
        tabPanel(
          lowercaseTitle("Órdenes de protección emitidas por delito cometido"),
          
          div(
            class = "dashboard-container",
            
            # GRÁFICA
            div(
              class = "dashboard-card plot-card",
              
              div(
                id = "plot-title",
                uiOutput("plot_title_OP_LEY148FinalEmitidas")
              ),
              
              # CONTENEDOR CON SCROLL VERTICAL INDEPENDIENTE
              div(
                id = "scrollable-plot",
                style = paste(
                  "height: calc(100vh - 350px);",
                  "min-height: 350px;",
                  "overflow-y: auto;",
                  "overflow-x: hidden;",
                  "width: 100%;"
                ),
                
                plotlyOutput(
                  "barPlot_OP_LEY148FinalEmitidas",
                  height = "auto",
                  width = "100%"
                )
              )
            ),
            
            # FILTROS
            div(
              class = "dashboard-card filters-card",
              
              div(
                class = "filters-row",
                
                # DELITO COMETIDO
                div(
                  class = "filter-box",
                  
                  createPickerFilter(
                    label = HTML("Seleccione <br> Delito(s) Cometido:"),
                    choices = OP_LEY148FinalEmitidas$Delito,
                    selected = OP_LEY148FinalEmitidas$Delito,
                    id = "trib_OP_LEY148FinalEmitidas_Delito"
                  )
                ),
                
                # REGIÓN JUDICIAL
                div(
                  class = "filter-box",
                  
                  createPickerFilter_region(
                    label = HTML("Seleccione <br> Región Judicial:"),
                    choices = OP_LEY148FinalEmitidas$Región,
                    selected = NULL,
                    id = "trib_OP_LEY148FinalEmitidas_Región"
                  )
                ),
                
                # AÑO FISCAL
                div(
                  class = "filter-box",
                  
                  createPickerFilter_añoFiscal(
                    label = HTML("Seleccione <br> Año(s) Fiscal:"),
                    choices = OP_LEY148FinalEmitidas$AñoFiscal,
                    selected = OP_LEY148FinalEmitidas$AñoFiscal,
                    id = "trib_OP_LEY148FinalEmitidas_AñoFiscal"
                  )
                ),
                
                # MOSTRAR DATOS
                div(
                  class = "filter-switch",
                  
                  showDataToggle("showTable_OP_LEY148FinalEmitidas")
                )
              )
            ),
            
            # TABLA + INFORMACIÓN
            div(
              class = "bottom-row",
              
              # TABLA DE DATOS
              uiOutput("dataTableUI_OP_LEY148FinalEmitidas"),
              
              # COLUMNA DE INFORMACIÓN
              div(
                class = "info-column",
                
                # NOTA IMPORTANTE
                div(
                  class = "info-card",
                  
                  h4(
                    class = "info-card-title",
                    actualizacion_tribunales5
                  ),
                  
                  uiOutput("texto_FinalEmitidas")
                ),
                
                # FUENTE DE LOS DATOS
                div(
                  class = "source-card",
                  
                  h4(
                    class = "source-card-title",
                    "Fuente de los datos"
                  ),
                  
                  p(
                    tags$a(
                      href = "https://poderjudicial.pr/mision-y-vision-de-la-rama-judicial/",
                      target = "_blank",
                      rel = "noopener noreferrer",
                      "Oficina de Administración de los Tribunales, Directoría de Operaciones, Oficina de Estadísticas",
                      class = "source-link"
                    )
                  )
                )
              )
            )
          )
        ),
        
        #### tab con datos de solicitudes de órdenes de protección finales emitidas (OP_LEY148Genero) ####
        
        tabPanel(
          lowercaseTitle("Órdenes de protección emitidas por parte y sexo"),
          
          div(
            class = "dashboard-container",
            
            # GRÁFICA
            div(
              class = "dashboard-card plot-card",
              
              div(
                id = "plot-title",
                uiOutput("plot_title_OP_LEY148Genero")
              ),
              
              # CONTENEDOR CON SCROLL VERTICAL INDEPENDIENTE
              div(
                id = "scrollable-plot",
                style = paste(
                  "height: calc(100vh - 350px);",
                  "min-height: 350px;",
                  "overflow-y: auto;",
                  "overflow-x: hidden;",
                  "width: 100%;"
                ),
                
                plotlyOutput(
                  "barPlot_OP_LEY148Genero",
                  height = "auto",
                  width = "100%"
                )
              )
            ),
            
            # FILTROS
            div(
              class = "dashboard-card filters-card",
              
              div(
                class = "filters-row",
                
                # FILTRO DE PARTE
                div(
                  class = "filter-box",
                  
                  createPickerFilter(
                    label = "Seleccione Parte(s):",
                    choices = OP_LEY148Genero$Parte,
                    selected = OP_LEY148Genero$Parte,
                    id = "trib_OP_LEY148Genero_Parte"
                  )
                ),
                
                # FILTRO DE SEXO
                div(
                  class = "filter-box",
                  
                  createPickerFilter(
                    label = "Seleccione Sexo:",
                    choices = OP_LEY148Genero$Sexo,
                    selected = OP_LEY148Genero$Sexo,
                    id = "trib_OP_LEY148Genero_Sexo"
                  )
                ),
                
                # FILTRO DE AÑO FISCAL
                div(
                  class = "filter-box",
                  
                  createPickerFilter_añoFiscal(
                    label = HTML("Seleccione <br> Año(s) Fiscal:"),
                    choices = OP_LEY148Genero$AñoFiscal,
                    selected = OP_LEY148Genero$AñoFiscal,
                    id = "trib_OP_LEY148Genero_AñoFiscal"
                  )
                ),
                
                # MOSTRAR TABLA DE DATOS
                div(
                  class = "filter-switch",
                  
                  showDataToggle("showTable_OP_LEY148Genero")
                )
              )
            ),
            
            # TABLA DE DATOS + INFORMACIÓN
            div(
              class = "bottom-row",
              
              # TABLA DE DATOS
              uiOutput("dataTableUI_OP_LEY148Genero"),
              
              # COLUMNA DE INFORMACIÓN
              div(
                class = "info-column",
                
                # NOTA IMPORTANTE
                div(
                  class = "info-card",
                  
                  h4(
                    class = "info-card-title",
                    actualizacion_tribunales6
                  ),
                  
                  p(
                    "Los datos representados en esta gráfica corresponden a
            las órdenes de protección emitidas bajo la Ley 148,
            por sexo, la parte y año fiscal. Los datos para cada año
            fiscal se identifican con el año en que finaliza el mismo,
            por ejemplo, para los datos del año fiscal 2025-2026,
            los datos son presentados como año fiscal 2026."
                  )
                ),
                
                # FUENTE DE LOS DATOS
                div(
                  class = "source-card",
                  
                  h4(
                    class = "source-card-title",
                    "Fuente de los datos"
                  ),
                  
                  p(
                    tags$a(
                      href = "https://poderjudicial.pr/mision-y-vision-de-la-rama-judicial/",
                      target = "_blank",
                      rel = "noopener noreferrer",
                      "Oficina de Administración de los Tribunales, Directoría de Operaciones, Oficina de Estadísticas",
                      class = "source-link"
                    )
                  )
                )
              )
            )
          )
        ),
        
        
        #### tab con datos de Movimiento de Casos Criminales de Violencia Doméstica (tribCasosCrim) ####
        tabPanel(
          lowercaseTitle("Movimiento de casos criminales en Tribunal de Primera Instancia por Ley 54"),
          
          div(
            class = "dashboard-container",
            
            # GRÁFICA
            div(
              class = "dashboard-card plot-card",
              
              div(
                id = "plot-title",
                uiOutput("plot_title_tribCasosCrim")
              ),
              
              # CONTENEDOR CON SCROLL VERTICAL INDEPENDIENTE
              div(
                id = "scrollable-plot",
                style = paste(
                  "height: calc(100vh - 350px);",
                  "min-height: 350px;",
                  "overflow-y: auto;",
                  "overflow-x: hidden;",
                  "width: 100%;"
                ),
                
                plotlyOutput(
                  "barPlot_tribCasosCrim",
                  height = "auto",
                  width = "100%"
                )
              )
            ),
            
            # FILTROS
            div(
              class = "dashboard-card filters-card",
              
              div(
                class = "filters-row",
                
                # FILTRO DE DELITO
                div(
                  class = "filter-box",
                  
                  createPickerFilter(
                    label = "Seleccione Delito(s):",
                    choices = tribCasosCrim$Delito,
                    selected = tribCasosCrim$Delito,
                    id = "trib_tribCasosCrim_Delito"
                  )
                ),
                
                # FILTRO DE ESTADO DEL CASO
                div(
                  class = "filter-box",
                  
                  createPickerFilter(
                    label = "Seleccione Estado del Caso:",
                    choices = tribCasosCrim$Casos,
                    selected = tribCasosCrim$Casos[1],
                    id = "trib_tribCasosCrim_Casos"
                  )
                ),
                
                # FILTRO DE AÑO FISCAL
                div(
                  class = "filter-box",
                  
                  createPickerFilter_añoFiscal(
                    label = HTML("Seleccione <br> Año(s) Fiscal:"),
                    choices = tribCasosCrim$AñoFiscal,
                    selected = tribCasosCrim$AñoFiscal,
                    id = "trib_tribCasosCrim_AñoFiscal"
                  )
                ),
                
                # MOSTRAR TABLA DE DATOS
                div(
                  class = "filter-switch",
                  
                  showDataToggle("showTable_tribCasosCrim")
                )
              )
            ),
            
            # TABLA DE DATOS + INFORMACIÓN
            div(
              class = "bottom-row",
              
              # TABLA DE DATOS
              uiOutput("dataTableUI_tribCasosCrim"),
              
              # COLUMNA DE INFORMACIÓN
              div(
                class = "info-column",
                
                # NOTA IMPORTANTE
                div(
                  class = "info-card",
                  
                  h4(
                    class = "info-card-title",
                    actualizacion_tribunales7
                  ),
                  
                  p(
                    "Los datos representados en esta gráfica corresponden al
            movimiento de casos criminales de violencia doméstica en 
            el Tribunal de Primera Instancia según la Ley Núm. 54, 
            por delito cometido y año fiscal. Los datos para cada año 
            fiscal se identifican con el año en que finaliza el mismo,
            por ejemplo, para los datos del año fiscal 2025-2026, 
            los datos son presentados como año fiscal 2026. Los datos 
            del 2026 son preliminares."
                  )
                ),
                
                # FUENTE DE LOS DATOS
                div(
                  class = "source-card",
                  
                  h4(
                    class = "source-card-title",
                    "Fuente de los datos"
                  ),
                  
                  p(
                    tags$a(
                      href = "https://poderjudicial.pr/mision-y-vision-de-la-rama-judicial/",
                      target = "_blank",
                      rel = "noopener noreferrer",
                      "Oficina de Administración de los Tribunales, Directoría de Operaciones, Oficina de Estadísticas",
                      class = "source-link"
                    )
                  )
                )
              )
            )
          )
        ),
        
        
        
        #### tab de Publicaciones del Departamento de Correccion ####
        # tabPanel(
        #   lowercaseTitle("Publicaciones"),
        #   br(), br(),
        #   
        #   sidebarLayout(
        #     sidebarPanel(
        #       style = "display: flex; flex-direction: column; align-items: center;",
        #       
        #       # Radio buttons
        #       div(
        #         style = "width: 100%; margin-bottom: 20px;",
        #         h4("Seleccione el tipo de contenido:"),
        #         radioButtons(
        #           inputId = "trib_view_option",
        #           label = NULL,
        #           choices = c("Publicaciones", "Dashboard de la Agencia"),
        #           selected = "Publicaciones",
        #           inline = FALSE
        #         )
        #       )
        #     ),
        #     
        #     mainPanel(
        #       style = "height: 100%; padding-bottom: 10px;",
        #       uiOutput("trib_view_content")
        #     )
        #   )
        # ),
        #### tab de Definiciones y Metadatos ####
        tabPanel(
          lowercaseTitle("Definiciones y Metadatos"),
          br(),
          tags$ul(style = "list-style-type: none; text-align: center;",
                  sectionTitle("Administración de Tribunales", "24px")),
          fluidRow(
            column(12, DTOutput("dataTable_Def_trib"))
          )
        )
      )
    ),
  
  
  
  
  
    #### Tab del Instituto de Ciencias Forenses ####
       #### tab con datos de Tendencia Anual de SAFE Kits por Estado de Querella ####
  tabPanel(
    lowercaseTitle("Instituto de Ciencias Forenses"),
    icon = icon("building-circle-exclamation"),
    tabsetPanel(

      tabPanel(
        lowercaseTitle("Tendencia de SAKs Kits por estatus"),
        
        div(
          class = "dashboard-container",
          
          # GRÁFICA
          div(
            class = "dashboard-card plot-card",
            
            div(
              id = "plot-title",
              uiOutput("plot_title_safekitsDF")
            ),
            
            div(
              plotlyOutput(
                "barPlot_safekitsDF",
                width = "100%"
              )
            )
          ),
          
          # FILTROS
          div(
            class = "dashboard-card filters-card",
            
            div(
              class = "filters-row",
              
              # ESTADO DE QUERELLA
              div(
                class = "filter-box",
                
                createPickerFilter(
                  label = HTML("Seleccione<br>Estado de Querella:"),
                  choices = safekitsDF$Kits,
                  selected = safekitsDF$Kits,
                  id = "icf_safekitsDF_Kits"
                )
              ),
              
              # AÑO
              div(
                class = "filter-box",
                
                createPickerFilter(
                  label = "Seleccione Año(s):",
                  choices = safekitsDF$Año,
                  selected = safekitsDF$Año,
                  id = "icf_safekitsDF_Año"
                )
              ),
              
              # MOSTRAR DATOS
              div(
                class = "filter-switch",
                
                showDataToggle("showTable_safekitsDF")
              )
            )
          ),
          
          # TABLA + INFORMACIÓN
          div(
            class = "bottom-row",
            
            # TABLA DE DATOS
            uiOutput("dataTableUI_safekitsDF"),
            
            # INFORMACIÓN
            div(
              class = "info-column",
              
              # NOTA IMPORTANTE
              div(
                class = "info-card",
                
                h4(
                  class = "info-card-title",
                  actualizacion_icf1
                ),
                
                p(
                  "Los datos representados en esta gráfica corresponden a la
                tendencia del equipo de recolecta de evidencia de los
                SAKs Kits en casos de violencia sexual, según el estado de
                querella, desde el año 2019 al 2026. Los datos para el 2026 son preliminares
                hasta el mes de octubre."
                )
              ),
              
              # FUENTE DE LOS DATOS
              div(
                class = "source-card",
                
                h4(
                  class = "source-card-title",
                  "Fuente de los datos"
                ),
                
                p(
                  tags$a(
                    href = "https://www.icf.pr.gov/",
                    target = "_blank",
                    rel = "noopener noreferrer",
                    "Instituto de Ciencias Forenses de Puerto Rico",
                    class = "source-link"
                  )
                )
              )
            )
          )
        )
      ),

  
      
      #### tab con datos de Tendencia Anual de SAFE Kits por Estado de Querella (Edades) ####
      
      tabPanel(
        lowercaseTitle("Tendencia de SAKs Kits por categoría de edad"),
        
        div(
          class = "dashboard-container",
          
          # GRÁFICA
          div(
            class = "dashboard-card plot-card",
            
            div(
              id = "plot-title",
              uiOutput("plot_title_safekitsDF_edades")
            ),
            
            div(
              plotlyOutput(
                "barPlot_safekitsDF_edades",
                width = "100%"
              )
            )
          ),
          
          # FILTROS
          div(
            class = "dashboard-card filters-card",
            
            div(
              class = "filters-row",
              
              # CATEGORÍA
              div(
                class = "filter-box",
                
                createPickerFilter(
                  label = HTML("Seleccione<br>Categoría:"),
                  choices = safekitsDF_edades$Categoria,
                  selected = safekitsDF_edades$Categoria,
                  id = "icf_safekitsDF_edades_Categoria"
                )
              ),
              
              # AÑO
              div(
                class = "filter-box",
                
                createPickerFilter(
                  label = "Seleccione Año(s):",
                  choices = safekitsDF_edades$Año,
                  selected = safekitsDF_edades$Año,
                  id = "icf_safekitsDF_edades_Año"
                )
              ),
              
              # MOSTRAR DATOS
              div(
                class = "filter-switch",
                
                showDataToggle("showTable_safekitsDF_edades")
              )
            )
          ),
          
          # TABLA + INFORMACIÓN
          div(
            class = "bottom-row",
            
            # TABLA DE DATOS
            uiOutput("dataTableUI_safekitsDF_edades"),
            
            # INFORMACIÓN
            div(
              class = "info-column",
              
              # NOTA IMPORTANTE
              div(
                class = "info-card",
                
                h4(
                  class = "info-card-title",
                  actualizacion_icf2
                ),
                
                p(
                  "Los datos representados en esta gráfica corresponden a la
            tendencia del equipo de recolecta de evidencia de los
            SAKs Kits en casos de violencia sexual para aquellos casos
            con querellas, según la clasificación del individuo
            (menor de edad o mayor de edad), desde el año 2019 al 2026.
            Los datos para el 2026 son preliminares hasta el mes de octubre."
                )
              ),
              
              # FUENTE DE LOS DATOS
              div(
                class = "source-card",
                
                h4(
                  class = "source-card-title",
                  "Fuente de los datos"
                ),
                
                p(
                  tags$a(
                    href = "https://www.icf.pr.gov/",
                    target = "_blank",
                    rel = "noopener noreferrer",
                    "Instituto de Ciencias Forenses de Puerto Rico",
                    class = "source-link"
                  )
                )
              )
            )
          )
        )
      ),
      
      #### tab con datos de Total de kits de agresión sexual analizados ####
    
      tabPanel(
        lowercaseTitle("Kits de agresión sexual analizados"),
        
        div(
          class = "dashboard-container",
          
          # GRÁFICA
          div(
            class = "dashboard-card plot-card",
            
            div(
              id = "plot-title",
              uiOutput("plot_title_safekitsDF_analizados")
            ),
            
            div(
              plotlyOutput(
                "barPlot_safekitsDF_analizados",
                width = "100%"
              )
            )
          ),
          
          # FILTROS
          div(
            class = "dashboard-card filters-card",
            
            div(
              class = "filters-row",
              
              # LABORATORIO
              div(
                class = "filter-box",
                
                createPickerFilter(
                  label = HTML("Seleccione<br>Laboratorio(s):"),
                  choices = safekitsDF_analizados$Laboratorio,
                  selected = safekitsDF_analizados$Laboratorio,
                  id = "icf_safekitsDF_analizados_Laboratorio"
                )
              ),
              
              # AÑO
              div(
                class = "filter-box",
                
                createPickerFilter(
                  label = "Seleccione Año(s):",
                  choices = safekitsDF_analizados$Año,
                  selected = safekitsDF_analizados$Año,
                  id = "icf_safekitsDF_analizados_Año"
                )
              ),
              
              # MOSTRAR DATOS
              div(
                class = "filter-switch",
                
                showDataToggle("showTable_safekitsDF_analizados")
              )
            )
          ),
          
          # TABLA + INFORMACIÓN
          div(
            class = "bottom-row",
            
            # TABLA DE DATOS
            uiOutput("dataTableUI_safekitsDF_analizados"),
            
            # INFORMACIÓN
            div(
              class = "info-column",
              
              # NOTA IMPORTANTE
              div(
                class = "info-card",
                
                h4(
                  class = "info-card-title",
                  actualizacion_icf3
                ),
                
                p(
                  "Los datos representados en esta gráfica corresponden al
            número de kits de agresión sexual que han sido analizados
            desde el año 2021 al 2026. Los datos para el 2026 son preliminares
                hasta el mes de octubre."
                )
              ),
              
              # FUENTE DE LOS DATOS
              div(
                class = "source-card",
                
                h4(
                  class = "source-card-title",
                  "Fuente de los datos"
                ),
                
                p(
                  tags$a(
                    href = "https://www.icf.pr.gov/",
                    target = "_blank",
                    rel = "noopener noreferrer",
                    "Instituto de Ciencias Forenses de Puerto Rico",
                    class = "source-link"
                  )
                )
              )
            )
          )
        )
      ),
      
      #### tab con datos del mapa SAFE Kits recibidos por region (mapa_icf) ####
      
      tabPanel(
        lowercaseTitle("Mapas de SAKs Kits recibidos por región policiaca"),
        
        div(
          class = "dashboard-container",
          
          # MAPA
          div(
            class = "maps-card",
            
            div(
              class = "plot-title",
              uiOutput("plot_title_mapaICF")
            ),
            
            div(
              class = "map-section",
              
              leafletOutput(
                "map_mapaICF",
                height = "450px",
                width = "100%"
              )
            )
          ),
          
          # FILTROS
          div(
            class = "dashboard-card filters-card",
            
            div(
              class = "filters-row",
              
              # AÑO
              div(
                class = "filter-box",
                
                selectInput(
                  "select_mapaICF_año",
                  "Seleccione Año:",
                  choices = levels(mapa_icf$Año),
                  selected = "2026"
                )
              ),
              
              # MOSTRAR DATOS
              div(
                class = "filter-switch",
                
                showDataToggle("showTable_mapaICF")
              )
            )
          ),
          
          # TABLA + INFORMACIÓN
          div(
            class = "bottom-row",
            
            # TABLA DE DATOS
            uiOutput("dataTableUI_mapaICF"),
            
            # INFORMACIÓN
            div(
              class = "info-column",
              
              # NOTA IMPORTANTE
              div(
                class = "info-card",
                
                h4(
                  class = "info-card-title",
                  actualizacion_icf4
                ),
                
                p(
                  "Los datos representados en este mapa corresponden al
            número de kits recibidos por región policiaca
            desde el 2021 al 2026. Los datos para el 2026 son preliminares
                hasta el mes de octubre."
                )
              ),
              
              # FUENTE DE LOS DATOS
              div(
                class = "source-card",
                
                h4(
                  class = "source-card-title",
                  "Fuente de los datos"
                ),
                
                p(
                  tags$a(
                    href = "https://www.icf.pr.gov/",
                    target = "_blank",
                    rel = "noopener noreferrer",
                    "Instituto de Ciencias Forenses de Puerto Rico",
                    class = "source-link"
                  )
                )
              )
            )
          )
        )
      ),
      
      #### tab de Publicaciones del ICF ####
      # tabPanel(
      #   lowercaseTitle("Publicaciones"),
      #   br(), br(),
      #   
      #   sidebarLayout(
      #     sidebarPanel(
      #       style = "display: flex; flex-direction: column; align-items: center;",
      #       
      #       # Radio buttons
      #       div(
      #         style = "width: 100%; margin-bottom: 20px;",
      #         h4("Seleccione el tipo de contenido:"),
      #         radioButtons(
      #           inputId = "cavv_view_option",
      #           label = NULL,
      #           choices = c("Publicaciones", "Dashboard de la Agencia"),
      #           selected = "Publicaciones",
      #           inline = FALSE
      #         )
      #       )
      #     ),
      #     
      #     mainPanel( 
      #       style = "height: 100%; padding-bottom: 10px;",
      #       uiOutput("cavv_view_content")
      #     )
      #   )
      # ),
      
      
       #### tab de Definiciones y Metadatos ####
      tabPanel(
        lowercaseTitle("Definiciones y Metadatos"),
        br(),
        tags$ul(style = "list-style-type: none; text-align: center;",
                sectionTitle("Instituto de Ciencias Forenses", "24px")),
        fluidRow(
          column(12, DTOutput("dataTable_Def_icf"))
        )
      )
    )    
  ),
      
  
  
  
  
  
    #### Tab Infografias ####
      # tabPanel(
      #   lowercaseTitle("Infografías"),
      #   icon = icon("info-circle"),
      #   
      #   tabsetPanel(
      #     tabPanel(
      #       lowercaseTitle("Infografías"),
      #       
      #       div(
      #         class = "publicaciones-container",
      #         uiOutput("publicaciones_view_content")
      #       )
      #     )
      #   )
      # ),
  
  
  
    #### Tab Acerca del Dashboard ####
    tabPanel(
      lowercaseTitle("Acerca"),
      icon = icon("info-circle"),
      tabsetPanel(
        
        # # tab de los autores del proyecto
        # tabPanel(
        #   lowercaseTitle("Autores"),
        #   div(
        #     authorTag(
        #       nombre = 'Génesis N. Pérez González',
        #       email = 'genesis.perez@estadisticas.pr',
        #       puesto = 'Programadora Estadística',
        #       grados = c(
        #         'BS Ciencia de Datos, Universidad de Puerto Rico Humacao',
        #         'BS Matemáticas Computacionales, Universidad de Puerto Rico Humacao'
        #       )
        #     ),
        #     
        #     authorTag(
        #       nombre = 'Félix A. Báez Santiago',
        #       email = 'felix.baez@estadisticas.pr',
        #       puesto = 'Programador Estadístico',
        #       grados = 'BS Ciencia de Datos, Iowa State University'
        #     ),
        #     
        #     authorTag(
        #       nombre = 'Orlando Hernández',
        #       email = 'orlando.hernandez@estadisticas.pr',
        #       puesto = 'Asistente de Proyectos Estadísticos',
        #       grados = 'BBA Contabilidad y Estadísticas, Universidad de Puerto Rico Rio Piedras'
        #     ),
        #     
        #     authorTag(
        #       nombre = 'Aisha M. Cruz De Jesús',
        #       email = 'aisha.cruz@estadisticas.pr',
        #       puesto = 'Programadora Estadística',
        #       grados = 'BS Ciencias de Computos, Universidad de Puerto Rico Arecibo'
        #     ),
        #     
        #     authorTag(
        #       nombre = 'Manuel Mangual Martínez',
        #       email = 'manuel.mangual@estadisticas.pr',
        #       puesto = 'Gerente de Proyectos: Prevención, Apoyo, Rescate y Educación de la Violencia de Género',
        #       grados = c('MS Investigación y Evaluación de la Salud, Universidad de Puerto Rico',
        #                  'BS Biología, Universidad de Puerto Rico')
        #     ),
        #     
        #     authorTag(
        #       nombre = 'Frankie Rodríguez Rivera',
        #       email = 'frankie.rodriguez@estadisticas.pr',
        #       puesto = 'Analista de Datos',
        #       grados = c('MS Administración de Agencias Públicas, Universidad del Turabo',
        #                  'BS Trabajo Social, Universidad Interamericana')
        #     ),
        #     
        #     authorTag(
        #       nombre = 'Mariluz Bezares Salinas',
        #       email = 'mariluz.bezares@estadisticas.pr',
        #       puesto = 'Gerente de Proyectos Estadísticos',
        #       grados = c('MS Ciencias en Demografía, Universidad de Puerto Rico',
        #                  'BA Ciencias Sociales - Geografía, Universidad de Puerto Rico')
        #     ),
        #     
        #     authorTag(
        #       nombre = 'Raúl Figueroa Rodríguez',
        #       email = 'raul.figueroa@estadisticas.pr',
        #       puesto = 'Analista de Datos: Proyectos de Prevención, Apoyo, Rescate y Educación de la Violencia de Género',
        #       grados = c('MS Demografía, Universidad de Puerto Rico',
        #                  'BS Ciencias Naturales, Universidad de Puerto Rico')
        #     ),
        #     
        #     authorTag(
        #       nombre = 'Dr. Orville M. Disdier Flores',
        #       email = 'orville.disdier@estadisticas.pr',
        #       puesto = 'Director Ejecutivo',
        #       grados = c(
        #         'Ed.D Liderazgo Educativo, Universidad del Turabo',
        #         'MS Epidemiología, Universidad de Puerto Rico',
        #         'BS Ciencias Naturales, Universidad de Puerto Rico'
        #       )
        #     ), 
        #   )
        #   ),
        
        
        
        
        # =========================================================
        # TAB: EQUIPO DE TRABAJO
        # =========================================================
        
        tabPanel(
          lowercaseTitle("Autores"),
          
          div(
            style = "
      width: 100%;
      max-width: 1500px;
      margin: 0 auto;
      padding: 30px 20px;
    ",
            
            # =====================================================
            # ENCABEZADO
            # =====================================================
            
            div(
              style = "
        text-align: center;
        margin-bottom: 40px;
        padding: 25px 15px;
      ",
              
              h2(
                "Equipo de trabajo",
                style = "
          color: #245B70;
          font-size: 30px;
          font-weight: 700;
          margin-bottom: 15px;
        "
              ),
              
              p(
                "Profesionales responsables del desarrollo, programación,
        análisis y coordinación del proyecto de Estadísticas de
        Violencia de Género en Puerto Rico.",
                style = "
          color: #667781;
          font-size: 16px;
          max-width: 850px;
          margin: 0 auto;
          line-height: 1.7;
        "
              )
            ),
            
            # =====================================================
            # EQUIPO ACTUAL
            # =====================================================
            
            h3(
              "Equipo actual",
              style = "
        color: #245B70;
        font-size: 23px;
        font-weight: 700;
        border-bottom: 3px solid #1FA8B5;
        padding-bottom: 12px;
        margin-bottom: 25px;
      "
            ),
            
            fluidRow(
              
              # ---------------------------------------------------
              # GÉNESIS N. PÉREZ GONZÁLEZ
              # ---------------------------------------------------
              
              column(
                width = 4,
                
                div(
                  class = "panel panel-default",
                  style = "
            border-radius: 12px;
            overflow: hidden;
            border: 1px solid #E1E8EC;
            box-shadow: 0 3px 12px rgba(35,65,80,0.08);
            min-height: 290px;
          ",
                  
                  div(
                    style = "
              background: #1FA8B5;
              padding: 18px;
              color: white;
            ",
                    
                    h4(
                      "Génesis N. Pérez González",
                      style = "font-weight: 700; margin: 0;"
                    ),
                    
                    p(
                      "Programadora Estadística",
                      style = "margin: 8px 0 0; font-size: 14px;"
                    )
                  ),
                  
                  div(
                    style = "padding: 20px;",
                    
                    p(
                      strong("Preparación académica"),
                      style = "color: #245B70;"
                    ),
                    
                    tags$ul(
                      tags$li("BS Ciencia de Datos, Universidad de Puerto Rico en Humacao"),
                      tags$li("BS Matemáticas Computacionales, Universidad de Puerto Rico en Humacao"),
                      style = "padding-left: 20px; line-height: 1.7;"
                    ),
                    
                    tags$hr(style = "border-top: 1px solid #E1E8EC; margin: 15px 0;"),
                    
                    p(
                      strong("Correo electrónico"),
                      style = "color: #245B70; margin-bottom: 5px;"
                    ),
                    
                    tags$a(
                      href = "mailto:genesis.perez@estadisticas.pr",
                      "genesis.perez@estadisticas.pr",
                      style = "color: #1FA8B5; text-decoration: none; font-size: 14px;"
                    )
                    
                  )
                )
              ),
              
              # ---------------------------------------------------
              # AISHA M. CRUZ DE JESÚS
              # ---------------------------------------------------
              
              column(
                width = 4,
                
                div(
                  class = "panel panel-default",
                  style = "
            border-radius: 12px;
            overflow: hidden;
            border: 1px solid #E1E8EC;
            box-shadow: 0 3px 12px rgba(35,65,80,0.08);
            min-height: 290px;
          ",
                  
                  div(
                    style = "
              background: #1FA8B5;
              padding: 18px;
              color: white;
            ",
                    
                    h4(
                      "Aisha M. Cruz De Jesús",
                      style = "font-weight: 700; margin: 0;"
                    ),
                    
                    p(
                      "Programadora Estadística",
                      style = "margin: 8px 0 0; font-size: 14px;"
                    )
                  ),
                  
                  div(
                    style = "padding: 20px;",
                    
                    p(
                      strong("Preparación académica"),
                      style = "color: #245B70;"
                    ),
                    
                    tags$ul(
                      tags$li("BS Ciencias de Computación, Universidad de Puerto Rico en Arecibo"),
                      style = "padding-left: 20px; line-height: 1.7;"
                    ),
                    
                    tags$hr(style = "border-top: 1px solid #E1E8EC; margin: 15px 0;"),
                    
                    p(
                      strong("Correo electrónico"),
                      style = "color: #245B70; margin-bottom: 5px;"
                    ),
                    
                    tags$a(
                      href = "mailto:aisha.cruz@estadisticas.pr",
                      "aisha.cruz@estadisticas.pr",
                      style = "color: #1FA8B5; text-decoration: none; font-size: 14px;"
                    )
                  )
                )
              ),
              
              # ---------------------------------------------------
              # NORBERTO TOLEDO
              # ---------------------------------------------------
              
              column(
                width = 4,
                div(
                  class = "panel panel-default",
                  style = "
                            border-radius: 12px;
                            overflow: hidden;
                            border: 1px solid #E1E8EC;
                            box-shadow: 0 3px 12px rgba(35,65,80,0.08);
                            min-height: 290px;
                          ",
                  div(
                    style = "background: #1FA8B5; padding: 18px; color: white;",
                    h4(
                      "Norberto Toledo",
                      style = "font-weight: 700; margin: 0;"
                    ),
                    p(
                      "Analista de Datos",
                      style = "margin: 6px 0 0 0; font-size: 14px;"
                    )
                  ),
                  div(
                    style = "padding: 20px;",
                    h5(
                      "Educación",
                      style = "color: #245B70; font-weight: 700; margin-top: 0;"
                    ),
                    tags$ul(
                      tags$li("BS Biología General, Universidad de Puerto Rico en Cayey"),
                      tags$li("MS Bioestadística, Universidad de Puerto Rico Recinto de Ciencias Médicas"),
                      style = "padding-left: 20px; line-height: 1.7;"
                    ),
                    
                    tags$hr(style = "border-top: 1px solid #E1E8EC; margin: 15px 0;"),
                    
                    p(
                      strong("Correo electrónico"),
                      style = "color: #245B70; margin-bottom: 5px;"
                    ),
                    
                    tags$a(
                      href = "mailto:norberto.toledo@estadisticas.pr",
                      "norberto.toledo@estadisticas.pr",
                      style = "color: #1FA8B5; text-decoration: none; font-size: 14px;"
                    )
                    
                  )
                )
              )
            ),
            
            fluidRow(
              
              # ---------------------------------------------------
              # MARILUZ BEZARES SALINAS
              # ---------------------------------------------------
              
              column(
                width = 4,
                
                div(
                  class = "panel panel-default",
                  style = "
            border-radius: 12px;
            overflow: hidden;
            border: 1px solid #E1E8EC;
            box-shadow: 0 3px 12px rgba(35,65,80,0.08);
            min-height: 290px;
          ",
                  
                  div(
                    style = "
              background: #245B70;
              padding: 18px;
              color: white;
            ",
                    
                    h4(
                      "Mariluz Bezares Salinas",
                      style = "font-weight: 700; margin: 0;"
                    ),
                    
                    p(
                      "Gerente de Proyectos Estadísticos",
                      style = "margin: 8px 0 0; font-size: 14px;"
                    )
                  ),
                  
                  div(
                    style = "padding: 20px;",
                    
                    p(
                      strong("Preparación académica"),
                      style = "color: #245B70;"
                    ),
                    
                    tags$ul(
                      tags$li("MS Ciencias en Demografía, Universidad de Puerto Rico"),
                      tags$li("BA Ciencias Sociales - Geografía, Universidad de Puerto Rico"),
                      style = "padding-left: 20px; line-height: 1.7;"
                    ),
                    
                    tags$hr(style = "border-top: 1px solid #E1E8EC; margin: 15px 0;"),
                    
                    p(
                      strong("Correo electrónico"),
                      style = "color: #245B70; margin-bottom: 5px;"
                    ),
                    
                    tags$a(
                      href = "mailto:mariluz.bezares@estadisticas.pr",
                      "mariluz.bezares@estadisticas.pr",
                      style = "color: #1FA8B5; text-decoration: none; font-size: 14px;"
                    )
                    
                  )
                )
              ),
              
              # ---------------------------------------------------
              # DR. ORVILLE M. DISDIER FLORES
              # ---------------------------------------------------
              
              column(
                width = 4,
                
                div(
                  class = "panel panel-default",
                  style = "
            border-radius: 12px;
            overflow: hidden;
            border: 1px solid #E1E8EC;
            box-shadow: 0 3px 12px rgba(35,65,80,0.08);
            min-height: 290px;
          ",
                  
                  div(
                    style = "
              background: #245B70;
              padding: 18px;
              color: white;
            ",
                    
                    h4(
                      "Dr. Orville M. Disdier Flores",
                      style = "font-weight: 700; margin: 0;"
                    ),
                    
                    p(
                      "Director Ejecutivo",
                      style = "margin: 8px 0 0; font-size: 14px;"
                    )
                  ),
                  
                  div(
                    style = "padding: 20px;",
                    
                    p(
                      strong("Preparación académica"),
                      style = "color: #245B70;"
                    ),
                    
                    tags$ul(
                      tags$li("Ed.D Liderazgo Educativo, Universidad del Turabo"),
                      tags$li("MS Epidemiología, Universidad de Puerto Rico"),
                      tags$li("BS Ciencias Naturales, Universidad de Puerto Rico"),
                      style = "padding-left: 20px; line-height: 1.7;"
                    ),
                    
                    tags$hr(style = "border-top: 1px solid #E1E8EC; margin: 15px 0;"),
                    
                    p(
                      strong("Correo electrónico"),
                      style = "color: #245B70; margin-bottom: 5px;"
                    ),
                    
                    tags$a(
                      href = "mailto:orville.disdier@estadisticas.pr",
                      "orville.disdier@estadisticas.pr",
                      style = "color: #1FA8B5; text-decoration: none; font-size: 14px;"
                    )
                    
                  )
                )
              )
            ),
            
            # =====================================================
            # COLABORADORES ANTERIORES
            # =====================================================
            
            div(
              style = "
                        margin-top: 45px;
                        padding: 25px;
                        padding-top: 35px;
                        background: #F3F7F9;
                        border-left: 5px solid #E96B35;
                        border-radius: 10px;
                      ",
              
              h3(
                "Colaboradores adicionales",
                style = "
                        color: #245B70;
                        font-size: 22px;
                        font-weight: 700;
                        margin-top: 0;
                        margin-bottom: 25px;
                      "
                                ),
                                
              # Primera fila: tres colaboradores
              fluidRow(
                column(
                  width = 4,
                  p(
                    strong("Manuel Mangual Martínez"),
                    style = "margin: 0; padding: 12px; background: white; border-radius: 8px; text-align: center;"
                  )
                ),
                column(
                  width = 4,
                  p(
                    strong("Orlando Hernández"),
                    style = "margin: 0; padding: 12px; background: white; border-radius: 8px; text-align: center;"
                  )
                ),
                column(
                  width = 4,
                  p(
                    strong("Frankie Rodríguez Rivera"),
                    style = "margin: 0; padding: 12px; background: white; border-radius: 8px; text-align: center;"
                  )
                )
              ),
              
              # Segunda fila: dos colaboradores centrados
              fluidRow(
                column(width = 2),
                column(
                  width = 4,
                  p(
                    strong("Félix A. Báez Santiago"),
                    style = "margin: 0; margin-top:10px; padding: 12px; background: white; border-radius: 8px; text-align: center;"
                  )
                ),
                column(
                  width = 4,
                  p(
                    strong("Raúl Figueroa Rodríguez"),
                    style = "margin: 0; margin-top:10px; padding: 12px; background: white; border-radius: 8px; text-align: center;"
                  )
                ),
                column(width = 2)
              )
            )
          )
        ),
        
        
        # tab de la información de contacto del Proyecto
        tabPanel(
          lowercaseTitle("Contacto"),
          mainPanel(
            fluidRow(
              # Columna 1: Información de contacto y redes sociales
              column(6,
                     class = "contact-column",
                     style = "padding-left: 30px; padding-top: 30px;",
                     br(),
                     h3(strong("Instituto De Estadísticas De Puerto Rico")),
                     br(),
                     h4(
                       a(
                         href = "https://www.google.com/maps/place/Instituto+de+Estad%C3%ADsticas+de+Puerto+Rico/@18.4279999,-66.056444,17.5z/data=!4m5!3m4!1s0x8c0368a432af0b3d:0x274ac1c656b89f89!8m2!3d18.4275192!4d-66.0562994",
                         'Postal: P.O. Box 195484 | San Juan, PR 00919-5484'
                       )
                     ),
                     h4(a(href="tel:787-819-0730", 'Tel: (787) 819-0730')),
                     h4(a(href = "mailto:preguntas@estadisticas.pr", 'Email: preguntas@estadisticas.pr')),
                     h4('Horario de Oficina: lunes a viernes, 8:00 am a 4:30 pm'),
                     br(),
                     a(href='https://www.facebook.com/estadisticas.pr',
                       icon("facebook","fa-2x")),
                     a(href='https://www.instagram.com/institutodeestadisticas/',
                       icon('instagram','fa-2x')),
                     a(href="https://twitter.com/EstadisticasPR",
                       icon('twitter','fa-2x')),
                     a(href="https://www.youtube.com/channel/UCIZggRtE5KK0z9D39FGZtyQ",
                       icon('youtube','fa-2x'))),
              
              # Columna 2: Primera imagen
              column(3,
                     class = "image-column",  # Clase para aplicar estilos personalizados
                     br(),
                     a(img(src = 'imagenes/IEPRlocal.png', height = 300),
                       href = "https://www.google.com/maps/place/Instituto+de+Estad%C3%ADsticas+de+Puerto+Rico/@18.4279999,-66.056444,17.5z/data=!4m5!3m4!1s0x8c0368a432af0b3d:0x274ac1c656b89f89!8m2!3d18.4275192!4d-66.0562994"),
                     style = "padding-left: 50px; padding-top: 60px; text-align: center;"),
              
              # Columna 3: Segunda imagen
              column(3,
                     class = "image-column",  # Clase para aplicar estilos personalizados
                     br(),
                     a(img(src='imagenes/IEPRmap.png', height=300),
                       href='https://www.google.com/maps/place/Instituto+de+Estad%C3%ADsticas+de+Puerto+Rico/@18.4279999,-66.056444,17.5z/data=!4m5!3m4!1s0x8c0368a432af0b3d:0x274ac1c656b89f89!8m2!3d18.4275192!4d-66.0562994'),
                     style = "padding-left: 110px; padding-top: 60px; text-align: center;")
            )
          ),
          
          # Estilos CSS personalizados para ajustar la disposición de las imágenes
          tags$style(HTML('
    /* Ajustes para columnas de imágenes y contenido en pantallas grandes */
    .image-column, .contact-column {
      flex: 1;
      text-align: left;
    }

    /* Ajustes para pantallas de tamaño mediano (tabletas) */
    @media (max-width: 900px) {
      .image-column, .contact-column {
        flex: 100%;       /* Cambiar cada columna a ocupar el 100% */
        padding: 10px;    /* Espaciado adicional para evitar solapamiento */
        text-align: center;  /* Centrar el texto y las imágenes */
      }
      .image-column img {
        width: 90%;   /* Redimensionar imágenes para que se ajusten en pantallas medianas */
        height: auto;  /* Mantener la proporción */
      }
    }

    /* Ajustes para pantallas pequeñas (teléfonos) */
    @media (max-width: 600px) {
      .image-column, .contact-column {
        width: 100%;
        text-align: center;  /* Centrar el contenido en pantallas pequeñas */
        padding: 10px 0;     /* Espaciado vertical */
        display: block;      /* Asegurar que cada columna se muestre en bloque */
      }

      .image-column img {
        width: 100%;   /* Imágenes adaptadas a todo el contenedor */
        height: auto;  /* Mantener proporción de la imagen */
      }
    }
  '))
        )
        
        
        # tabPanel(
        #   lowercaseTitle("Contacto"),
        #   mainPanel(
        #     style = "width: 100%",
        #     fluidRow(
        #       
        #       column(6,
        #              style = "padding-left: 30px;", 
        #              br(),
        #              h2(strong("Instituto De Estadísticas De Puerto Rico")),
        #              br(),
        #              h4(
        #                a(
        #                  href = "https://www.google.com/maps/place/Instituto+de+Estad%C3%ADsticas+de+Puerto+Rico/@18.4279999,-66.056444,17.5z/data=!4m5!3m4!1s0x8c0368a432af0b3d:0x274ac1c656b89f89!8m2!3d18.4275192!4d-66.0562994",
        #                  'Postal: P.O. Box 195484 | San Juan, PR 00919-5484'
        #                )
        #              ),
        #              h4( a(href="tel:787-819-0730", 'Tel: (787) 819-0730')),
        #              h4(a(href = "mailto:preguntas@estadisticas.pr", 'Email: preguntas@estadisticas.pr')),
        #              h4('Horario de Oficina: lunes a viernes, 8:00 am a 4:30 pm'),
        #              a(href='https://www.facebook.com/estadisticas.pr',
        #                icon("facebook","fa-2x"),) ,
        #              a(href='https://www.instagram.com/institutodeestadisticas/' ,
        #                icon('instagram','fa-2x')),
        #              a(href="https://twitter.com/EstadisticasPR",
        #                icon('twitter','fa-2x')),
        #              a(href="https://www.youtube.com/channel/UCIZggRtE5KK0z9D39FGZtyQ",
        #                icon('youtube','fa-2x')),
        #              br(),
        #              column(5,
        #                     style = "padding-left: 0px;",
        #                     br(),
        #                     column(3,
        #                            a(img(src = 'IEPRlocal.png', height = 250),
        #                              href = "https://www.google.com/maps/place/Instituto+de+Estad%C3%ADsticas+de+Puerto+Rico/@18.4279999,-66.056444,17.5z/data=!4m5!3m4!1s0x8c0368a432af0b3d:0x274ac1c656b89f89!8m2!3d18.4275192!4d-66.0562994"),
        #                            style = "padding-left: 0px; padding-top: 20px;")
        #              )
        #              ,
        #              
        #              column(1,
        #                     br(),
        #                     column(3,
        #                            a(img(src='IEPRmap.png', height=250),
        #                              href='https://www.google.com/maps/place/Instituto+de+Estad%C3%ADsticas+de+Puerto+Rico/@18.4279999,-66.056444,17.5z/data=!4m5!3m4!1s0x8c0368a432af0b3d:0x274ac1c656b89f89!8m2!3d18.4275192!4d-66.0562994'),
        #                            style = "padding-left: 0px; padding-top: 20px;")
        #              )
        #              
        #       ),
        #       
        #       
        #       column(6,
        #              br(),
        #              style = "padding-left: 80px; padding-top: 50px;",
        #              div(
        #                class = "card",
        #                style = "padding: 30px; background-color: lightgrey; border-radius: 5px; margin-top: 10px;width: 400px; height: 470px; display: flex; flex-direction: column; justify-content: space-between;",
        #                div(
        #                  style = "flex-grow: 1; overflow: auto;",  
        #                  h3("Enviar un mensaje",style="margin-top: 0px; text-align: center;"),
        #                  div(style = "width: 100%; margin-bottom: 10px;",
        #                      textInput("name", "Nombre", placeholder = "Ingrese su nombre")
        #                  ),
        #                  div(style = "width: 100%; margin-bottom: 10px;",
        #                      textInput("email", "Correo Electrónico", placeholder = "Ingrese su correo electrónico")
        #                  ),
        #                  div(style = "width: 100%;",
        #                      textAreaInput("message", "Mensaje", "", rows = 5, placeholder = "Escriba su mensaje aquí")
        #                  )
        #                ),
        #                div(style = "padding-top: 20px; padding-bottom: 0px; text-align: center;",
        #                    actionButton("send", "Enviar", icon = icon("paper-plane")),
        #                    textOutput("response")
        #                )
        #              )
        #       )
        #     )
        #   )
        # )
        
      )
    ),
  
  )
)





