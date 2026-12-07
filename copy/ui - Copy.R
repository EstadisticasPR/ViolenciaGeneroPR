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
          embedImage("logo_IEPR", "iepr_logo.png", "https://www.estadisticas.pr.gov/", "estadisticas.pr.gov"),
          
          ### Foto con enlace a la página de PARE ###
          # embedImage("logo_PARE", "logo_PARE.png", "https://parelaviolencia.pr.gov/", "PARE.gov"),
          # style = 'padding-top: 4px;',
          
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
                2017 al 2024. Los datos del año 2024 al 2026 son preliminares."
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
                      "Los datos representados en esta gráfica corresponden a la
                cantidad de incidentes violentos, según su tipo, desde el año
                natural 2017 al 2024. Los datos del año 2024 al 2026 son
                preliminares."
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
                      "Las cantidades podrían representar conteos duplicados del o la menor. Esto es, debido a que el menor se cuenta cada vez que él o ella son parte de uno o múltiples referidos. Este conteo es conocido por el Departamento de la Familia como el pareo de menores-reportado. Estos datos están en proceso de revisión por el Instituto de Estadísticas de Puerto Rico."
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
                      selected = 1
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
                  "Fiscalias_PR.png", 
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
          # tabPanel(
          #   lowercaseTitle("Viviendas públicas solicitadas"), 
          #   br(), br(),
          #     sidebarLayout(
          #       sidebarPanel(
          #         style = "display: flex; flex-direction: column; align-items: center;",
          #         
          #         # # seleccionar valor de la variable
          #         div(
          #           style = "width: 100%; display: flex; justify-content: center; margin-bottom: 20px;", 
          #           div(
          #             style = "text-align: center; display: inline-block;", 
          #             # botón para seleccionar la región
          #             createDropdownCheckbox_region(
          #               label = HTML("Seleccione<br>Región de Vivienda:"),
          #               choices = dfAvp_region_soli$Región,
          #               selected = NULL,
          #               id = "avp_dfAvp_soli_región"
          #             )
          #           )
          #         ),
          #         
          #         div(
          #           style = "width: 100%; display: flex; flex-direction: column; align-items: center; padding-top: 0px;",
          #           div(
          #             style = "width: 100%; display: flex; justify-content: center; align-items: center;",
          #             div(
          #               style = "flex: 1; display: flex; justify-content: center; margin-right: 10px",
          #               # botón para seleccionar el año
          #               createDropdownCheckbox(
          #                 label = "Seleccione Año(s):",
          #                 choices = dfAvp_region_soli$Año,
          #                 selected = dfAvp_region_soli$Año,
          #                 id = "avp_dfAvp_soli_año"
          #               )
          #             ),
          #             div(
          #               style = "flex: 1; display: flex; justify-content: center; margin-left: 0px;", 
          #               showDataCheckbox("showTable_avp_dfAvp_soli")
          #             )
          #           )
          #         ),
          #         
          #         
          #         # Output UI para la tabla de datos
          #         uiOutput("dataTableUI_avp_dfAvp_soli")
          #         
          #       ),
          #     
          #     # Sección principal con los gráficos
          #     mainPanel(
          #       style = "height: calc(100vh - 150px); padding-bottom: 10px;",
          #       fluidRow(
          #         column(12, 
          #                div(id = "scrollable-plot", 
          #                    div(id = "plot-title", uiOutput("plot_title_dfAvp_soli")),
          #                    plotlyOutput("barPlot_avp_dfAvp_soli"),  height = "100%"))
          #       ),
          #       tags$div(style = "padding-bottom: 10px;"),
          #       tags$div(
          #         style = "padding-bottom: 10px;",
          #         div(
          #           class = "card",
          #           style = "padding: 15px;color: white; background-color: #3e3f3a; border-radius: 5px; margin-top: 0; width: 100%;",
          #           h4(
          #             strong(actualizacion_avp1, style="margin: 0px;") 
          #           ),
          #           uiOutput("texto_dfAvp_region_soli")
          #           # p(
          #           #   "Los datos representados en esta gráfica corresponden al
          #           #   total de viviendas públicas solicitadas por
          #           #   violencia doméstica por región de la Administración de Vivienda Pública
          #           #   desde el año natural 2017 al 2024.",
          #           #   
          #           #   style = "font-size: 16px;padding: 0px;" 
          #           # )
          #         )
          #       )
          #     )
          #   ),
          # ),
          #
          
          
          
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
          # tabPanel(
          #   lowercaseTitle("Viviendas públicas asignadas"), 
          #   br(), br(),
          #   sidebarLayout(
          #     sidebarPanel(
          #       style = "display: flex; flex-direction: column; align-items: center;",
          #       
          #       # # seleccionar valor de la variable
          #       div(
          #         style = "width: 100%; display: flex; justify-content: center; margin-bottom: 20px;", 
          #         div(
          #           style = "text-align: center; display: inline-block;", 
          #           # botón para seleccionar la región
          #           createDropdownCheckbox_region(
          #             label = HTML("Seleccione<br>Región de Vivienda:"),
          #             choices = dfAvp_region_asig$Región,
          #             selected = NULL,
          #             id = "avp_dfAvp_asig_región"
          #           )
          #         )
          #       ),
          #       
          #       div(
          #         style = "width: 100%; display: flex; flex-direction: column; align-items: center; padding-top: 0px;",
          #         div(
          #           style = "width: 100%; display: flex; justify-content: center; align-items: center;",
          #           div(
          #             style = "flex: 1; display: flex; justify-content: center; margin-right: 10px",
          #             # botón para seleccionar el año
          #             createDropdownCheckbox(
          #               label = "Seleccione Año(s):",
          #               choices = dfAvp_region_asig$Año,
          #               selected = dfAvp_region_asig$Año,
          #               id = "avp_dfAvp_asig_año"
          #             )
          #           ),
          #           div(
          #             style = "flex: 1; display: flex; justify-content: center; margin-left: 0px;", 
          #             showDataCheckbox("showTable_avp_dfAvp_asig")
          #           )
          #         )
          #       ),
          #       
          #       
          #       # Output UI para la tabla de datos
          #       uiOutput("dataTableUI_avp_dfAvp_asig")
          #       
          #     ),
          #     
          #     # Sección principal con los gráficos
          #     mainPanel(
          #       style = "height: calc(100vh - 150px); padding-bottom: 10px;",
          #       fluidRow(
          #         column(12, 
          #                div(id = "scrollable-plot", 
          #                    div(id = "plot-title", uiOutput("plot_title_dfAvp_asig")),
          #                    plotlyOutput("barPlot_avp_dfAvp_asig"),  height = "100%"))
          #       ),
          #       tags$div(style = "padding-bottom: 10px;"),
          #       tags$div(
          #         style = "padding-bottom: 10px;",
          #         div(
          #           class = "card",
          #           style = "padding: 15px;color: white; background-color: #3e3f3a; border-radius: 5px; margin-top: 0; width: 100%;",
          #           h4(
          #             strong(actualizacion_avp2, style="margin: 0px;") 
          #           ),
          #           uiOutput("texto_dfAvp_region_asig")
          #           # p(
          #           #   "Los datos representados en esta gráfica corresponden al
          #           #   total de viviendas públicas asignadas por
          #           #   violencia doméstica por región de la Administración de Vivienda Pública
          #           #   desde el año natural 2017 al 2024.",
          #           #   
          #           #   style = "font-size: 16px;padding: 0px;" 
          #           # )
          #         )
          #       )
          #     )
          #   ),
          # ),
          
          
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
                    "Viviendas Solicitadas"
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
                    "Viviendas Asignadas"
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
                      selected = 1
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
            Vivienda Pública desde el año natural 2017 al 2025."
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
          
          # tabPanel(
          #   lowercaseTitle("Mapas de viviendas públicas solicitadas y asignadas"),
          #   br(), br(),
          #   # Menu sidebar con widgets
          #   sidebarLayout(
          #     sidebarPanel(
          #       # botón para seleccionar filtrado
          #       selectInput("select_avp_mapaAvp_visualizacion", "Seleccione Visualización:",
          #                   choices = c("Región", "Municipios"),
          #                   selected = "Región"),
          # 
          #       # Botón para seleccionar el año
          #       selectInput("select_avp_mapaAvp_año", "Seleccione Año:",
          #                   choices = levels(mapaAvp$Año),
          #                   selected = 1),
          #       
          #       # Centrar el checkbox y la tabla
          #       div(
          #         style = "flex: 0.7; display: flex; justify-content: center;",
          #         
          #         # Checkbox para mostrar/ocultar la tabla de datos
          #         showDataCheckbox("showTable_avp_mapaAvp"),
          #         ),
          #         # Output UI para la tabla de datos
          #         uiOutput("dataTableUI_avp_mapaAvp")
          #       
          #     ),
          #     
          #     # Sección principal con los gráficos
          #     mainPanel(
          #       fluidRow(
          #         column(12, 
          #                div(id = "scrollable-plot", 
          #                    div(id = "plot-title", uiOutput("plot_title_mapaAvp")),
          #                    # Mapa 1: Solicitadas
          #                    h5("Solicitadas", style = "text-align: center; margin-top: 10px;"),
          #                    leafletOutput("map_avp_mapaAvp_solicitadas", height = "200px"),
          #                    tags$div(style = "margin-top: 10px;"),
          #                    # Mapa 2: Asignadas
          #                    h5("Asignadas", style = "text-align: center; margin-top: 10px;"),
          #                    leafletOutput("map_avp_mapaAvp_asignadas", height = "200px"),
          #                    height = "100%"))
          #       ),
          #       tags$div(style = "padding-bottom: 10px;"),
          #       tags$div(
          #         style = "padding-bottom: 10px;",
          #         div(
          #           class = "card",
          #           style = "padding: 15px;color: white; background-color: #3e3f3a; border-radius: 5px; margin-top: 0; width: 100%;",
          #           h4(
          #             strong(actualizacion_avp3, style="margin: 0px;") 
          #           ),
          #           p(
          #             "Los datos representados en este mapa corresponden al
          #             total de viviendas públicas solicitadas y asignadas por
          #             violencia doméstica por región de la Administración de Vivienda Pública
          #             desde el año natural 2017 al 2025.",
          #             
          #             style = "font-size: 16px;padding: 0px;" 
          #           )
          #         )
          #       )
          #     )
          #   )
          # ), 
          
          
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
            
            # tags$ul(style = "list-style-type: none; text-align: center;",
            #         sectionTitle("Regiones de Vivienda Pública", "24px")),
            # embedImage("RegionesVivienda", "RegionesVivienda.png", 
            #            "https://www.avp.pr.gov/regiones-directorio.aspx",
            #            "https://www.avp.pr.gov/regiones-directorio.aspx", size = "250"
            # )
            
            tags$div(
              style = "display: flex; justify-content: center; align-items: center; text-align: center;",
              tags$ul(
                style = "list-style-type: none; padding: 0; margin: 0;",
                sectionTitle("Regiones de Administración de Vivienda Pública", "24px"),
                br(),
                embedImage(
                  "RegionesVivienda", "RegionesVivienda.png", 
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
          # tabPanel(
          #   lowercaseTitle("Mujeres desaparecidas y localizadas"), 
          #   br(), br(),
          #     sidebarLayout(
          #       sidebarPanel(
          #         style = "display: flex; flex-direction: column; align-items: center;",
          #         
          #         # # seleccionar valor de la variable
          #         div(
          #           style = "width: 100%; display: flex; justify-content: center; margin-bottom: 20px;",  
          #           div(
          #             style = "text-align: center; display: inline-block;", 
          #             # botón para seleccionar estado adultas
          #             createDropdownCheckbox(
          #               label = HTML("Seleccione<br>el Estado de la Víctima (Adultas):"),
          #               choices = despDF_Adultas$Estado,
          #               selected = despDF_Adultas$Estado,
          #               id = "poli_despDF_categoría_adultas"
          #             ),
          #             # botón para seleccionar el estado menores
          #             createDropdownCheckbox(
          #               label = HTML("Seleccione<br>el Estado de la Víctima (Menores):"),
          #               choices = despDF_Menores$Estado,
          #               selected = despDF_Menores$Estado,
          #               id = "poli_despDF_categoría_menores"
          #             )
          #           )
          #         ),
          #         
          #         div(
          #           style = "width: 100%; display: flex; flex-direction: column; align-items: center; padding-top: 0px;",
          #           div(
          #             style = "width: 100%; display: flex; justify-content: center; align-items: center;",
          #             div(
          #               style = "flex: 1; display: flex; justify-content: center; margin-right: 10px",
          #               # botón para seleccionar el año
          #               createDropdownCheckbox(
          #                 label = "Seleccione año(s):",
          #                 choices = despDF_Adultas$Año,
          #                 selected = despDF_Adultas$Año,
          #                 id = "poli_despDF_año"
          #               )
          #             ),
          #             div(
          #               style = "flex: 1; display: flex; justify-content: center; margin-left: 0px;", 
          #               showDataCheckbox("showTable_poli_despDF")
          #             )
          #           )
          #         ),
          #         
          #         # Output UI para la tabla de datos
          #         uiOutput("dataTableUI_poli_despDF")
          #         
          #       ),
          #     
          #     
          #     # Sección principal con los gráficos
          #     mainPanel(
          #       style = "height: calc(100vh - 150px); padding-bottom: 10px;",
          #       fluidRow(
          #         column(12, 
          #                div(id = "scrollable-plot", 
          #                    div(id = "plot-title", uiOutput("plot_title_despDF_adultas")),
          #                    plotlyOutput("barPlot_poli_despDF_adultas"),  height = "100%"))
          #       ),
          #       tags$div(style = "padding-bottom: 10px;"),
          #       fluidRow(
          #         column(12, 
          #                div(id = "scrollable-plot", 
          #                    div(id = "plot-title", uiOutput("plot_title_despDF_menores")),
          #                    plotlyOutput("barPlot_poli_despDF_menores"),  height = "100%"))
          #       ),
          #       tags$div(style = "padding-bottom: 10px;"),
          #       tags$div(
          #         style = "padding-bottom: 10px;",
          #         div(
          #           class = "card",
          #           style = "padding: 15px;color: white; background-color: #3e3f3a; border-radius: 5px; margin-top: 0; width: 100%;",
          #           h4(
          #             strong(actualizacion_policia1, style="margin: 0px;") 
          #           ),
          #           p(
          #             "Los datos representados en esta gráfica corresponden a la
          #             cantidad de mujeres desaparecidas y localizadas (adultas y menores)
          #             desde el año natural 2020 al 2026. Los datos para el año 2026 son
          #             preliminares.",
          #             
          #             style = "font-size: 16px;padding: 0px;" 
          #           )
          #         )
          #       )
          #     )
          #   ),
          # ),
          
          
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
                      "Los datos representados en estas gráficas corresponden a la cantidad de mujeres desaparecidas y localizadas (adultas y menores) desde el año natural 2020 al 2026. Los datos para el año 2026 son preliminares."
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
          # tabPanel(
          #   lowercaseTitle("Violencia doméstica por edad"),
          #   br(), br(),
          #   
          #   sidebarLayout(
          #     sidebarPanel(
          #       style = "display: flex; flex-direction: column; align-items: center;",
          #       
          #       # # seleccionar valor de la variable
          #       div(
          #         style = "width: 100%; display: flex; justify-content: center; margin-bottom: 20px;",  
          #         div(
          #           style = "text-align: center; display: inline-block;", 
          #           # botón para seleccionar edad
          #           createDropdownCheckbox(
          #             label = HTML("Seleccione <br>Grupo(s) de Edad:"),
          #             choices = vEdad$Edad,
          #             selected = vEdad$Edad,
          #             id = "poli_vEdad_edad"
          #           ),
          #           # botón para seleccionar el sexo
          #           createDropdownCheckbox(
          #             label = HTML("Seleccione <br>Sexo de las Víctimas:"),
          #             choices = vEdad$Sexo,
          #             selected = vEdad$Sexo[5],
          #             id = "poli_vEdad_sexo"
          #           )
          #         )
          #       ),
          #       
          #       div(
          #         style = "width: 100%; display: flex; flex-direction: column; align-items: center; padding-top: 0px;",
          #         div(
          #           style = "width: 100%; display: flex; justify-content: center; align-items: center;",
          #           div(
          #             style = "flex: 1; display: flex; justify-content: center; margin-right: 10px",
          #             # botón para seleccionar año
          #             createDropdownCheckbox(
          #               label = "Seleccione Año(s):",
          #               choices = vEdad$Año,
          #               selected = vEdad$Año,
          #               id = "poli_vEdad_año"
          #             )
          #           ),
          #           div(
          #             style = "flex: 1; display: flex; justify-content: center; margin-left: 0px;", 
          #             showDataCheckbox("showTable_poli_vEdad")
          #           )
          #         )
          #       ),
          #       
          #       # Output UI para la tabla de datos
          #       uiOutput("dataTableUI_poli_vEdad")
          #       
          #     ),
          #     
          #     # Sección principal con los gráficos
          #     mainPanel(
          #       style = "height: calc(100vh - 150px); padding-bottom: 10px;",
          #       fluidRow(
          #         column(12, 
          #                div(id = "scrollable-plot", 
          #                    div(id = "plot-title", uiOutput("plot_title_vEdad")),
          #                    plotlyOutput("barPlot_poli_vEdad"),  height = "100%"))
          #       ),
          #       tags$div(style = "padding-bottom: 10px;"),
          #       # fluidRow(
          #       #   column(
          #       #     12, 
          #       #     div(id = "scrollable-plot", 
          #       #         div(id = "plot-title", uiOutput("plot_title_vEdad")),
          #       #         plotlyOutput("heatmap_poli_vEdad"),
          #       #         height = "100%"))
          #       # ),
          #       tags$div(
          #         style = "padding-bottom: 10px;",
          #         div(
          #           class = "card",
          #           style = "padding: 15px;color: white; background-color: #3e3f3a; border-radius: 5px; margin-top: 0; width: 100%;",
          #           h4(
          #             strong(actualizacion_policia2, style="margin: 0px;") 
          #           ),
          #           p(
          #             "Los datos representados en esta gráfica corresponden a las
          #             víctimas de violencia doméstica (por edad de la víctima)
          #             desde el año natural 2021 al 2026. Se reportaron otros casos: 
          #             Hombre trans: para el 2024 (2 víctimas), 2025 (5 víctimas) y 
          #             2026 (4 víctimas), Mujer trans: para el 2024 (1 víctima), 2025 
          #             (3 víctimas) y No binario: para el 2025 (1 víctima). 
          #             Datos del 2026 son preliminares.",
          #             
          #             style = "font-size: 16px;padding: 0px;" 
          #           )
          #         )
          #       )
          #     )
          #   )
          # ), 
          # 
          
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
                        "Los datos para el año 2026 son preliminares."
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
          # tabPanel(
          #   lowercaseTitle("Tipos de Maltrato por sexo"),
          #   br(), br(),
          #   
          #   sidebarLayout(
          #     sidebarPanel(
          #       style = "display: flex; flex-direction: column; align-items: center;",
          #       
          #       # # seleccionar valor de la variable
          #       div(
          #         style = "width: 100%; display: flex; justify-content: center; margin-bottom: 20px;",  
          #         div(
          #           style = "text-align: center; display: inline-block;", 
          #           # botón para seleccionar edad
          #           createDropdownCheckbox(
          #             label = HTML("Seleccione <br>Tipo(s) de Maltrato:"),
          #             choices = maltPoli$Maltrato,
          #             selected = maltPoli$Maltrato,
          #             id = "poli_Malt"
          #           ),
          #           # botón para seleccionar el sexo
          #           createDropdownCheckbox(
          #             label = HTML("Seleccione <br>Sexo de las Víctimas:"),
          #             choices = maltPoli$Sexo,
          #             selected = maltPoli$Sexo[1:2],
          #             id = "poli_Malt_sexo"
          #           )
          #         )
          #       ),
          #       
          #       div(
          #         style = "width: 100%; display: flex; flex-direction: column; align-items: center; padding-top: 0px;",
          #         div(
          #           style = "width: 100%; display: flex; justify-content: center; align-items: center;",
          #           div(
          #             style = "flex: 1; display: flex; justify-content: center; margin-right: 10px",
          #             # botón para seleccionar año
          #             createDropdownCheckbox(
          #               label = "Seleccione Año(s):",
          #               choices = maltPoli$Año,
          #               selected = maltPoli$Año,
          #               id = "poli_Malt_año"
          #             )
          #           ),
          #           div(
          #             style = "flex: 1; display: flex; justify-content: center; margin-left: 0px;", 
          #             showDataCheckbox("showTable_poli_Malt")
          #           )
          #         )
          #       ),
          #       
          #       # Output UI para la tabla de datos
          #       uiOutput("dataTableUI_poli_Malt")
          #       
          #     ),
          #     
          #     # Sección principal con los gráficos
          #     mainPanel(
          #       style = "height: calc(100vh - 150px); padding-bottom: 10px;",
          #       fluidRow(
          #         column(12, 
          #                div(id = "scrollable-plot", 
          #                    div(id = "plot-title", uiOutput("plot_title_maltPoli")),
          #                    plotlyOutput("barPlot_poli_Malt"),  height = "100%"))
          #       ),
          #       tags$div(style = "padding-bottom: 10px;"),
          #       tags$div(
          #         style = "padding-bottom: 10px;",
          #         div(
          #           class = "card",
          #           style = "padding: 15px;color: white; background-color: #3e3f3a; border-radius: 5px; margin-top: 0; width: 100%;",
          #           h4(
          #             strong(actualizacion_policia3, style="margin: 0px;") 
          #           ),
          #           p(
          #             "Los datos representados en esta gráfica corresponden a las
          #             víctimas de maltrato (por sexo de la víctima)
          #             desde el año natural 2021 al 2025. Los datos de los incidentes en
          #             mujeres trans, hombres trans, no binario y desconocido son visualizados
          #             independientes de las categorias hombres y mujeres debido a la gran
          #             diferencia en cantidad de casos entre las categorias.",
          #             
          #             style = "font-size: 16px;padding: 0px;" 
          #           )
          #         )
          #       )
          #     )
          #   )
          # ), 
          
          tabPanel(
            lowercaseTitle("Tipos de Maltrato por sexo"),
            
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
                      label = HTML("Seleccione<br>Sexo de las Víctimas:"),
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
                        "a la gran diferencia en la cantidad de casos entre las categorías."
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
          
          #### tab para el barplot de datos de víctimas y ofensores de delitos sexuales (npprDS_totales, npprDS_victima y npprDS_ofensores) ####
          # tabPanel(
          #   lowercaseTitle("Delitos Sexuales (victimas y ofensores)"),
          #   br(), br(),
          #   
          #   sidebarLayout(
          #     sidebarPanel(
          #       style = "display: flex; flex-direction: column; align-items: center;",
          #       
          #       # # seleccionar valor de la variable
          #       div(
          #         style = "width: 100%; display: flex; justify-content: center; margin-bottom: 20px;",  
          #         div(
          #           style = "text-align: center; display: inline-block;", 
          #           # botón para seleccionar edad
          #           createDropdownCheckbox(
          #             label = HTML("Seleccione <br>Grupo(s) de Edad:"),
          #             choices = npprDS_victima$Edad,
          #             selected = npprDS_victima$Edad,
          #             id = "npprDS_edad"
          #           ),
          #           # botón para seleccionar el sexo
          #           createDropdownCheckbox(
          #             label = HTML("Seleccione <br>Sexo de las Víctimas/Ofensores:"),
          #             choices = npprDS_victima$Sexo,
          #             selected = npprDS_victima$Sexo,
          #             id = "npprDS_sexo"
          #           )
          #         )
          #       ),
          #       
          #       div(
          #         style = "width: 100%; display: flex; flex-direction: column; align-items: center; padding-top: 0px;",
          #         div(
          #           style = "width: 100%; display: flex; justify-content: center; align-items: center;",
          #           div(
          #             style = "flex: 1; display: flex; justify-content: center; margin-right: 10px",
          #             # botón para seleccionar año
          #             createDropdownCheckbox(
          #               label = "Seleccione Año(s):",
          #               choices = npprDS_victima$Año,
          #               selected = npprDS_victima$Año,
          #               id = "npprDS_año"
          #             )
          #           ),
          #           div(
          #             style = "flex: 1; display: flex; justify-content: center; margin-left: 0px;", 
          #             showDataCheckbox("showTable_npprDS")
          #           )
          #         )
          #       ),
          #       
          #       # Output UI para la tabla de datos
          #       uiOutput("dataTableUI_npprDS")
          #       
          #     ),
          #     
          #     # Sección principal con los gráficos
          #     mainPanel(
          #       style = "height: calc(100vh - 150px); padding-bottom: 10px;",
          #       fluidRow(
          #         column(12, 
          #                div(id = "plot-container", 
          #                    div(id = "plot-title", uiOutput("plot_title_npprDS_totales")),
          #                    plotlyOutput("barPlot_npprDS_totales"),  height = "100%"))
          #       ),
          #       tags$div(style = "padding-bottom: 60px;"),
          #       fluidRow(
          #         column(12, 
          #                div(id = "plot-container", 
          #                    div(id = "plot-title", uiOutput("plot_title_npprDS_victima")),
          #                    plotlyOutput("barPlot_npprDS_victima"),  height = "100%"))
          #       ),
          #       tags$div(style = "padding-bottom: 60px;"),
          #       fluidRow(
          #         column(12, 
          #                div(id = "plot-container", 
          #                    div(id = "plot-title", uiOutput("plot_title_npprDS_ofensores")),
          #                    plotlyOutput("barPlot_npprDS_ofensores"),  height = "100%"))
          #       ),
          #       tags$div(style = "padding-bottom: 80px;"),
          #       tags$div(
          #         style = "padding-bottom: 40px;",
          #         div(
          #           class = "card",
          #           style = "padding: 15px;color: white; background-color: #3e3f3a; border-radius: 5px; margin-top: 0; width: 100%;",
          #           h4(
          #             strong(actualizacion_policia4, style="margin: 0px;") 
          #           ),
          #           p(
          #             "Los datos representados en esta gráfica corresponden a los
          #              datos de víctimas y ofensores de delitos sexuales (por sexo)
          #              desde el año natural 2019 al 2026. Los datos del 2026 son preliminares.",
          #             
          #             style = "font-size: 16px;padding: 0px;" 
          #           )
          #         )
          #       )
          #     )
          #   )
          # ), 
          
          
          #### tab para el barplot de datos de víctimas de delitos sexuales (npprDS_totales_victima, npprDS_victima) ####
          # tabPanel(
          #   lowercaseTitle("Víctimas de Delitos Sexuales"),
          #   
          #   br(), br(),
          #   
          #   sidebarLayout(
          #     sidebarPanel(
          #       style = "display: flex; flex-direction: column; align-items: center;",
          #       
          #       # Filtros de víctimas
          #       div(
          #         style = "width: 100%; display: flex; justify-content: center; margin-bottom: 20px;",
          #         
          #         div(
          #           style = "text-align: center; display: inline-block;",
          #           
          #           # Grupo de edad
          #           createDropdownCheckbox(
          #             label = HTML("Seleccione<br>Grupo(s) de Edad:"),
          #             choices = npprDS_victima$Edad,
          #             selected = npprDS_victima$Edad,
          #             id = "npprDS_victimas_edad"
          #           ),
          #           
          #           # Sexo de las víctimas
          #           createDropdownCheckbox(
          #             label = HTML("Seleccione<br>Sexo de las Víctimas:"),
          #             choices = npprDS_victima$Sexo,
          #             selected = npprDS_victima$Sexo,
          #             id = "npprDS_victimas_sexo"
          #           )
          #         )
          #       ),
          #       
          #       # Filtro de año y control de la tabla
          #       div(
          #         style = paste(
          #           "width: 100%;",
          #           "display: flex;",
          #           "flex-direction: column;",
          #           "align-items: center;",
          #           "padding-top: 0px;"
          #         ),
          #         
          #         div(
          #           style = paste(
          #             "width: 100%;",
          #             "display: flex;",
          #             "justify-content: center;",
          #             "align-items: center;"
          #           ),
          #           
          #           div(
          #             style = "flex: 1; display: flex; justify-content: center; margin-right: 10px;",
          #             
          #             createDropdownCheckbox(
          #               label = "Seleccione Año(s):",
          #               choices = npprDS_victima$Año,
          #               selected = npprDS_victima$Año,
          #               id = "npprDS_victimas_año"
          #             )
          #           ),
          #           
          #           div(
          #             style = "flex: 1; display: flex; justify-content: center;",
          #             
          #             showDataCheckbox("showTable_npprDS_victimas")
          #           )
          #         )
          #       ),
          #       
          #       # Tabla de datos y fuente
          #       uiOutput("dataTableUI_npprDS_victimas")
          #     ),
          #     
          #     mainPanel(
          #       style = "height: calc(100vh - 150px); padding-bottom: 10px;",
          #       
          #       # Gráfica de totales
          #       fluidRow(
          #         column(
          #           12,
          #           div(
          #             id = "plot-container",
          #             div(
          #               id = "plot-title",
          #               uiOutput("plot_title_npprDS_totales_victimas")
          #             ),
          #             plotlyOutput(
          #               "barPlot_npprDS_totales_victimas",
          #               height = "450px"
          #             )
          #           )
          #         )
          #       ),
          #       
          #       tags$div(style = "padding-bottom: 60px;"),
          #       
          #       # Gráfica por grupo de edad
          #       fluidRow(
          #         column(
          #           12,
          #           div(
          #             id = "plot-container",
          #             div(
          #               id = "plot-title",
          #               uiOutput("plot_title_npprDS_victima")
          #             ),
          #             plotlyOutput(
          #               "barPlot_npprDS_victima",
          #               height = "450px"
          #             )
          #           )
          #         )
          #       ),
          #       
          #       tags$div(style = "padding-bottom: 80px;"),
          #       
          #       # Nota de actualización
          #       tags$div(
          #         style = "padding-bottom: 40px;",
          #         
          #         div(
          #           class = "card",
          #           style = paste(
          #             "padding: 15px;",
          #             "color: white;",
          #             "background-color: #3e3f3a;",
          #             "border-radius: 5px;",
          #             "margin-top: 0;",
          #             "width: 100%;"
          #           ),
          #           
          #           h4(
          #             strong(
          #               actualizacion_policia4,
          #               style = "margin: 0px;"
          #             )
          #           ),
          #           
          #           p(
          #             paste(
          #               "Los datos representados corresponden a las víctimas",
          #               "de delitos sexuales por sexo y grupo de edad,",
          #               "desde el año natural 2019 al 2026.",
          #               "Los datos de 2026 son preliminares."
          #             ),
          #             style = "font-size: 16px; padding: 0px;"
          #           )
          #         )
          #       )
          #     )
          #   )
          # ),
          
          tabPanel(
            lowercaseTitle("Víctimas de Delitos Sexuales"),
            
            div(
              class = "dashboard-container",
              
              # GRÁFICA DE TOTALES
              div(
                class = "dashboard-card plot-card",
                
                div(
                  id = "plot-title",
                  uiOutput("plot_title_npprDS_totales_victimas")
                ),
                
                plotlyOutput(
                  "barPlot_npprDS_totales_victimas",
                  height = "450px",
                  width = "100%"
                )
              ),
              
              # GRÁFICA POR GRUPO DE EDAD
              div(
                class = "dashboard-card plot-card",
                
                div(
                  id = "plot-title",
                  uiOutput("plot_title_npprDS_victima")
                ),
                
                plotlyOutput(
                  "barPlot_npprDS_victima",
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
                      choices = npprDS_victima$Edad,
                      selected = npprDS_victima$Edad,
                      id = "npprDS_victimas_edad"
                    )
                  ),
                  
                  # SEXO DE LAS VÍCTIMAS
                  div(
                    class = "filter-box",
                    
                    createPickerFilter(
                      label = HTML("Seleccione<br>Sexo de las Víctimas:"),
                      choices = npprDS_victima$Sexo,
                      selected = npprDS_victima$Sexo,
                      id = "npprDS_victimas_sexo"
                    )
                  ),
                  
                  # AÑO
                  div(
                    class = "filter-box",
                    
                    createPickerFilter(
                      label = "Seleccione año(s):",
                      choices = npprDS_victima$Año,
                      selected = npprDS_victima$Año,
                      id = "npprDS_victimas_año"
                    )
                  ),
                  
                  # MOSTRAR DATOS
                  div(
                    class = "filter-switch",
                    
                    showDataToggle("showTable_npprDS_victimas")
                  )
                )
              ),
              
              # TABLA + INFORMACIÓN
              div(
                class = "bottom-row",
                
                # TABLA DE DATOS
                uiOutput("dataTableUI_npprDS_victimas"),
                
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
                        "Los datos de 2026 son preliminares."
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
          
          #### tab para el barplot de datos de víctimas y ofensores de delitos sexuales (npprDS_totales_ofensores y npprDS_ofensores) ####
          
          # tabPanel(
          #   lowercaseTitle("Ofensores de Delitos Sexuales"),
          #   
          #   br(), br(),
          #   
          #   sidebarLayout(
          #     sidebarPanel(
          #       style = "display: flex; flex-direction: column; align-items: center;",
          #       
          #       # Filtros de ofensores
          #       div(
          #         style = "width: 100%; display: flex; justify-content: center; margin-bottom: 20px;",
          #         
          #         div(
          #           style = "text-align: center; display: inline-block;",
          #           
          #           # Grupo de edad
          #           createDropdownCheckbox(
          #             label = HTML("Seleccione<br>Grupo(s) de Edad:"),
          #             choices = npprDS_ofensores$Edad,
          #             selected = npprDS_ofensores$Edad,
          #             id = "npprDS_ofensores_edad"
          #           ),
          #           
          #           # Sexo de los ofensores
          #           createDropdownCheckbox(
          #             label = HTML("Seleccione<br>Sexo de los Ofensores:"),
          #             choices = npprDS_ofensores$Sexo,
          #             selected = npprDS_ofensores$Sexo,
          #             id = "npprDS_ofensores_sexo"
          #           )
          #         )
          #       ),
          #       
          #       # Filtro de año y control de la tabla
          #       div(
          #         style = paste(
          #           "width: 100%;",
          #           "display: flex;",
          #           "flex-direction: column;",
          #           "align-items: center;",
          #           "padding-top: 0px;"
          #         ),
          #         
          #         div(
          #           style = paste(
          #             "width: 100%;",
          #             "display: flex;",
          #             "justify-content: center;",
          #             "align-items: center;"
          #           ),
          #           
          #           div(
          #             style = "flex: 1; display: flex; justify-content: center; margin-right: 10px;",
          #             
          #             createDropdownCheckbox(
          #               label = "Seleccione Año(s):",
          #               choices = npprDS_ofensores$Año,
          #               selected = npprDS_ofensores$Año,
          #               id = "npprDS_ofensores_año"
          #             )
          #           ),
          #           
          #           div(
          #             style = "flex: 1; display: flex; justify-content: center;",
          #             
          #             showDataCheckbox("showTable_npprDS_ofensores")
          #           )
          #         )
          #       ),
          #       
          #       # Tabla de datos y fuente
          #       uiOutput("dataTableUI_npprDS_ofensores")
          #     ),
          #     
          #     mainPanel(
          #       style = "height: calc(100vh - 150px); padding-bottom: 10px;",
          #       
          #       # Gráfica de totales
          #       fluidRow(
          #         column(
          #           12,
          #           div(
          #             id = "plot-container",
          #             div(
          #               id = "plot-title",
          #               uiOutput("plot_title_npprDS_totales_ofensores")
          #             ),
          #             plotlyOutput(
          #               "barPlot_npprDS_totales_ofensores",
          #               height = "450px"
          #             )
          #           )
          #         )
          #       ),
          #       
          #       tags$div(style = "padding-bottom: 60px;"),
          #       
          #       # Gráfica por grupo de edad
          #       fluidRow(
          #         column(
          #           12,
          #           div(
          #             id = "plot-container",
          #             div(
          #               id = "plot-title",
          #               uiOutput("plot_title_npprDS_ofensores")
          #             ),
          #             plotlyOutput(
          #               "barPlot_npprDS_ofensores",
          #               height = "450px"
          #             )
          #           )
          #         )
          #       ),
          #       
          #       tags$div(style = "padding-bottom: 80px;"),
          #       
          #       # Nota de actualización
          #       tags$div(
          #         style = "padding-bottom: 40px;",
          #         
          #         div(
          #           class = "card",
          #           style = paste(
          #             "padding: 15px;",
          #             "color: white;",
          #             "background-color: #3e3f3a;",
          #             "border-radius: 5px;",
          #             "margin-top: 0;",
          #             "width: 100%;"
          #           ),
          #           
          #           h4(
          #             strong(
          #               actualizacion_policia4,
          #               style = "margin: 0px;"
          #             )
          #           ),
          #           
          #           p(
          #             paste(
          #               "Los datos representados corresponden a los ofensores",
          #               "de delitos sexuales por sexo y grupo de edad,",
          #               "desde el año natural 2019 al 2026.",
          #               "Los datos de 2026 son preliminares."
          #             ),
          #             style = "font-size: 16px; padding: 0px;"
          #           )
          #         )
          #       )
          #     )
          #   )
          # ),
          # 
          
          tabPanel(
            lowercaseTitle("Ofensores de Delitos Sexuales"),
            
            div(
              class = "dashboard-container",
              
              # GRÁFICA DE TOTALES
              div(
                class = "dashboard-card plot-card",
                
                div(
                  id = "plot-title",
                  uiOutput("plot_title_npprDS_totales_ofensores")
                ),
                
                plotlyOutput(
                  "barPlot_npprDS_totales_ofensores",
                  height = "450px",
                  width = "100%"
                )
              ),
              
              # GRÁFICA POR GRUPO DE EDAD
              div(
                class = "dashboard-card plot-card",
                
                div(
                  id = "plot-title",
                  uiOutput("plot_title_npprDS_ofensores")
                ),
                
                plotlyOutput(
                  "barPlot_npprDS_ofensores",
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
                      choices = npprDS_ofensores$Edad,
                      selected = npprDS_ofensores$Edad,
                      id = "npprDS_ofensores_edad"
                    )
                  ),
                  
                  # SEXO DE LOS OFENSORES
                  div(
                    class = "filter-box",
                    
                    createPickerFilter(
                      label = HTML("Seleccione<br>Sexo de los Ofensores:"),
                      choices = npprDS_ofensores$Sexo,
                      selected = npprDS_ofensores$Sexo,
                      id = "npprDS_ofensores_sexo"
                    )
                  ),
                  
                  # AÑO
                  div(
                    class = "filter-box",
                    
                    createPickerFilter(
                      label = "Seleccione año(s):",
                      choices = npprDS_ofensores$Año,
                      selected = npprDS_ofensores$Año,
                      id = "npprDS_ofensores_año"
                    )
                  ),
                  
                  # MOSTRAR DATOS
                  div(
                    class = "filter-switch",
                    
                    showDataToggle("showTable_npprDS_ofensores")
                  )
                )
              ),
              
              # TABLA + INFORMACIÓN
              div(
                class = "bottom-row",
                
                # TABLA DE DATOS
                uiOutput("dataTableUI_npprDS_ofensores"),
                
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
                        "Los datos de 2026 son preliminares."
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
          
          
          #### tab para el barplot de datos de casos de delitos sexuales por tipo de delito y sexo (npprDS_victimas_agrupados y npprDS_ofensores_agrupados) ####
          # tabPanel(
          #   lowercaseTitle("Delitos Sexuales por edad y sexo"),
          #   br(), br(),
          #   
          #   sidebarLayout(
          #     sidebarPanel(
          #       style = "display: flex; flex-direction: column; align-items: center;",
          #       
          #       # # seleccionar valor de la variable
          #       div(
          #         style = "width: 100%; display: flex; justify-content: center; margin-bottom: 20px;",  
          #         div(
          #           style = "text-align: center; display: inline-block;", 
          #           # botón para seleccionar edad
          #           createDropdownCheckbox(
          #             label = HTML("Seleccione <br> Grupo(s) de Edad:"),
          #             choices = npprDS_victimas_agrupados$Edad,
          #             selected = npprDS_victimas_agrupados$Edad,
          #             id = "npprDS_victimas_agrupados_edad"
          #           ),
          #           # botón para seleccionar el sexo
          #           createDropdownCheckbox(
          #             label = HTML("Seleccione <br>Sexo de las Víctimas:"),
          #             choices = npprDS_victimas_agrupados$Sexo,
          #             selected = npprDS_victimas_agrupados$Sexo,
          #             id = "npprDS_victimas_agrupados_sexo"
          #           )
          #         )
          #       ),
          #       
          #       div(
          #         style = "width: 100%; display: flex; flex-direction: column; align-items: center; padding-top: 0px;",
          #         div(
          #           style = "width: 100%; display: flex; justify-content: center; align-items: center;",
          #           div(
          #             style = "flex: 1; display: flex; justify-content: center; margin-right: 10px",
          #             # botón para seleccionar año
          #             createDropdownCheckbox(
          #               label = "Seleccione Año(s):",
          #               choices = npprDS_victimas_agrupados$Año,
          #               selected = npprDS_victimas_agrupados$Año,
          #               id = "npprDS_victimas_agrupados_año"
          #             )
          #           ),
          #           div(
          #             style = "flex: 1; display: flex; justify-content: center; margin-left: 0px;", 
          #             showDataCheckbox("showTable_npprDS_victimas_agrupados")
          #           )
          #         )
          #       ),
          #       
          #       # Output UI para la tabla de datos
          #       uiOutput("dataTableUI_npprDS_victimas_agrupados")
          #       
          #     ),
          #     
          #     # Sección principal con los gráficos
          #     mainPanel(
          #       style = "height: calc(100vh - 150px); padding-bottom: 10px;",
          #       fluidRow(
          #         column(12, 
          #                div(id = "plot-container", 
          #                    div(id = "plot-title", uiOutput("plot_title_npprDS_victimas_agrupados")),
          #                    plotlyOutput("barPlot_npprDS_victimas_agrupados"),  height = "100%"))
          #       ),
          #       tags$div(style = "padding-bottom: 60px;"),
          #       fluidRow(
          #         column(12, 
          #                div(id = "plot-container", 
          #                    div(id = "plot-title", uiOutput("plot_title_npprDS_ofensores_agrupados")),
          #                    plotlyOutput("barPlot_npprDS_ofensores_agrupados"),  height = "100%"))
          #       ),
          #       tags$div(style = "padding-bottom: 80px;"),
          #       tags$div(
          #         style = "padding-bottom: 10px;",
          #         div(
          #           class = "card",
          #           style = "padding: 15px;color: white; background-color: #3e3f3a; border-radius: 5px; margin-top: 0; width: 100%;",
          #           h4(
          #             strong(actualizacion_policia5, style="margin: 0px;") 
          #           ),
          #           p(
          #             "Los datos representados en esta gráfica corresponden a los
          #              datos de casos de víctimas de delitos sexuales (por sexo y cat) 
          #              a nivel Isla desde el año natural 2019 al 2026. Los datos 
          #             del 2026 son preliminares.",
          #             
          #             style = "font-size: 16px;padding: 0px;" 
          #           )
          #         )
          #       )
          #     )
          #   )
          # ), 
          # 
          # tabPanel(
          #   lowercaseTitle("Delitos Sexuales por edad y sexo"),
          #   
          #   div(
          #     class = "dashboard-container",
          #     
          #     # GRÁFICA DE VÍCTIMAS POR GRUPO DE EDAD
          #     div(
          #       class = "dashboard-card plot-card",
          #       
          #       div(
          #         id = "plot-title",
          #         uiOutput("plot_title_npprDS_victimas_agrupados")
          #       ),
          #       
          #       plotlyOutput(
          #         "barPlot_npprDS_victimas_agrupados",
          #         height = "500px",
          #         width = "100%"
          #       )
          #     ),
          #     
          #     # GRÁFICA DE OFENSORES POR GRUPO DE EDAD
          #     div(
          #       class = "dashboard-card plot-card",
          #       
          #       div(
          #         id = "plot-title",
          #         uiOutput("plot_title_npprDS_ofensores_agrupados")
          #       ),
          #       
          #       plotlyOutput(
          #         "barPlot_npprDS_ofensores_agrupados",
          #         height = "500px",
          #         width = "100%"
          #       )
          #     ),
          #     
          #     # FILTROS
          #     div(
          #       class = "dashboard-card filters-card",
          #       
          #       div(
          #         class = "filters-row",
          #         
          #         # GRUPO DE EDAD
          #         div(
          #           class = "filter-box",
          #           
          #           createPickerFilter(
          #             label = HTML("Seleccione<br>Grupo(s) de Edad:"),
          #             choices = npprDS_victimas_agrupados$Edad,
          #             selected = npprDS_victimas_agrupados$Edad,
          #             id = "npprDS_victimas_agrupados_edad"
          #           )
          #         ),
          #         
          #         # SEXO DE LAS VÍCTIMAS
          #         div(
          #           class = "filter-box",
          #           
          #           createPickerFilter(
          #             label = HTML("Seleccione<br>Sexo de las Víctimas:"),
          #             choices = npprDS_victimas_agrupados$Sexo,
          #             selected = npprDS_victimas_agrupados$Sexo,
          #             id = "npprDS_victimas_agrupados_sexo"
          #           )
          #         ),
          #         
          #         # AÑO
          #         div(
          #           class = "filter-box",
          #           
          #           createPickerFilter(
          #             label = "Seleccione año(s):",
          #             choices = npprDS_victimas_agrupados$Año,
          #             selected = npprDS_victimas_agrupados$Año,
          #             id = "npprDS_victimas_agrupados_año"
          #           )
          #         ),
          #         
          #         # MOSTRAR DATOS
          #         div(
          #           class = "filter-switch",
          #           
          #           showDataToggle("showTable_npprDS_victimas_agrupados")
          #         )
          #       )
          #     ),
          #     
          #     # TABLA + INFORMACIÓN
          #     div(
          #       class = "bottom-row",
          #       
          #       # TABLA DE DATOS
          #       uiOutput("dataTableUI_npprDS_victimas_agrupados"),
          #       
          #       # INFORMACIÓN
          #       div(
          #         class = "info-column",
          #         
          #         # NOTA IMPORTANTE
          #         div(
          #           class = "info-card",
          #           
          #           h4(
          #             class = "info-card-title",
          #             actualizacion_policia5
          #           ),
          #           
          #           p(
          #             paste(
          #               "Los datos representados corresponden a las víctimas",
          #               "y ofensores de delitos sexuales por sexo y grupo de edad,",
          #               "desde el año natural 2019 al 2026.",
          #               "Los datos de 2026 son preliminares."
          #             )
          #           )
          #         ),
          #         
          #         # FUENTE DE LOS DATOS
          #         div(
          #           class = "source-card",
          #           
          #           h4(
          #             class = "source-card-title",
          #             "Fuente de los datos"
          #           ),
          #           
          #           p(
          #             tags$a(
          #               href = "https://www.dsp.pr.gov/negociados/negociado-de-la-policia-de-puerto-rico",
          #               target = "_blank",
          #               rel = "noopener noreferrer",
          #               "Policía de Puerto Rico",
          #               class = "source-link"
          #             )
          #           )
          #         )
          #       )
          #     )
          #   )
          # ),
          
          #### tab para el barplot de datos de casos de delitos sexuales por region (npprDS_region) ####
          # tabPanel(
          #   lowercaseTitle("Mapas de casos de delitos sexuales"),
          #   br(), br(),
          #   # Menu sidebar con widgets
          #   sidebarLayout(
          #     sidebarPanel(
          #       # botón para seleccionar filtrado
          #       # selectInput("select_avp_mapaAvp_visualizacion", "Seleccione Visualización:",
          #       #             choices = c("Región", "Municipios"),
          #       #             selected = "Región"),
          #       
          #       # Botón para seleccionar el año
          #       selectInput("select_mapa_npprDS_region_año", "Seleccione Año:",
          #                   choices = levels(mapa_npprDS_region$Año),
          #                   selected = 1),
          #       
          #       # Centrar el checkbox y la tabla
          #       div(
          #         style = "flex: 0.7; display: flex; justify-content: center;",
          #         
          #         # Checkbox para mostrar/ocultar la tabla de datos
          #         showDataCheckbox("showTable_npprDS_region"),
          #       ),
          #       # Output UI para la tabla de datos
          #       uiOutput("dataTableUI_npprDS_region")
          #       
          #     ),
          #     
          #     # Sección principal con los gráficos
          #     mainPanel(
          #       fluidRow(
          #         column(12, 
          #                div(id = "scrollable-plot", 
          #                    div(id = "plot-title", uiOutput("plot_title_npprDS_region")),
          #                    # Mapa 1: Víctimas: Mujeres
          #                    h5("Víctimas: Mujeres", style = "text-align: center; margin-top: 10px;"),
          #                    leafletOutput("map_npprDS_victimas_mujeres", height = "300px"),
          #                    tags$div(style = "margin-top: 10px;"),
          #                    # Mapa 2: Víctimas: Hombres
          #                    h5("Víctimas: Hombres", style = "text-align: center; margin-top: 10px;"),
          #                    leafletOutput("map_npprDS_victimas_hombres", height = "300px"),
          #                    tags$div(style = "margin-top: 10px;"),
          #                    # Mapa 3: Ofensores: Mujeres
          #                    h5("Ofensores: Mujeres", style = "text-align: center; margin-top: 10px;"),
          #                    leafletOutput("map_npprDS_ofensores_mujeres", height = "300px"),
          #                    tags$div(style = "margin-top: 10px;"),
          #                    # Mapa 4: Ofensores: Hombres
          #                    h5("Ofensores: Hombres", style = "text-align: center; margin-top: 10px;"),
          #                    leafletOutput("map_npprDS_ofensores_hombres", height = "300px"),
          #                    height = "100%"))
          #       ),
          #       tags$div(style = "padding-bottom: 10px;"),
          #       tags$div(
          #         style = "padding-bottom: 10px;",
          #         div(
          #           class = "card",
          #           style = "padding: 15px;color: white; background-color: #3e3f3a; border-radius: 5px; margin-top: 0; width: 100%;",
          #           h4(
          #             strong(actualizacion_policia6, style="margin: 0px;") 
          #           ),
          #           p(
          #             "Los datos representados en este mapa corresponden al
          #             total de casos de deitos sexuales por región del
          #             Negociado de la Policia desde el año 2019 al 2026. 
          #             Los datos del 2026 son preliminares.",
          #             
          #             style = "font-size: 16px;padding: 0px;" 
          #           )
          #         )
          #       )
          #     )
          #   )
          # ), 
          
          tabPanel(
            lowercaseTitle("Mapas de casos de delitos sexuales"),
            
            div(
              class = "dashboard-container",
              
              # MAPAS
              div(
                class = "maps-card",
                
                div(
                  class = "plot-title",
                  uiOutput("plot_title_npprDS_region")
                ),
                
                # MAPA 1: VÍCTIMAS MUJERES
                div(
                  class = "map-section",
                  
                  h5(
                    "Víctimas: Mujeres",
                    style = "text-align: center; margin-top: 10px;"
                  ),
                  
                  leafletOutput(
                    "map_npprDS_victimas_mujeres",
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
                    "map_npprDS_victimas_hombres",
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
                    "map_npprDS_ofensores_mujeres",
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
                    "map_npprDS_ofensores_hombres",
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
                      "select_mapa_npprDS_region_año",
                      "Seleccione Año:",
                      choices = levels(mapa_npprDS_region$Año),
                      selected = 1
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
            total de casos de delitos sexuales por región del
            Negociado de la Policía desde el año natural 2019 al 2026.
            Los datos de 2026 son preliminares."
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
          
          
          
          
          #### tab para el barplot de datos de casos de delitos sexuales por relacion Ofensor/Victima (npprDS_relacion) ####
          # tabPanel(
          #   lowercaseTitle("Delitos Sexuales por relación Ofensor/Víctima"),
          #   br(), br(),
          # 
          #   sidebarLayout(
          #     sidebarPanel(
          #       style = "display: flex; flex-direction: column; align-items: center;",
          # 
          #       # # seleccionar valor de la variable
          #       div(
          #         style = "width: 100%; display: flex; justify-content: center; margin-bottom: 20px;",
          #         div(
          #           style = "text-align: center; display: inline-block;",
          #           # botón para seleccionar edad
          #           createDropdownCheckbox_region(
          #             label = HTML("Seleccione <br>Región:"),
          #             choices = npprDS_relacion$Región,
          #             selected = NULL,
          #             id = "npprDS_relacion_region"
          #           ),
          # 
          #           # botón para seleccionar el sexo
          #           createDropdownCheckbox(
          #             label = HTML("Seleccione <br>Tipo de Relación:"),
          #             choices = npprDS_relacion$Relación,
          #             selected = npprDS_relacion$Relación,
          #             id = "npprDS_relacion_relacion"
          #           )
          #         )
          #       ),
          # 
          #       div(
          #         style = "width: 100%; display: flex; flex-direction: column; align-items: center; padding-top: 0px;",
          #         div(
          #           style = "width: 100%; display: flex; justify-content: center; align-items: center;",
          #           div(
          #             style = "flex: 1; display: flex; justify-content: center; margin-right: 10px",
          #             # botón para seleccionar año
          #             createDropdownCheckbox(
          #               label = "Seleccione Año(s):",
          #               choices = npprDS_relacion$Año,
          #               selected = npprDS_relacion$Año,
          #               id = "npprDS_relacion_año"
          #             )
          #           ),
          #           div(
          #             style = "flex: 1; display: flex; justify-content: center; margin-left: 0px;",
          #             showDataCheckbox("showTable_npprDS_relacion")
          #           )
          #         )
          #       ),
          # 
          #       # Output UI para la tabla de datos
          #       uiOutput("dataTableUI_npprDS_relacion")
          # 
          #     ),
          # 
          #     # Sección principal con los gráficos
          #     mainPanel(
          #       style = "height: calc(100vh - 150px); padding-bottom: 10px;",
          #       fluidRow(
          #         column(12,
          #                div(id = "scrollable-plot",
          #                    div(id = "plot-title", uiOutput("plot_title_npprDS_relacion")),
          #                    plotlyOutput("barPlot_npprDS_relacion"),  height = "100%"))
          #       ),
          #       tags$div(style = "padding-bottom: 10px;"),
          #       tags$div(
          #         style = "padding-bottom: 10px;",
          #         div(
          #           class = "card",
          #           style = "padding: 15px;color: white; background-color: #3e3f3a; border-radius: 5px; margin-top: 0; width: 100%;",
          #           h4(
          #             strong(actualizacion_policia6, style="margin: 0px;")
          #           ),
          #           uiOutput("texto_npprDS_relacion")
          #         )
          #       )
          #     )
          #   )
          # ),
          
          tabPanel(
            lowercaseTitle("Delitos Sexuales por relación Ofensor/Víctima"),
            
            div(
              class = "dashboard-container",
              
              # GRÁFICA
              div(
                class = "dashboard-card plot-card",
                
                div(
                  id = "plot-title",
                  uiOutput("plot_title_npprDS_relacion")
                ),
                
                div(
                  plotlyOutput(
                    "barPlot_npprDS_relacion",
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
                      choices = npprDS_relacion$Región,
                      selected = NULL,
                      id = "npprDS_relacion_region"
                    )
                  ),
                  
                  # TIPO DE RELACIÓN
                  div(
                    class = "filter-box",
                    
                    createPickerFilter(
                      label = HTML("Seleccione<br>Tipo de Relación:"),
                      choices = npprDS_relacion$Relación,
                      selected = npprDS_relacion$Relación,
                      id = "npprDS_relacion_relacion"
                    )
                  ),
                  
                  # AÑO
                  div(
                    class = "filter-box",
                    
                    createPickerFilter(
                      label = "Seleccione año(s):",
                      choices = npprDS_relacion$Año,
                      selected = npprDS_relacion$Año,
                      id = "npprDS_relacion_año"
                    )
                  ),
                  
                  # MOSTRAR DATOS
                  div(
                    class = "filter-switch",
                    
                    showDataToggle("showTable_npprDS_relacion")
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
                      (tasa por cada 100,000 mujeres)."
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
          
          #### tab para el barplot de datos de casos de delitos sexuales por tipo de delito y sexo (npprDS_tiposdelitos) ####
          # tabPanel(
          #   lowercaseTitle("Delitos Sexuales por tipo de delito y sexo"),
          #   br(), br(),
          #   
          #   sidebarLayout(
          #     sidebarPanel(
          #       style = "display: flex; flex-direction: column; align-items: center;",
          #       
          #       # # seleccionar valor de la variable
          #       div(
          #         style = "width: 100%; display: flex; justify-content: center; margin-bottom: 20px;",  
          #         div(
          #           style = "text-align: center; display: inline-block;", 
          #           # botón para seleccionar edad
          #           createDropdownCheckbox(
          #             label = HTML("Seleccione <br>Delito:"),
          #             choices = npprDS_tiposdelitos$Delitos,
          #             selected = npprDS_tiposdelitos$Delitos,
          #             id = "npprDS_tiposdelitos_delito"
          #           ),
          #           # botón para seleccionar el sexo
          #           createDropdownCheckbox(
          #             label = HTML("Seleccione <br>Sexo de las Víctimas:"),
          #             choices = npprDS_tiposdelitos$Sexo,
          #             selected = npprDS_tiposdelitos$Sexo,
          #             id = "npprDS_tiposdelitos_sexo"
          #           )
          #         )
          #       ),
          #       
          #       div(
          #         style = "width: 100%; display: flex; flex-direction: column; align-items: center; padding-top: 0px;",
          #         div(
          #           style = "width: 100%; display: flex; justify-content: center; align-items: center;",
          #           div(
          #             style = "flex: 1; display: flex; justify-content: center; margin-right: 10px",
          #             # botón para seleccionar año
          #             createDropdownCheckbox(
          #               label = "Seleccione Año(s):",
          #               choices = npprDS_tiposdelitos$Año,
          #               selected = npprDS_tiposdelitos$Año,
          #               id = "npprDS_tiposdelitos_año"
          #             )
          #           ),
          #           div(
          #             style = "flex: 1; display: flex; justify-content: center; margin-left: 0px;", 
          #             showDataCheckbox("showTable_npprDS_tiposdelitos")
          #           )
          #         )
          #       ),
          #       
          #       # Output UI para la tabla de datos
          #       uiOutput("dataTableUI_npprDS_tiposdelitos")
          #       
          #     ),
          #     
          #     # Sección principal con los gráficos
          #     mainPanel(
          #       style = "height: calc(100vh - 150px); padding-bottom: 10px;",
          #       fluidRow(
          #         column(12, 
          #                div(id = "scrollable-plot", 
          #                    div(id = "plot-title", uiOutput("plot_title_npprDS_tiposdelitos")),
          #                    plotlyOutput("barPlot_npprDS_tiposdelitos"),  height = "100%"))
          #       ),
          #       tags$div(style = "padding-bottom: 10px;"),
          #       tags$div(
          #         style = "padding-bottom: 10px;",
          #         div(
          #           class = "card",
          #           style = "padding: 15px;color: white; background-color: #3e3f3a; border-radius: 5px; margin-top: 0; width: 100%;",
          #           h4(
          #             strong(actualizacion_policia7, style="margin: 0px;") 
          #           ),
          #           p(
          #             "Los datos representados en esta gráfica corresponden a los
          #              datos de casos de víctimas de delitos sexuales (por sexo y tipo de delito) 
          #              a nivel Isla desde el año natural 2019 al 2026. Los datos 
          #             del 2026 son preliminares.",
          #             
          #             style = "font-size: 16px;padding: 0px;" 
          #           )
          #         )
          #       )
          #     )
          #   )
          # ), 
          
          
          
          tabPanel(
            lowercaseTitle("Delitos Sexuales por tipo de delito y sexo"),
            
            div(
              class = "dashboard-container",
              
              # GRÁFICA
              div(
                class = "dashboard-card plot-card",
                
                div(
                  id = "plot-title",
                  uiOutput("plot_title_npprDS_tiposdelitos")
                ),
                
                div(
                  plotlyOutput(
                    "barPlot_npprDS_tiposdelitos",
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
                      choices = npprDS_tiposdelitos$Delitos,
                      selected = delitos_iniciales,
                      id = "npprDS_tiposdelitos_delito"
                    )
                  ),
                  
                  # SEXO DE LAS VÍCTIMAS
                  div(
                    class = "filter-box",
                    
                    createPickerFilter(
                      label = HTML("Seleccione<br>Sexo de las Víctimas:"),
                      choices = npprDS_tiposdelitos$Sexo,
                      selected = npprDS_tiposdelitos$Sexo,
                      id = "npprDS_tiposdelitos_sexo"
                    )
                  ),
                  
                  # AÑO
                  div(
                    class = "filter-box",
                    
                    createPickerFilter(
                      label = "Seleccione año(s):",
                      choices = npprDS_tiposdelitos$Año,
                      selected = npprDS_tiposdelitos$Año,
                      id = "npprDS_tiposdelitos_año"
                    )
                  ),
                  
                  # MOSTRAR DATOS
                  div(
                    class = "filter-switch",
                    
                    showDataToggle("showTable_npprDS_tiposdelitos")
                  )
                )
              ),
              
              # TABLA + INFORMACIÓN
              div(
                class = "bottom-row",
                
                # TABLA DE DATOS
                uiOutput("dataTableUI_npprDS_tiposdelitos"),
                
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
                        "Los datos del 2026 son preliminares."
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
          
          #### tab para el mapa de incidentes de violencia doméstica por área policiaca (inciMapa) ####
          # tabPanel(
          #   lowercaseTitle("inciMapa"),
          # 
          #   # Título del Tab
          #   titlePanel("Incidentes de violencia doméstica por área policíaca (desde enero de 2021 a abril de 2023)"),
          # 
          #   # Fuente de Datos, Actualización
          #   tags$span("Fuente: Negociado de Policía de Puerto Rico"), tags$br(),
          #   #tags$span("Actualización Datos:  ", actualizacion_policiaA), tags$br(),
          # 
          #   # Menu sidebar con widgets
          #   sidebarLayout(
          #     sidebarPanel(
          # 
          #       # botón para seleccionar año
          #       selectInput("select_poli_inciMapa_año", "Seleccione Año:",
          #                   choices = levels(inciMapa$Año),
          #                   selected = 1),
          # 
          #       # createDropdownCheckbox(
          #       #   label = "Seleccionar Año:",
          #       #   choices = mapaDeli$Año,
          #       #   selected = NULL,
          #       #   id = "just_mapaDeli_año"
          #       # ),
          # 
          #     ),
          # 
          #     # Sección principal con los gráficos
          #     mainPanel(
          #       plotlyOutput("map_poli_inciMapa")
          #       #DTOutput("dataTable_poli_inciMapa")
          #     )
          #   )
          # ),
          
          #### tab de Publicaciones del Negociado de la Policia ####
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
                    sectionTitle("Negociado de la Policía", "24px")),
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
                  "RegionesPoliciácas", "RegionesPoliciacas.png", 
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
          # tabPanel(
          #   lowercaseTitle("Feminicidios por violencia doméstica"), 
          #   br(), br(),
          #     sidebarLayout(
          #       sidebarPanel(
          #         style = "display: flex; flex-direction: column; align-items: center;",
          #         
          #         div(
          #           style = "width: 100%; display: flex; flex-direction: column; align-items: center; padding-top: 0px; margin-bottom: 20px;",
          #           div(
          #             style = "width: 100%; display: flex; justify-content: center; align-items: center;",
          #             div(
          #               style = "flex: 1; display: flex; justify-content: center; margin-right: 10px",
          #               # botón para seleccionar el año
          #               createDropdownCheckbox(
          #                 label = "Seleccione Año(s):",
          #                 choices = opmFemiVD$Año,
          #                 selected = opmFemiVD$Año,
          #                 id = "opm_opmFemiVD_año"
          #               )
          #             ),
          #             div(
          #               style = "flex: 1; display: flex; justify-content: center; margin-left: 0px;", 
          #               showDataCheckbox("showTable_opm_opmFemiVD")
          #             )
          #           )
          #         ),
          #         
          #         # Output UI para la tabla de datos
          #         uiOutput("dataTableUI_opm_opmFemiVD")
          #         
          #       ),
          #     
          #     
          #     # Sección principal con los gráficos
          #     mainPanel(
          #       style = "height: calc(100vh - 150px); padding-bottom: 10px;",
          #       fluidRow(
          #         column(12,
          #                div(id = "scrollable-plot",
          #                    div(id = "plot-title", uiOutput("plot_title_opmFemiVD")),
          #                    plotlyOutput("linePlot_opm_opmFemiVD"),  height = "100%"))
          #       ),
          #       tags$div(style = "padding-bottom: 10px;"),
          #       tags$div(
          #         style = "padding-bottom: 10px;",
          #         div(
          #           class = "card",
          #           style = "padding: 15px;color: white; background-color: #3e3f3a; border-radius: 5px; margin-top: 0; width: 100%;",
          #           h4(
          #             strong(actualizacion_opm1, style="margin: 0px;") 
          #           ),
          #           p(
          #             "Los datos representados en esta gráfica corresponden a
          #             la tasa de asesinatos de mujeres por violencia doméstica, 
          #             desde el año natural 1990 al 2025 (Tasa x100,000 mujeres).",
          #             
          #             style = "font-size: 16px;padding: 0px;" 
          #           )
          #         )
          #       )
          #     )
          #     
          #   ),
          # ),
          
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
            (tasa por cada 100,000 mujeres)."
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
          # tabPanel(
          #   lowercaseTitle("Agresores según el tipo de situación"), 
          #   br(), br(),
          #   sidebarLayout(
          #     sidebarPanel(
          #       style = "display: flex; flex-direction: column; align-items: center;",
          #       
          #       # # seleccionar valor de la variable
          #       div(
          #         style = "width: 100%; display: flex; justify-content: center; margin-bottom: 20px;",  
          #         div(
          #           style = "text-align: center; display: inline-block;", 
          #           # botón para seleccionar el tipo de violencia
          #           createDropdownCheckbox(
          #             label = HTML("Seleccione<br> Tipo de Situación:"),
          #             choices = opmAgresores$Razón,
          #             selected = opmAgresores$Razón,
          #             id = "opm_opmAgresores_tipo"
          #           )
          #         )
          #       ),
          #       
          #       div(
          #         style = "width: 100%; display: flex; flex-direction: column; align-items: center; padding-top: 0px;",
          #         div(
          #           style = "width: 100%; display: flex; justify-content: center; align-items: center;",
          #           div(
          #             style = "flex: 1; display: flex; justify-content: center; margin-right: 10px",
          #             createDropdownCheckbox(
          #               label = "Seleccione Año(s):",
          #               choices = opmAgresores$Año,
          #               selected = opmAgresores$Año,
          #               id = "opm_opmAgresores_año"
          #             )
          #           ),
          #           div(
          #             style = "flex: 1; display: flex; justify-content: center; margin-left: 0px;", 
          #             showDataCheckbox("showTable_opm_opmAgresores")
          #           )
          #         )
          #       ),
          #       
          #       # Output UI para la tabla de datos
          #       uiOutput("dataTableUI_opm_opmAgresores")
          #       
          #     ),
          #     
          #     # Sección principal con los gráficos
          #     mainPanel(
          #       style = "height: calc(100vh - 150px); padding-bottom: 10px;",
          #       fluidRow(
          #         column(12, 
          #                div(id = "scrollable-plot", 
          #                    div(id = "plot-title", uiOutput("plot_title_opmAgresores")),
          #                    plotlyOutput("barPlot_opm_opmAgresores"),  height = "100%"))
          #       ),
          #       tags$div(style = "padding-bottom: 10px;"),
          #       tags$div(
          #         style = "padding-bottom: 10px;",
          #         div(
          #           class = "card",
          #           style = "padding: 15px;color: white; background-color: #3e3f3a; border-radius: 5px; margin-top: 0; width: 100%;",
          #           h4(
          #             strong(actualizacion_opm2, style="margin: 0px;") 
          #           ),
          #           p(
          #             "Los datos representados en esta gráfica corresponden a
          #             los agresores según el tipo de situación en el que estuvieron
          #             involucrados.",
          #             
          #             style = "font-size: 16px;padding: 0px;" 
          #           )
          #         )
          #       )
          #     )
          #   ),
          # ),
          # 
          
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
            estuvieron involucrados."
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
          # tabPanel(
          #   lowercaseTitle("Casos según razón para consulta"), 
          #   br(), br(),
          #     sidebarLayout(
          #       sidebarPanel(
          #         style = "display: flex; flex-direction: column; align-items: center;",
          #         
          #         # # seleccionar valor de la variable
          #         div(
          #           style = "width: 100%; display: flex; justify-content: center; margin-bottom: 20px;",  
          #           div(
          #             style = "text-align: center; display: inline-block;", 
          #             # botón para seleccionar el tipo de violencia
          #             createDropdownCheckbox(
          #               label = HTML("Seleccione<br>Razón para Consulta:"),
          #               choices = opmCasos$Razón,
          #               selected = opmCasos$Razón,
          #               id = "opm_opmCasos_tipo"
          #             )
          #           )
          #         ),
          #         
          #         div(
          #           style = "width: 100%; display: flex; flex-direction: column; align-items: center; padding-top: 0px;",
          #           div(
          #             style = "width: 100%; display: flex; justify-content: center; align-items: center;",
          #             div(
          #               style = "flex: 1; display: flex; justify-content: center; margin-right: 10px",
          #               createDropdownCheckbox(
          #               label = "Seleccione Año(s):",
          #               choices = opmCasos$Año,
          #               selected = opmCasos$Año,
          #               id = "opm_opmCasos_año"
          #              )
          #             ),
          #             div(
          #               style = "flex: 1; display: flex; justify-content: center; margin-left: 0px;", 
          #               showDataCheckbox("showTable_opm_opmCasos")
          #             )
          #           )
          #         ),
          #         
          #         # Output UI para la tabla de datos
          #         uiOutput("dataTableUI_opm_opmCasos")
          #         
          #       ),
          #       
          #     # Sección principal con los gráficos
          #     mainPanel(
          #       style = "height: calc(100vh - 150px); padding-bottom: 10px;",
          #       fluidRow(
          #         column(12, 
          #                div(id = "scrollable-plot", 
          #                    div(id = "plot-title", uiOutput("plot_title_opmCasos")),
          #                    plotlyOutput("barPlot_opm_opmCasos"),  height = "100%"))
          #       ),
          #       tags$div(style = "padding-bottom: 10px;"),
          #       tags$div(
          #         style = "padding-bottom: 10px;",
          #         div(
          #           class = "card",
          #           style = "padding: 15px;color: white; background-color: #3e3f3a; border-radius: 5px; margin-top: 0; width: 100%;",
          #           h4(
          #             strong(actualizacion_opm3, style="margin: 0px;") 
          #           ),
          #           p(
          #             "Los datos representados en esta gráfica corresponden a
          #             la población atendida mediante el programa CRIAS según 
          #             razón para consulta.",
          #             
          #             style = "font-size: 16px;padding: 0px;" 
          #           )
          #         )
          #       )
          #     )
          #   ),
          # ),
          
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
            razón para consulta."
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
          # tabPanel(
          #   lowercaseTitle("Género de las víctimas atendidas"),
          #   br(), br(),
          #     sidebarLayout(
          #       sidebarPanel(
          #         style = "display: flex; flex-direction: column; align-items: center;",
          #         
          #         # # seleccionar valor de la variable
          #         div(
          #           style = "width: 100%; display: flex; justify-content: center; margin-bottom: 20px;", 
          #           div(
          #             style = "text-align: center; display: inline-block;",  
          #             # botón para seleccionar el género de las victimas
          #             createDropdownCheckbox(
          #               label = "Seleccione Género(s):",
          #               choices = opmVic$Género,
          #               selected = opmVic$Género,
          #               id = "opm_opmVic_género"
          #             )
          #           )
          #         ),
          #         
          #         div(
          #           style = "width: 100%; display: flex; flex-direction: column; align-items: center; padding-top: 0px;",
          #           div(
          #             style = "width: 100%; display: flex; justify-content: center; align-items: center;",
          #             div(
          #               style = "flex: 1; display: flex; justify-content: center; margin-right: 10px",
          #               createDropdownCheckbox(
          #                 label = "Seleccione Año(s):",
          #                 choices = opmVic$Año,
          #                 selected = opmVic$Año,
          #                 id = "opm_opmVic_año"
          #               )
          #             ),
          #             div(
          #               style = "flex: 1; display: flex; justify-content: center; margin-left: 0px;", 
          #               showDataCheckbox("showTable_opm_opmVic")
          #             )
          #           )
          #         ),
          #         
          #         # Output UI para la tabla de datos
          #         uiOutput("dataTableUI_opm_opmVic")
          #         
          #       ),
          #     
          #     # Sección principal con los gráficos
          #     mainPanel(
          #       style = "height: calc(100vh - 150px); padding-bottom: 10px;",
          #       fluidRow(
          #         column(12, 
          #                div(id = "scrollable-plot", 
          #                    div(id = "plot-title", uiOutput("plot_title_opmVic")),
          #                    plotlyOutput("barPlot_opm_opmVic"),  height = "100%"))
          #       ),
          #       tags$div(style = "padding-bottom: 10px;"),
          #       tags$div(
          #         style = "padding-bottom: 10px;",
          #         div(
          #           class = "card",
          #           style = "padding: 15px;color: white; background-color: #3e3f3a; border-radius: 5px; margin-top: 0; width: 100%;",
          #           h4(
          #             strong(actualizacion_opm4, style="margin: 0px;") 
          #           ),
          #           p(
          #             "Los datos representados en esta gráfica corresponden a
          #             la identidad de género de víctimas asistidas por el programa CRIAS.",
          #             
          #             style = "font-size: 16px;padding: 0px;" 
          #           )
          #         )
          #       )
          #     )
          #   ),
          # ),
          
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
            programa CRIAS."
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
          # tabPanel(
          #   lowercaseTitle("Medio de orientación a las víctimas"),
          #   br(), br(),
          #     sidebarLayout(
          #       sidebarPanel(
          #         style = "display: flex; flex-direction: column; align-items: center;",
          #         
          #         # # seleccionar valor de la variable
          #         div(
          #           style = "width: 100%; display: flex; justify-content: center; margin-bottom: 20px;",  
          #           div(
          #             style = "text-align: center; display: inline-block;", 
          #             # botón para seleccionar el medio de orientación
          #             createDropdownCheckbox(
          #               label = HTML("Seleccione<br>el Medio de Orientación:"),
          #               choices = opmMedio$Orientación,
          #               selected = opmMedio$Orientación,
          #               id = "opm_opmMedio_medio"
          #             )
          #           )
          #         ),
          #         
          #         div(
          #           style = "width: 100%; display: flex; flex-direction: column; align-items: center; padding-top: 0px;",
          #           div(
          #             style = "width: 100%; display: flex; justify-content: center; align-items: center;",
          #             div(
          #               style = "flex: 1; display: flex; justify-content: center; margin-right: 10px",
          #               # botón para seleccionar el año
          #               createDropdownCheckbox(
          #                 label = "Seleccione Año(s):",
          #                 choices = opmMedio$Año,
          #                 selected = opmMedio$Año,
          #                 id = "opm_opmMedio_año"
          #               )
          #             ),
          #             div(
          #               style = "flex: 1; display: flex; justify-content: center; margin-left: 0px;", 
          #               showDataCheckbox("showTable_opm_opmMedio")
          #             )
          #           )
          #         ),
          #         
          #         # Output UI para la tabla de datos
          #         uiOutput("dataTableUI_opm_opmMedio")
          #         
          #       ),
          #     
          #     # Sección principal con los gráficos
          #     mainPanel(
          #       style = "height: calc(100vh - 150px); padding-bottom: 10px;",
          #       fluidRow(
          #         column(12, 
          #                div(id = "scrollable-plot", 
          #                    div(id = "plot-title", uiOutput("plot_title_opmMedio")),
          #                    plotlyOutput("barPlot_opm_opmMedio"),  height = "100%"))
          #       ),
          #       tags$div(style = "padding-bottom: 10px;"),
          #       tags$div(
          #         style = "padding-bottom: 10px;",
          #         div(
          #           class = "card",
          #           style = "padding: 15px;color: white; background-color: #3e3f3a; border-radius: 5px; margin-top: 0; width: 100%;",
          #           h4(
          #             strong(actualizacion_opm5, style="margin: 0px;") 
          #           ),
          #           p(
          #             "Los datos representados en esta gráfica corresponden a
          #             las orientaciones ofrecidas mediante el programa CRIAS.",
          #             
          #             style = "font-size: 16px;padding: 0px;" 
          #           )
          #         )
          #       )
          #     )
          #   ),
          # ),
          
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
            las orientaciones ofrecidas mediante el programa CRIAS."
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
          # tabPanel(
          #   lowercaseTitle("Servicios y alcance de la OPM"), 
          #   br(), br(),
          #     sidebarLayout(
          #       sidebarPanel(
          #         style = "display: flex; flex-direction: column; align-items: center;",
          #         
          #         # # seleccionar valor de la variable
          #         div(
          #           style = "width: 100%; display: flex; justify-content: center; margin-bottom: 20px;",  
          #           div(
          #             style = "text-align: center; display: inline-block;", 
          #             # botón para seleccionar el género de las victimas
          #             createDropdownCheckbox(
          #               label = HTML("Seleccione <br>el Tipo de Servicio:"),
          #               choices = opmServiciosMes$Servicio,
          #               selected = opmServiciosMes$Servicio,
          #               id = "opm_opmServiciosMes_tipo"
          #             )
          #           )
          #         ),
          #         
          #         div(
          #           style = "width: 100%; display: flex; flex-direction: column; align-items: center; padding-top: 0px;",
          #           div(
          #             style = "width: 100%; display: flex; justify-content: center; align-items: center;",
          #             div(
          #               style = "flex: 1; display: flex; justify-content: center; margin-right: 10px",
          #               # botón para seleccionar el año
          #               createDropdownCheckbox(
          #                 label = "Seleccione Año(s):",
          #                 choices = opmServiciosMes$Año,
          #                 selected = opmServiciosMes$Año,
          #                 id = "opm_opmServiciosMes_año"
          #               )
          #             ),
          #             div(
          #               style = "flex: 1; display: flex; justify-content: center; margin-left: 0px;", 
          #               showDataCheckbox("showTable_opm_opmServiciosMes")
          #             )
          #           )
          #         ),
          #         
          #         # Output UI para la tabla de datos
          #         uiOutput("dataTableUI_opm_opmServiciosMes")
          #         
          #       ),
          #     
          #     # Sección principal con los gráficos
          #     mainPanel(
          #       style = "height: calc(100vh - 150px); padding-bottom: 10px;",
          #       fluidRow(
          #         column(12, 
          #                div(id = "scrollable-plot", 
          #                    div(id = "plot-title", uiOutput("plot_title_opmServiciosMes")),
          #                    plotlyOutput("barPlot_opm_opmServiciosMes"),  height = "100%"))
          #       ),
          #       tags$div(style = "padding-bottom: 10px;"),
          #       tags$div(
          #         style = "padding-bottom: 10px;",
          #         div(
          #           class = "card",
          #           style = "padding: 15px;color: white; background-color: #3e3f3a; border-radius: 5px; margin-top: 0; width: 100%;",
          #           h4(
          #             strong(actualizacion_opm6, style="margin: 0px;") 
          #           ),
          #           p(
          #             "Los datos representados en esta gráfica corresponden a
          #             la población atendida, servicios ofrecidos y seguimientos
          #             de casos mediante el programa CRIAS. Una misma persona pudo 
          #             haber recibido más de un servicio alrededor de los años.",
          #             
          #             style = "font-size: 16px;padding: 0px;" 
          #           )
          #         )
          #       )
          #     )
          #   ),
          # ),
          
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
            pudo haber recibido más de un servicio a lo largo de los años."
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
          #### tab con datos del género de las víctimas (dcrCasosInv) ####
          #     tabPanel(
          #     lowercaseTitle("Supervisión Ley 54: programas comunitarios"), 
          #     br(), br(),
          #     sidebarLayout(
          #       sidebarPanel(
          #         style = "display: flex; flex-direction: column; align-items: center;",
          #         
          #         # # seleccionar valor de la variable
          #         div(
          #           style = "width: 100%; display: flex; justify-content: center; margin-bottom: 20px;", 
          #           div(
          #             style = "text-align: center; display: inline-block;", 
          #             # botón para seleccionar el sexo
          #             createDropdownCheckbox(
          #               label = "Seleccione el Sexo:",
          #               choices = dcrCasosInv_supervision$Sexo,
          #               selected = 1,
          #               id = "dcr_dcrCasosInv_sexo"
          #             ),
          #             # botón para seleccionar el tipo de investigación 
          #             # createDropdownCheckbox(
          #             #   label = HTML("Seleccione  el<br> Estado de Investigación:"),
          #             #   choices = dcrCasosInv_supervision$Estado,
          #             #   selected = dcrCasosInv_supervision$Estado,
          #             #   id = "dcr_dcrCasosInv_tipo"
          #             # )
          #           )
          #         ),
          #         
          #         div(
          #           style = "width: 100%; display: flex; flex-direction: column; align-items: center; padding-top: 0px;",
          #           div(
          #             style = "width: 100%; display: flex; justify-content: center; align-items: center;",
          #             div(
          #               style = "flex: 1; display: flex; justify-content: center; margin-right: 10px",
          #               # botón para seleccionar el año
          #               createDropdownCheckbox(
          #                 label = "Seleccione Año(s):",
          #                 choices = dcrCasosInv_supervision$Año,
          #                 selected = dcrCasosInv_supervision$Año,
          #                 id = "dcr_dcrCasosInv_year"
          #               )
          #             ),
          #             div(
          #               style = "flex: 1; display: flex; justify-content: center; margin-left: 0px;", 
          #               showDataCheckbox("showTable_dcr_dcrCasosInv")
          #             )
          #           )
          #         ),
          #         
          #         # Output UI para la tabla de datos
          #         uiOutput("dataTableUI_dcr_dcrCasosInv")
          #         
          #       ),
          #     
          #     # Sección principal con los gráficos
          #     mainPanel(
          #       style = "height: calc(100vh - 150px); padding-bottom: 10px;",
          #       fluidRow(
          #         column(12, 
          #                div(id = "scrollable-plot", 
          #                    div(id = "plot-title", uiOutput("plot_title_dcrCasosInv")),
          #                    plotlyOutput("barPlot_dcr_dcrCasosInv"),  height = "100%"))
          #       ),
          #       tags$div(style = "padding-bottom: 10px;"),
          #       tags$div(
          #         style = "padding-bottom: 10px;",
          #         div(
          #           class = "card",
          #           style = "padding: 15px;color: white; background-color: #3e3f3a; border-radius: 5px; margin-top: 0; width: 100%;",
          #           h4(
          #             strong(actualizacion_dcr1, style="margin: 0px;") 
          #           ),
          #           p(
          #             "Los datos representados en esta gráfica corresponden a
          #              los casos sentenciados en supervisión electrónica de ley 54 en programas alternos
          #             al confinamiento: Programas de Comunidad desde el año natural 2021 al 2025.",
          #             
          #             style = "font-size: 16px;padding: 0px;" 
          #           )
          #         )
          #       )
          #     )
          #   ),
          # ),
          
          #### tab con datos personas sentenciadas al Programa de Supervisión Electrónica (dcrSentenciadas) ####
          # tabPanel(
          #   lowercaseTitle("Sentencias por violencia doméstica"),
          #   br(), br(),
          #     sidebarLayout(
          #       sidebarPanel(
          #         style = "display: flex; flex-direction: column; align-items: center;",
          #         
          #         # # seleccionar valor de la variable
          #         div(
          #           style = "width: 100%; display: flex; justify-content: center; margin-bottom: 20px;",  
          #           div(
          #             style = "text-align: center; display: inline-block;", 
          #             # botón para seleccionar el tipo de investigación
          #             createDropdownCheckbox(
          #               label = "Seleccione el Estado del Caso:",
          #               choices = dcrSentenciadas$Estado,
          #               selected = dcrSentenciadas$Estado,
          #               id = "dcr_dcrSentenciadas_tipo"
          #             )
          #           )
          #         ),
          #         
          #         div(
          #           style = "width: 100%; display: flex; flex-direction: column; align-items: center; padding-top: 0px;",
          #           div(
          #             style = "width: 100%; display: flex; justify-content: center; align-items: center;",
          #             div(
          #               style = "flex: 1; display: flex; justify-content: center; margin-right: 10px",
          #               # botón para seleccionar el año
          #               createDropdownCheckbox(
          #                 label = "Seleccione Año(s):",
          #                 choices = dcrSentenciadas$Año,
          #                 selected = dcrSentenciadas$Año,
          #                 id = "dcr_dcrSentenciadas_year"
          #               )
          #             ),
          #             div(
          #               style = "flex: 1; display: flex; justify-content: center; margin-left: 0px;", 
          #               showDataCheckbox("showTable_dcr_dcrSentenciadas")
          #             )
          #           )
          #         ),
          #         
          #         # Output UI para la tabla de datos
          #         uiOutput("dataTableUI_dcr_dcrSentenciadas")
          #         
          #       ),
          #     
          #     # Sección principal con los gráficos
          #     mainPanel(
          #       style = "height: calc(100vh - 150px); padding-bottom: 10px;",
          #       fluidRow(
          #         column(12, 
          #                div(id = "scrollable-plot", 
          #                    div(id = "plot-title", uiOutput("plot_title_dcrSentenciadas")),
          #                    plotlyOutput("barPlot_dcr_dcrSentenciadas"),  height = "100%"))
          #       ),
          #       tags$div(style = "padding-bottom: 10px;"),
          #       tags$div(
          #         style = "padding-bottom: 10px;",
          #         div(
          #           class = "card",
          #           style = "padding: 15px;color: white; background-color: #3e3f3a; border-radius: 5px; margin-top: 0; width: 100%;",
          #           h4(
          #             strong(actualizacion_dcr2, style="margin: 0px;") 
          #           ),
          #           p(
          #             "Los datos representados en esta gráfica corresponden a
          #              las personas sentenciadas en programa de supervisión 
          #             electrónica por delitos de violencia doméstica por estado del caso 
          #             desde el año natural 2020 al 2023.",
          #             
          #             style = "font-size: 16px;padding: 0px;" 
          #           )
          #         )
          #       )
          #     )
          #   )
          # ),
          
          
          
          #### tab con datos de Programas Alternos al Confinamiento (Comunidad) (dcrAlternos) ####
          # tabPanel(
          #   lowercaseTitle("Programas Alternos al Confinamiento (Comunidad)"), 
          #   br(), br(),
          #   sidebarLayout(
          #     sidebarPanel(
          #       style = "display: flex; flex-direction: column; align-items: center;",
          #       
          #       # # seleccionar valor de la variable
          #       div(
          #         style = "width: 100%; display: flex; justify-content: center; margin-bottom: 20px;", 
          #         div(
          #           style = "text-align: center; display: inline-block;", 
          #           # botón para seleccionar el sexo
          #           createDropdownCheckbox(
          #             label = "Seleccione el Sexo:",
          #             choices = dcrAlternos$Sexo,
          #             selected = 1,
          #             id = "dcr_dcrAlternos_sexo"
          #           ),
          #           # botón para seleccionar el tipo de investigación 
          #           createDropdownCheckbox(
          #             label = HTML("Seleccione  el<br> Tipo de Supervisión:"),
          #             choices = dcrAlternos$Tipo,
          #             selected = dcrAlternos$Tipo,
          #             id = "dcr_dcrAlternos_tipo"
          #           )
          #         )
          #       ),
          #       
          #       div(
          #         style = "width: 100%; display: flex; flex-direction: column; align-items: center; padding-top: 0px;",
          #         div(
          #           style = "width: 100%; display: flex; justify-content: center; align-items: center;",
          #           div(
          #             style = "flex: 1; display: flex; justify-content: center; margin-right: 10px",
          #             # botón para seleccionar el año
          #             createDropdownCheckbox(
          #               label = "Seleccione Año(s):",
          #               choices = dcrAlternos$Año,
          #               selected = dcrAlternos$Año,
          #               id = "dcr_dcrAlternos_year"
          #             )
          #           ),
          #           div(
          #             style = "flex: 1; display: flex; justify-content: center; margin-left: 0px;", 
          #             showDataCheckbox("showTable_dcr_dcrAlternos")
          #           )
          #         )
          #       ),
          #       
          #       # Output UI para la tabla de datos
          #       uiOutput("dataTableUI_dcr_dcrAlternos")
          #       
          #     ),
          #     
          #     # Sección principal con los gráficos
          #     mainPanel(
          #       style = "height: calc(100vh - 150px); padding-bottom: 10px;",
          #       fluidRow(
          #         column(12, 
          #                div(id = "scrollable-plot", 
          #                    div(id = "plot-title", uiOutput("plot_title_dcrAlternos")),
          #                    plotlyOutput("barPlot_dcr_dcrAlternos"),  height = "100%"))
          #       ),
          #       tags$div(style = "padding-bottom: 10px;"),
          #       tags$div(
          #         style = "padding-bottom: 10px;",
          #         div(
          #           class = "card",
          #           style = "padding: 15px;color: white; background-color: #3e3f3a; border-radius: 5px; margin-top: 0; width: 100%;",
          #           h4(
          #             strong(actualizacion_dcr1, style="margin: 0px;") 
          #           ),
          #           p(
          #             "Los datos representados en esta gráfica corresponden al
          #              promedio anual de confinados por delito de violencia doméstica
          #              y tipo de supervisión bajo Programas Alternos al Confinamiento
          #              (Comunidad) desde el año natural 2024 al 2026.",
          #             
          #             style = "font-size: 16px;padding: 0px;" 
          #           )
          #         )
          #       )
          #     )
          #   ),
          # ),
          
          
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
                        "(Comunidad) desde el año natural 2024 al 2026."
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
          # tabPanel(
          #   lowercaseTitle("Programa de Servicios con Antelación al Juicio"), 
          #   br(), br(),
          #   sidebarLayout(
          #     sidebarPanel(
          #       style = "display: flex; flex-direction: column; align-items: center;",
          #       
          #       # # seleccionar valor de la variable
          #       div(
          #         style = "width: 100%; display: flex; justify-content: center; margin-bottom: 20px;", 
          #         div(
          #           style = "text-align: center; display: inline-block;", 
          #           # botón para seleccionar el sexo
          #           createDropdownCheckbox(
          #             label = "Seleccione el Sexo:",
          #             choices = dcrPSAJ$Sexo,
          #             selected = 1,
          #             id = "dcr_dcrPSAJ_sexo"
          #           ),
          #           # botón para seleccionar el tipo de investigación 
          #           createDropdownCheckbox(
          #             label = HTML("Seleccione  el<br> Tipo de Supervisión:"),
          #             choices = dcrPSAJ$Tipo,
          #             selected = dcrPSAJ$Tipo,
          #             id = "dcr_dcrPSAJ_tipo"
          #           )
          #         )
          #       ),
          #       
          #       div(
          #         style = "width: 100%; display: flex; flex-direction: column; align-items: center; padding-top: 0px;",
          #         div(
          #           style = "width: 100%; display: flex; justify-content: center; align-items: center;",
          #           div(
          #             style = "flex: 1; display: flex; justify-content: center; margin-right: 10px",
          #             # botón para seleccionar el año
          #             createDropdownCheckbox(
          #               label = "Seleccione Año(s):",
          #               choices = dcrPSAJ$Año,
          #               selected = dcrPSAJ$Año,
          #               id = "dcr_dcrPSAJ_year"
          #             )
          #           ),
          #           div(
          #             style = "flex: 1; display: flex; justify-content: center; margin-left: 0px;", 
          #             showDataCheckbox("showTable_dcr_dcrPSAJ")
          #           )
          #         )
          #       ),
          #       
          #       # Output UI para la tabla de datos
          #       uiOutput("dataTableUI_dcr_dcrPSAJ")
          #       
          #     ),
          #     
          #     # Sección principal con los gráficos
          #     mainPanel(
          #       style = "height: calc(100vh - 150px); padding-bottom: 10px;",
          #       fluidRow(
          #         column(12, 
          #                div(id = "scrollable-plot", 
          #                    div(id = "plot-title", uiOutput("plot_title_dcrPSAJ")),
          #                    plotlyOutput("barPlot_dcr_dcrPSAJ"),  height = "100%"))
          #       ),
          #       tags$div(style = "padding-bottom: 10px;"),
          #       tags$div(
          #         style = "padding-bottom: 10px;",
          #         div(
          #           class = "card",
          #           style = "padding: 15px;color: white; background-color: #3e3f3a; border-radius: 5px; margin-top: 0; width: 100%;",
          #           h4(
          #             strong(actualizacion_dcr2, style="margin: 0px;") 
          #           ),
          #           p(
          #             "Los datos representados en esta gráfica corresponden al
          #              promedio anual de confinados por delito de violencia doméstica
          #              y tipo de supervisión bajo Programa de Servicios con Antelación
          #             al Juicio desde el año natural 2024 al 2026.",
          #             
          #             style = "font-size: 16px;padding: 0px;" 
          #           )
          #         )
          #       )
          #     )
          #   ),
          # ),
          # 
          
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
                        "al Juicio desde el año natural 2024 al 2026"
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
          # tabPanel(
          #   lowercaseTitle("Casos activos del Programa de Evaluación y Asesoramiento"),
          #   br(), br(),
          #   sidebarLayout(
          #     sidebarPanel(
          #       style = "display: flex; flex-direction: column; align-items: center;",
          #       
          #       # # seleccionar valor de la variable
          #       div(
          #         style = "width: 100%; display: flex; justify-content: center; margin-bottom: 20px;",  
          #         div(
          #           style = "text-align: center; display: inline-block;", 
          #           # botón para seleccionar el tipo de investigación
          #           createDropdownCheckbox(
          #             label = "Seleccione el Programa:",
          #             choices = dcrPEA$Programa,
          #             selected = dcrPEA$Programa,
          #             id = "dcr_dcrPEA_programa"
          #           )
          #         )
          #       ),
          #       
          #       div(
          #         style = "width: 100%; display: flex; flex-direction: column; align-items: center; padding-top: 0px;",
          #         div(
          #           style = "width: 100%; display: flex; justify-content: center; align-items: center;",
          #           div(
          #             style = "flex: 1; display: flex; justify-content: center; margin-right: 10px",
          #             # botón para seleccionar el año
          #             createDropdownCheckbox(
          #               label = "Seleccione Año(s):",
          #               choices = dcrPEA$Año,
          #               selected = dcrPEA$Año,
          #               id = "dcr_dcrPEA_year"
          #             )
          #           ),
          #           div(
          #             style = "flex: 1; display: flex; justify-content: center; margin-left: 0px;", 
          #             showDataCheckbox("showTable_dcr_dcrPEA")
          #           )
          #         )
          #       ),
          #       
          #       # Output UI para la tabla de datos
          #       uiOutput("dataTableUI_dcr_dcrPEA")
          #       
          #     ),
          #     
          #     # Sección principal con los gráficos
          #     mainPanel(
          #       style = "height: calc(100vh - 150px); padding-bottom: 10px;",
          #       fluidRow(
          #         column(12, 
          #                div(id = "scrollable-plot", 
          #                    div(id = "plot-title", uiOutput("plot_title_dcrPEA")),
          #                    plotlyOutput("barPlot_dcr_dcrPEA"),  height = "100%"))
          #       ),
          #       tags$div(style = "padding-bottom: 10px;"),
          #       tags$div(
          #         style = "padding-bottom: 10px;",
          #         div(
          #           class = "card",
          #           style = "padding: 15px;color: white; background-color: #3e3f3a; border-radius: 5px; margin-top: 0; width: 100%;",
          #           h4(
          #             strong(actualizacion_dcr4, style="margin: 0px;") 
          #           ),
          #           p(
          #             "Los datos representados en esta gráfica corresponden al
          #             resumen de casos activos al finalizar el año para el 
          #             Programa de Evaluación y Asesoramiento y los cuatro
          #             tipos de tratamientos grupales e individuales. Los datos
          #             del 2025 son preliminares (junio)",
          #             
          #             style = "font-size: 16px;padding: 0px;" 
          #           )
          #         )
          #       )
          #     )
          #   )
          # ),
          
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
            tipos de tratamientos grupales e individuales. Los datos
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
          # tabPanel(
          #   lowercaseTitle("Aprendiendo a Vivir sin Violencia"),
          #   br(), br(),
          # 
          #   sidebarLayout(
          #     sidebarPanel(
          #       style = "display: flex; flex-direction: column; align-items: center;",
          # 
          #       # # seleccionar valor de la variable
          #       div(
          #         style = "width: 100%; display: flex; justify-content: center; margin-bottom: 20px;",
          #         div(
          #           style = "text-align: center; display: inline-block;",
          #           # botón para seleccionar tipo de maltrato
          #           createDropdownCheckbox_region(
          #             label = HTML("Seleccione <br> Región:"),
          #             choices = dcrAAVSV$Región,
          #             selected = 1,
          #             id = "dcr_dcrAAVSV_region"
          #           ),
          #           createDropdownCheckbox(
          #             label = HTML("Seleccione <br>Tipo(s) de Delito:"),
          #             choices = dcrAAVSV$Delito,
          #             selected = dcrAAVSV$Delito,
          #             id = "dcr_dcrAAVSV_tipo"
          #           ),
          #           createDropdownCheckbox(
          #             label = HTML("Seleccione <br> Sexo del Participante:"),
          #             choices = dcrAAVSV$Sexo,
          #             selected = 1,
          #             id = "dcr_dcrAAVSV_sexo"
          #           )
          #         )
          #       ),
          # 
          #       div(
          #         style = "width: 100%; display: flex; flex-direction: column; align-items: center; padding-top: 0px;",
          #         div(
          #           style = "width: 100%; display: flex; justify-content: center; align-items: center;",
          #           div(
          #             style = "flex: 1; display: flex; justify-content: center; margin-right: 10px",
          #             # botón para seleccionar año
          #             createDropdownCheckbox(
          #               label = "Seleccionar Año:",
          #               choices = dcrAAVSV$Año,
          #               selected = NULL,
          #               id = "dcr_dcrAAVSV_año"
          #             )
          #           ),
          #           div(
          #             style = "flex: 1; display: flex; justify-content: center; margin-left: 0px;",
          #             showDataCheckbox("showTable_dcr_dcrAAVSV")
          #           )
          #         )
          #       ),
          # 
          #       # Output UI para la tabla de datos
          #       uiOutput("dataTableUI_dcr_dcrAAVSV")
          # 
          #     ),
          # 
          #     # Sección principal con los gráficos
          #     mainPanel(
          #       style = "height: calc(100vh - 150px); padding-bottom: 10px;",
          #       fluidRow(
          #         column(12,
          #                div(id = "scrollable-plot",
          #                    div(id = "plot-title", uiOutput("plot_title_dcrAAVSV")),
          #                    plotlyOutput("barPlot_dcr_dcrAAVSV"),  height = "100%"))
          #       ),
          #       tags$div(style = "padding-bottom: 10px;"),
          #       tags$div(
          #         style = "padding-bottom: 10px;",
          #         div(
          #           class = "card",
          #           style = "padding: 15px;color: white; background-color: #3e3f3a; border-radius: 5px; margin-top: 0; width: 100%;",
          #           h4(
          #             strong(actualizacion_dcr5, style="margin: 0px;")
          #           ),
          #           p(
          #             "Los datos representados en esta gráfica corresponden al
          #             resumen de casos activos al finalizar el año para el
          #             tratamiento Aprendiendo a Vivir sin Violencia (AAVSV) bajo
          #             el Programa de Evaluación y Asesoramiento. Los datos
          #             del 2025 son preliminares (junio)",
          # 
          #             style = "font-size: 16px;padding: 0px;"
          #           )
          #         )
          #       )
          #     )
          #   )
          # ),
          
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
                        "Los datos del 2025 son preliminares (junio)"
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
          # tabPanel(
          #   lowercaseTitle("Conviviendo sin Violencia en Comunidad"),
          #   br(), br(),
          #   
          #   sidebarLayout(
          #     sidebarPanel(
          #       style = "display: flex; flex-direction: column; align-items: center;",
          #       
          #       # # seleccionar valor de la variable
          #       div(
          #         style = "width: 100%; display: flex; justify-content: center; margin-bottom: 20px;", 
          #         div(
          #           style = "text-align: center; display: inline-block;",  
          #           # botón para seleccionar tipo de maltrato
          #           createDropdownCheckbox_region(
          #             label = HTML("Seleccione <br> Región:"),
          #             choices = dcrCSVC$Región,
          #             selected = 1,
          #             id = "dcr_dcrCSVC_region"
          #           ),
          #           createDropdownCheckbox(
          #             label = HTML("Seleccione <br>Tipo(s) de Delito:"),
          #             choices = dcrCSVC$Delito,
          #             selected = dcrCSVC$Delito,
          #             id = "dcr_dcrCSVC_tipo"
          #           ),
          #           createDropdownCheckbox(
          #             label = HTML("Seleccione <br> Sexo del Participante:"),
          #             choices = dcrCSVC$Sexo,
          #             selected = 1,
          #             id = "dcr_dcrCSVC_sexo"
          #           )
          #         )
          #       ),
          #       
          #       div(
          #         style = "width: 100%; display: flex; flex-direction: column; align-items: center; padding-top: 0px;",
          #         div(
          #           style = "width: 100%; display: flex; justify-content: center; align-items: center;",
          #           div(
          #             style = "flex: 1; display: flex; justify-content: center; margin-right: 10px",
          #             # botón para seleccionar año
          #             createDropdownCheckbox(
          #               label = "Seleccionar Año:",
          #               choices = dcrCSVC$Año,
          #               selected = NULL,
          #               id = "dcr_dcrCSVC_año"
          #             )
          #           ),
          #           div(
          #             style = "flex: 1; display: flex; justify-content: center; margin-left: 0px;", 
          #             showDataCheckbox("showTable_dcr_dcrCSVC")
          #           )
          #         )
          #       ),
          #       
          #       # Output UI para la tabla de datos
          #       uiOutput("dataTableUI_dcr_dcrCSVC")
          #       
          #     ),
          #     
          #     # Sección principal con los gráficos
          #     mainPanel(
          #       style = "height: calc(100vh - 150px); padding-bottom: 10px;",
          #       fluidRow(
          #         column(12, 
          #                div(id = "scrollable-plot", 
          #                    div(id = "plot-title", uiOutput("plot_title_dcrCSVC")),
          #                    plotlyOutput("barPlot_dcr_dcrCSVC"),  height = "100%"))
          #       ),
          #       tags$div(style = "padding-bottom: 10px;"),
          #       tags$div(
          #         style = "padding-bottom: 10px;",
          #         div(
          #           class = "card",
          #           style = "padding: 15px;color: white; background-color: #3e3f3a; border-radius: 5px; margin-top: 0; width: 100%;",
          #           h4(
          #             strong(actualizacion_dcr6, style="margin: 0px;") 
          #           ),
          #           p(
          #             "Los datos representados en esta gráfica corresponden al
          #                 resumen de casos activos al finalizar el año para el 
          #                 tratamiento Conviviendo sin Violencia en Comunidad (CSVC) bajo
          #                 el Programa de Evaluación y Asesoramiento. Los datos
          #                 del 2025 son preliminares (junio)",
          #             
          #             style = "font-size: 16px;padding: 0px;" 
          #           )
          #         )
          #       )
          #     )
          #   )
          # ),
          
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
                        "Los datos del 2025 son preliminares (junio)"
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
          # tabPanel(
          #   # lowercaseTitle("Órdenes de protección solicitadas por edad y región"), 
          #   lowercaseTitle("Órdenes de protección solicitadas por grupo de edad"), 
          #   br(), br(),
          #     sidebarLayout(
          #       sidebarPanel(
          #         style = "display: flex; flex-direction: column; align-items: center;",
          #         
          #         # # seleccionar valor de la variable
          #         div(
          #           style = "width: 100%; display: flex; justify-content: center; margin-bottom: 20px; ",  
          #           div(
          #             style = "text-align: center; display: inline-block;",  
          #             # botón para seleccionar el grupo de edad
          #             createDropdownCheckbox(
          #               label = HTML("Seleccione<br> Grupo(s) de Edad:"),
          #               choices = OP_148_SoliGrupEdad$Edad,
          #               selected = OP_148_SoliGrupEdad$Edad,
          #               id = "trib_OP_148_SoliGrupEdad_Edad"
          #             )
          #             ,
          #             # botón para seleccionar el distrito fiscal
          #             createDropdownCheckbox_region(
          #               label = HTML("Seleccione <br> Región Judicial:"),
          #               choices = OP_148_SoliGrupEdad$Región,
          #               selected = NULL,
          #               id = "trib_OP_148_SoliGrupEdad_Región"
          #             )
          #           )
          #         ),
          #         
          #         div(
          #           style = "width: 100%; display: flex; flex-direction: column; align-items: center; padding-top: 0px;",
          #           div(
          #             style = "width: 100%; display: flex; justify-content: center; align-items: center;",
          #             div(
          #               style = "flex: 1; display: flex; justify-content: center; margin-right: 10px",
          #               # botón para seleccionar el año
          #               createDropdownCheckbox_añoFiscal(
          #                 label = HTML("Seleccione <br> Año(s) Fiscal:"),
          #                 choices = OP_148_SoliGrupEdad$AñoFiscal,
          #                 selected = OP_148_SoliGrupEdad$AñoFiscal,
          #                 id = "trib_OP_148_SoliGrupEdad_AñoFiscal"
          #               )
          #             ),
          #             div(
          #               style = "flex: 1; display: flex; justify-content: center; margin-left: 0px;", 
          #               showDataCheckbox("showTable_OP_148_SoliGrupEdad")
          #             )
          #           )
          #         ),
          #         
          #         # Output UI para la tabla de datos
          #         uiOutput("dataTableUI_OP_148_SoliGrupEdad")
          #         
          #       ),
          #     
          #     # Sección principal con los gráficos
          #     mainPanel(
          #       style = "height: calc(100vh - 150px); padding-bottom: 10px;",
          #       fluidRow(
          #         column(12, 
          #                div(id = "scrollable-plot", 
          #                    div(id = "plot-title", uiOutput("plot_title_OP_148_SoliGrupEdad")),
          #                    plotlyOutput("barPlot_OP_148_SoliGrupEdad"),  height = "100%"))
          #       ),
          #       tags$div(style = "padding-bottom: 10px;"),
          #       tags$div(
          #         style = "padding-bottom: 10px;",
          #         div(
          #           class = "card",
          #           style = "padding: 15px;color: white; background-color: #3e3f3a; border-radius: 5px; margin-top: 0; width: 100%;",
          #           h4(
          #             strong(actualizacion_tribunales1, style="margin: 0px;") 
          #           ),
          #           uiOutput("texto_Solicitadas")
          #         )
          #       )
          #     )
          #   ),
          # ),
          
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
          # tabPanel(
          #   # lowercaseTitle("Órdenes de protección ex parte emitidas por delito cometido y región"), 
          #   lowercaseTitle("Órdenes de protección ex parte emitidas por delito cometido"), 
          #   br(), br(),
          #     sidebarLayout(
          #       sidebarPanel(
          #         style = "display: flex; flex-direction: column; align-items: center;",
          #         
          #         # # seleccionar valor de la variable
          #         div(
          #           style = "width: 100%; display: flex; justify-content: center; margin-bottom: 20px;", 
          #           div(
          #             style = "text-align: center; display: inline-block;",
          #             # botón para seleccionar el delito
          #             createDropdownCheckbox(
          #               label = HTML("Seleccione <br> Delito(s) Cometido:"),
          #               choices = OP_Ley148_ex_parteEmitidas$Delito,
          #               selected = OP_Ley148_ex_parteEmitidas$Delito,
          #               id = "trib_OP_Ley148_ex_parteEmitidas_Delito"
          #             )
          #             ,
          #             # botón para seleccionar la región fiscal
          #             createDropdownCheckbox_region(
          #               label = HTML("Seleccione <br> Región Judicial:"),
          #               choices = OP_Ley148_ex_parteEmitidas$Región,
          #               selected = NULL,
          #               id = "trib_OP_Ley148_ex_parteEmitidas_Región"
          #             )
          #           )
          #         ),
          #         
          #         div(
          #           style = "width: 100%; display: flex; flex-direction: column; align-items: center; padding-top: 0px;",
          #           div(
          #             style = "width: 100%; display: flex; justify-content: center; align-items: center;",
          #             div(
          #               style = "flex: 1; display: flex; justify-content: center; margin-right: 10px",
          #               # botón para seleccionar el año fiscal
          #               createDropdownCheckbox_añoFiscal(
          #                 label = HTML("Seleccione <br> Año(s) Fiscal:"),
          #                 choices = OP_Ley148_ex_parteEmitidas$AñoFiscal,
          #                 selected = OP_Ley148_ex_parteEmitidas$AñoFiscal,
          #                 id = "trib_OP_Ley148_ex_parteEmitidas_AñoFiscal"
          #               )
          #             ),
          #             div(
          #               style = "flex: 1; display: flex; justify-content: center; margin-left: 0px;", 
          #               showDataCheckbox("showTable_OP_Ley148_ex_parteEmitidas")
          #             )
          #           )
          #         ),
          #         
          #         # Output UI para la tabla de datos
          #         uiOutput("dataTableUI_OP_Ley148_ex_parteEmitidas")
          #         
          #       ),
          #     
          #     # Sección principal con los gráficos
          #     mainPanel(
          #       style = "height: calc(100vh - 150px); padding-bottom: 10px;",
          #       fluidRow(
          #         column(12, 
          #                div(id = "scrollable-plot", 
          #                    div(id = "plot-title", uiOutput("plot_title_OP_Ley148_ex_parteEmitidas")),
          #                    plotlyOutput("barPlot_OP_Ley148_ex_parteEmitidas"),  height = "100%"))
          #       ),
          #       tags$div(style = "padding-bottom: 10px;"),
          #       tags$div(
          #         style = "padding-bottom: 10px;",
          #         div(
          #           class = "card",
          #           style = "padding: 15px;color: white; background-color: #3e3f3a; border-radius: 5px; margin-top: 0; width: 100%;",
          #           h4(
          #             strong(actualizacion_tribunales2, style="margin: 0px;") 
          #           ),
          #           uiOutput("texto_exparteEmitidas")
          #         )
          #       )
          #     )
          #   ),
          # ),
          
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
          # tabPanel(
          #   lowercaseTitle("Órdenes de protección ex parte archivadas por razón y región"), 
          #   br(), br(),
          #     sidebarLayout(
          #       sidebarPanel(
          #         style = "display: flex; flex-direction: column; align-items: center;",
          #         
          #         # # seleccionar valor de la variable
          #         div(
          #           style = "width: 100%; display: flex; justify-content: center; margin-bottom: 20px;",  
          #           div(
          #             style = "text-align: center; display: inline-block;", 
          #             # botón para seleccionar la razón de archivado
          #             createDropdownCheckbox(
          #               label = "Seleccione Razón(s):",
          #               choices = OP_LEY148Archivadas$Razón,
          #               selected = OP_LEY148Archivadas$Razón,
          #               id = "trib_OP_LEY148Archivadas_Razón"
          #             ),
          #             # botón para seleccionar la región fiscal
          #             createDropdownCheckbox_region(
          #               label = "Seleccione Distrito(s) Fiscal:",
          #               choices = OP_LEY148Archivadas$Región,
          #               # selected = OP_LEY148Archivadas$Región,
          #               selected = NULL,
          #               id = "trib_OP_LEY148Archivadas_Región"
          #             )
          #           )
          #         ),
          #         
          #         div(
          #           style = "width: 100%; display: flex; flex-direction: column; align-items: center; padding-top: 0px;",
          #           div(
          #             style = "width: 100%; display: flex; justify-content: center; align-items: center;",
          #             div(
          #               style = "flex: 1; display: flex; justify-content: center; margin-right: 10px",
          #               # botón para seleccionar el año fiscal
          #               createDropdownCheckbox_añoFiscal(
          #                 label = HTML("Seleccione <br> Año(s) Fiscal:"),
          #                 choices = OP_LEY148Archivadas$AñoFiscal,
          #                 selected = OP_LEY148Archivadas$AñoFiscal,
          #                 id = "trib_OP_LEY148Archivadas_AñoFiscal"
          #               )
          #             ),
          #             div(
          #               style = "flex: 1; display: flex; justify-content: center; margin-left: 0px;", 
          #               showDataCheckbox("showTable_OP_LEY148Archivadas")
          #             )
          #           )
          #         ),
          #         
          #         # Output UI para la tabla de datos
          #         uiOutput("dataTableUI_OP_LEY148Archivadas")
          #         
          #       ),
          #     
          #     # Sección principal con los gráficos
          #     mainPanel(
          #       style = "height: calc(100vh - 150px); padding-bottom: 10px;",
          #       fluidRow(
          #         column(12, 
          #                div(id = "scrollable-plot", 
          #                    div(id = "plot-title", uiOutput("plot_title_OP_LEY148Archivadas")),
          #                    plotlyOutput("barPlot_OP_LEY148Archivadas"),  height = "100%"))
          #       ),
          #       tags$div(style = "padding-bottom: 10px;"),
          #       tags$div(
          #         style = "padding-bottom: 10px;",
          #         div(
          #           class = "card",
          #           style = "padding: 15px;color: white; background-color: #3e3f3a; border-radius: 5px; margin-top: 0; width: 100%;",
          #           h4(
          #             strong(actualizacion_tribunales3, style="margin: 0px;") 
          #           ),
          #           uiOutput("texto_exparteArchivadas")
          #         )
          #       )
          #     )
          #   ),
          # ),
          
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
          # tabPanel(
          #   lowercaseTitle("Órdenes de protección denegadas por razón de denegación y región"), 
          #   br(), br(),
          #     sidebarLayout(
          #       sidebarPanel(
          #         style = "display: flex; flex-direction: column; align-items: center;",
          #         
          #         # # seleccionar valor de la variable
          #         div(
          #           style = "width: 100%; display: flex; justify-content: center; margin-bottom: 20px;",  
          #           div(
          #             style = "text-align: center; display: inline-block;", 
          #             # botón para seleccionar la razón de archivado
          #             createDropdownCheckbox(
          #               label = "Seleccione Razón(s):",
          #               choices = OP_LEY148Denegadas$Razón,
          #               selected = OP_LEY148Denegadas$Razón,
          #               id = "trib_OP_LEY148Denegadas_Razón"
          #             ),
          #             customSeparator(),
          #             # botón para seleccionar la región fiscal
          #             createDropdownCheckbox_region(
          #               label = "Seleccione Región Judicial:",
          #               choices = OP_LEY148Denegadas$Región,
          #               # selected = OP_LEY148Denegadas$Región,
          #               selected = NULL,
          #               id = "trib_OP_LEY148Denegadas_Región"
          #             )
          #           )
          #         ),
          #         
          #         div(
          #           style = "width: 100%; display: flex; flex-direction: column; align-items: center; padding-top: 0px;",
          #           div(
          #             style = "width: 100%; display: flex; justify-content: center; align-items: center;",
          #             div(
          #               style = "flex: 1; display: flex; justify-content: center; margin-right: 10px",
          #               # botón para seleccionar el año fiscal
          #               createDropdownCheckbox_añoFiscal(
          #                 label = HTML("Seleccione <br> Año(s) Fiscal:"),
          #                 choices = OP_LEY148Denegadas$AñoFiscal,
          #                 selected = OP_LEY148Denegadas$AñoFiscal,
          #                 id = "trib_OP_LEY148Denegadas_AñoFiscal"
          #               )
          #             ),
          #             div(
          #               style = "flex: 1; display: flex; justify-content: center; margin-left: 0px;", 
          #               showDataCheckbox("showTable_OP_LEY148Denegadas")
          #             )
          #           )
          #         ),
          #         
          #         # Output UI para la tabla de datos
          #         uiOutput("dataTableUI_OP_LEY148Denegadas")
          #         
          #       ),
          #     
          #     # Sección principal con los gráficos
          #     mainPanel(
          #       style = "height: calc(100vh - 150px); padding-bottom: 10px;",
          #       fluidRow(
          #         column(12, 
          #                div(id = "scrollable-plot", 
          #                    div(id = "plot-title", uiOutput("plot_title_OP_LEY148Denegadas")),
          #                    plotlyOutput("barPlot_OP_LEY148Denegadas"),  height = "100%"))
          #       ),
          #       tags$div(style = "padding-bottom: 10px;"),
          #       tags$div(
          #         style = "padding-bottom: 10px;",
          #         div(
          #           class = "card",
          #           style = "padding: 15px;color: white; background-color: #3e3f3a; border-radius: 5px; margin-top: 0; width: 100%;",
          #           h4(
          #             strong(actualizacion_tribunales4, style="margin: 0px;") 
          #           ),
          #           uiOutput("texto_Denegadas")
          #         )
          #       )
          #     )
          #   ),
          # ),
          
          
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
          # tabPanel(
          #   # lowercaseTitle("Órdenes de protección emitidas por delito cometido y región"), 
          #   lowercaseTitle("Órdenes de protección emitidas por delito cometido"), 
          #   br(), br(),
          #     sidebarLayout(
          #       sidebarPanel(
          #         style = "display: flex; flex-direction: column; align-items: center;",
          #         
          #         # # seleccionar valor de la variable
          #         div(
          #           style = "width: 100%; display: flex; justify-content: center; margin-bottom: 20px;", 
          #           div(
          #             style = "text-align: center; display: inline-block;", 
          #             # botón para seleccionar la razón de archivado
          #             createDropdownCheckbox(
          #               label = HTML("Seleccione <br> Delito(s) Cometido:"),
          #               choices = OP_LEY148FinalEmitidas$Delito,
          #               selected = OP_LEY148FinalEmitidas$Delito,
          #               id = "trib_OP_LEY148FinalEmitidas_Delito"
          #             )
          #             ,
          #             createDropdownCheckbox_region(
          #               label = HTML("Seleccione <br> Región Judicial:"),
          #               choices = OP_LEY148FinalEmitidas$Región,
          #               selected = NULL,
          #               id = "trib_OP_LEY148FinalEmitidas_Región"
          #             )
          #           )
          #         ),
          #         
          #         div(
          #           style = "width: 100%; display: flex; flex-direction: column; align-items: center; padding-top: 0px;",
          #           div(
          #             style = "width: 100%; display: flex; justify-content: center; align-items: center;",
          #             div(
          #               style = "flex: 1; display: flex; justify-content: center; margin-right: 10px;",
          #               # botón para seleccionar el año fiscal
          #               createDropdownCheckbox_añoFiscal(
          #                 label = HTML("Seleccione <br> Año(s) Fiscal:"),
          #                 choices = OP_LEY148FinalEmitidas$AñoFiscal,
          #                 selected = OP_LEY148FinalEmitidas$AñoFiscal,
          #                 id = "trib_OP_LEY148FinalEmitidas_AñoFiscal"
          #               )
          #             ),
          #             div(
          #               style = "flex: 1; display: flex; justify-content: center; margin-left: 0px;", 
          #               showDataCheckbox("showTable_OP_LEY148FinalEmitidas")
          #             )
          #           )
          #         ),
          #         
          #         # Output UI para la tabla de datos
          #         uiOutput("dataTableUI_OP_LEY148FinalEmitidas")
          #         
          #       ),
          #     
          #     
          #     # Sección principal con los gráficos
          #     mainPanel(
          #       style = "height: calc(100vh - 150px); padding-bottom: 10px;",
          #       fluidRow(
          #         column(12, 
          #                div(id = "scrollable-plot", 
          #                    div(id = "plot-title", uiOutput("plot_title_OP_LEY148FinalEmitidas")),
          #                    plotlyOutput("barPlot_OP_LEY148FinalEmitidas"),  height = "100%"))
          #                    
          #                    # plotlyOutput("plot_OP_LEY148FinalEmitidas"),  height = "100%"))
          #               
          #       ),
          #       tags$div(style = "padding-bottom: 10px;"),
          #       tags$div(
          #         style = "padding-bottom: 10px;",
          #         div(
          #           class = "card",
          #           style = "padding: 15px;color: white; background-color: #3e3f3a; border-radius: 5px; margin-top: 0; width: 100%;",
          #           h4(
          #             strong(actualizacion_tribunales5, style="margin: 0px;") 
          #           ),
          #           uiOutput("texto_FinalEmitidas")
          #         )
          #       )
          #     )
          #   ),
          # ),
          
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
          # tabPanel(
          #   lowercaseTitle("Órdenes de protección emitidas por parte y sexo"),
          #   br(), br(),
          #     sidebarLayout(
          #       sidebarPanel(
          #         style = "display: flex; flex-direction: column; align-items: center;",
          # 
          #         # # seleccionar valor de la variable
          #         div(
          #           style = "width: 100%; display: flex; justify-content: center; margin-bottom: 20px;",
          #           div(
          #             style = "text-align: center; display: inline-block;",
          #             # botón para seleccionar la parte
          #             createDropdownCheckbox(
          #               label = "Seleccione Parte(s):",
          #               choices = OP_LEY148Genero$Parte,
          #               selected = OP_LEY148Genero$Parte,
          #               id = "trib_OP_LEY148Genero_Parte"
          #             ),
          #             # botón para seleccionar el sexo de la parte
          #             createDropdownCheckbox(
          #               label = "Seleccione Sexo:",
          #               choices = OP_LEY148Genero$Sexo,
          #               selected = OP_LEY148Genero$Sexo,
          #               id = "trib_OP_LEY148Genero_Sexo"
          #             )
          #           )
          #         ),
          # 
          #         div(
          #           style = "width: 100%; display: flex; flex-direction: column; align-items: center; padding-top: 0px;",
          #           div(
          #             style = "width: 100%; display: flex; justify-content: center; align-items: center;",
          #             div(
          #               style = "flex: 1; display: flex; justify-content: center; margin-right: 10px",
          #               # botón para seleccionar el año fiscal
          #               createDropdownCheckbox_añoFiscal(
          #                 label = HTML("Seleccione <br> Año(s) Fiscal:"),
          #                 choices = OP_LEY148Genero$AñoFiscal,
          #                 selected = OP_LEY148Genero$AñoFiscal,
          #                 id = "trib_OP_LEY148Genero_AñoFiscal"
          #               )
          #             ),
          #             div(
          #               style = "flex: 1; display: flex; justify-content: center; margin-left: 0px;",
          #               showDataCheckbox("showTable_OP_LEY148Genero")
          #             )
          #           )
          #         ),
          # 
          #         # Output UI para la tabla de datos
          #         uiOutput("dataTableUI_OP_LEY148Genero")
          # 
          #       ),
          # 
          #     # Sección principal con los gráficos
          #     mainPanel(
          #       style = "height: calc(100vh - 150px); padding-bottom: 10px;",
          #       fluidRow(
          #         column(12,
          #                div(id = "scrollable-plot",
          #                    div(id = "plot-title", uiOutput("plot_title_OP_LEY148Genero")),
          #                    plotlyOutput("barPlot_OP_LEY148Genero"),  height = "100%"))
          #       ),
          #       tags$div(style = "padding-bottom: 10px;"),
          #       tags$div(
          #         style = "padding-bottom: 10px;",
          #         div(
          #           class = "card",
          #           style = "padding: 15px;color: white; background-color: #3e3f3a; border-radius: 5px; margin-top: 0; width: 100%;",
          #           h4(
          #             strong(actualizacion_tribunales6, style="margin: 0px;")
          #           ),
          #           p(
          #             "Los datos representados en esta gráfica corresponden a
          #             las órdenes de protección emitidas bajo la Ley 148,
          #             por sexo, la parte y año fiscal. Los datos para cada año
          #             fiscal se identifican con el año en que finaliza el mismo,
          #             por ejemplo, para los datos del año fiscal 2020-2021,
          #             los datos son presentados como año fiscal 2021.",
          # 
          #             style = "font-size: 16px;padding: 0px;"
          #           )
          #         )
          #       )
          #     )
          #   ),
          # ),
          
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
            por ejemplo, para los datos del año fiscal 2020-2021,
            los datos son presentados como año fiscal 2021."
                    )
                  )
                )
              )
            )
          ),
          
          #### tab con datos de Movimiento de Casos Criminales de Violencia Doméstica (tribCasosCrim) ####
          # tabPanel(
          #   lowercaseTitle("Movimiento de casos criminales en Tribunal de Primera Instancia por Ley 54"), 
          #   br(), br(),
          #   sidebarLayout(
          #     sidebarPanel(
          #       style = "display: flex; flex-direction: column; align-items: center;",
          #       
          #       # # seleccionar valor de la variable
          #       div(
          #         style = "width: 100%; display: flex; justify-content: center; margin-bottom: 20px;", 
          #         div(
          #           style = "text-align: center; display: inline-block;",  
          #           # botón para seleccionar el Delito
          #           createDropdownCheckbox(
          #             label = "Seleccione Delito(s):",
          #             choices = tribCasosCrim$Delito,
          #             selected = tribCasosCrim$Delito,
          #             id = "trib_tribCasosCrim_Delito"
          #           ),
          #           # botón para seleccionar el estado del caso
          #           createDropdownCheckbox(
          #             label = "Seleccione Estado del Caso:",
          #             choices = tribCasosCrim$Casos,
          #             selected = 1,
          #             id = "trib_tribCasosCrim_Casos"
          #           )
          #         )
          #       ),
          #       
          #       div(
          #         style = "width: 100%; display: flex; flex-direction: column; align-items: center; padding-top: 0px;",
          #         div(
          #           style = "width: 100%; display: flex; justify-content: center; align-items: center;",
          #           div(
          #             style = "flex: 1; display: flex; justify-content: center; margin-right: 10px",
          #             # botón para seleccionar el año fiscal
          #             createDropdownCheckbox_añoFiscal(
          #               label = HTML("Seleccione <br> Año(s) Fiscal:"),
          #               choices = tribCasosCrim$AñoFiscal,
          #               selected = tribCasosCrim$AñoFiscal,
          #               id = "trib_tribCasosCrim_AñoFiscal"
          #             )
          #           ),
          #           div(
          #             style = "flex: 1; display: flex; justify-content: center; margin-left: 0px;", 
          #             showDataCheckbox("showTable_tribCasosCrim")
          #           )
          #         )
          #       ),
          #       
          #       # Output UI para la tabla de datos
          #       uiOutput("dataTableUI_tribCasosCrim")
          #       
          #     ),
          #     
          #     # Sección principal con los gráficos
          #     mainPanel(
          #       style = "height: calc(100vh - 150px); padding-bottom: 10px;",
          #       fluidRow(
          #         column(12, 
          #                div(id = "scrollable-plot", 
          #                    div(id = "plot-title", uiOutput("plot_title_tribCasosCrim")),
          #                    plotlyOutput("barPlot_tribCasosCrim"),  height = "100%"))
          #       ),
          #       tags$div(style = "padding-bottom: 10px;"),
          #       tags$div(
          #         style = "padding-bottom: 10px;",
          #         div(
          #           class = "card",
          #           style = "padding: 15px;color: white; background-color: #3e3f3a; border-radius: 5px; margin-top: 0; width: 100%;",
          #           h4(
          #             strong(actualizacion_tribunales7, style="margin: 0px;") 
          #           ),
          #           p(
          #             "Los datos representados en esta gráfica corresponden al
          #             movimiento de casos criminales de violencia doméstica en 
          #             el tribunal de primera instancia según la ley Núm. 54 
          #             por delito cometido y año fiscal. Los datos para cada año 
          #             fiscal se identifican con el año en que finaliza el mismo,
          #             por ejemplo, para los datos del año fiscal 2020-2021, 
          #             los datos son presentados como año fiscal 2021. Los datos 
          #             del 2026 son preliminares.",
          #             
          #             style = "font-size: 16px;padding: 0px;" 
          #           )
          #         )
          #       )
          #     )
          #   ),
          # ),
          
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
            por ejemplo, para los datos del año fiscal 2020-2021, 
            los datos son presentados como año fiscal 2021. Los datos 
            del 2026 son preliminares."
                    )
                  )
                )
              )
            )
          ),
          
          # tabPanel(
          #   lowercaseTitle("Movimiento de casos en Tribunal de Primera Instancia por Ley 54"), 
          #   br(), br(),
          #     sidebarLayout(
          #       sidebarPanel(
          #         style = "display: flex; flex-direction: column; align-items: center;",
          #         
          #         # # seleccionar valor de la variable
          #         div(
          #           style = "width: 100%; display: flex; justify-content: center; margin-bottom: 20px;", 
          #           div(
          #             style = "text-align: center; display: inline-block;",  
          #             # botón para seleccionar el Delito
          #             createDropdownCheckbox(
          #               label = "Seleccione Delito(s):",
          #               choices = tribCasosCrim$Delito,
          #               selected = tribCasosCrim$Delito,
          #               id = "trib_tribCasosCrim_Delito"
          #             ),
          #             # botón para seleccionar el estado del caso
          #             createDropdownCheckbox(
          #               label = "Seleccione Estado del Caso:",
          #               choices = tribCasosCrim$Casos,
          #               selected = 1,
          #               id = "trib_tribCasosCrim_Casos"
          #             )
          #           )
          #         ),
          #         
          #         div(
          #           style = "width: 100%; display: flex; flex-direction: column; align-items: center; padding-top: 0px;",
          #           div(
          #             style = "width: 100%; display: flex; justify-content: center; align-items: center;",
          #             div(
          #               style = "flex: 1; display: flex; justify-content: center; margin-right: 10px",
          #               # botón para seleccionar el año fiscal
          #               createDropdownCheckbox_añoFiscal(
          #                 label = HTML("Seleccione <br> Año(s) Fiscal:"),
          #                 choices = tribCasosCrim$AñoFiscal,
          #                 selected = tribCasosCrim$AñoFiscal,
          #                 id = "trib_tribCasosCrim_AñoFiscal"
          #               )
          #             ),
          #             div(
          #               style = "flex: 1; display: flex; justify-content: center; margin-left: 0px;", 
          #               showDataCheckbox("showTable_tribCasosCrim")
          #             )
          #           )
          #         ),
          #         
          #         # Output UI para la tabla de datos
          #         uiOutput("dataTableUI_tribCasosCrim")
          #         
          #       ),
          #     
          #     # Sección principal con los gráficos
          #     mainPanel(
          #       style = "height: calc(100vh - 150px); padding-bottom: 10px;",
          #       fluidRow(
          #         column(12, 
          #                div(id = "scrollable-plot", 
          #                    div(id = "plot-title", uiOutput("plot_title_tribCasosCrim")),
          #                    plotlyOutput("barPlot_tribCasosCrim"),  height = "100%"))
          #       ),
          #       tags$div(style = "padding-bottom: 10px;"),
          #       tags$div(
          #         style = "padding-bottom: 10px;",
          #         div(
          #           class = "card",
          #           style = "padding: 15px;color: white; background-color: #3e3f3a; border-radius: 5px; margin-top: 0; width: 100%;",
          #           h4(
          #             strong(actualizacion_tribunales7, style="margin: 0px;") 
          #           ),
          #           p(
          #             "Los datos representados en esta gráfica corresponden al
          #             movimiento de casos criminales de violencia doméstica en 
          #             el tribunal de primera instancia según la ley Núm. 54 
          #             por delito cometido y año fiscal. Los datos para cada año 
          #             fiscal se identifican con el año en que finaliza el mismo,
          #             por ejemplo, para los datos del año fiscal 2020-2021, 
          #             los datos son presentados como año fiscal 2021.",
          #             
          #             style = "font-size: 16px;padding: 0px;" 
          #           )
          #         )
          #       )
          #     )
          #   ),
          # ),
          # 
          
          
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
      
      
      
      
      
      #### Tab del Centro de Ayuda a Víctimas de Violación ####
      #### tab con datos de Tendencia Anual de SAFE Kits por Estado de Querella ####
      tabPanel(
        lowercaseTitle("Instituto de Ciencias Forenses"),
        icon = icon("building-circle-exclamation"),
        tabsetPanel(
          
          # tabPanel(
          #   lowercaseTitle("Tendencia de SAKs Kits por estatus"),
          #   br(), br(),
          #     sidebarLayout(
          #       sidebarPanel(
          #         style = "display: flex; flex-direction: column; align-items: center;",
          # 
          #         # # seleccionar valor de la variable
          #         div(
          #           style = "width: 100%; display: flex; justify-content: center; margin-bottom: 20px;",
          #           div(
          #             style = "text-align: center; display: inline-block;",
          #             # botón para seleccionar el estado de querella
          #             createDropdownCheckbox(
          #               label = "Seleccione Estado de Querella:",
          #               choices = safekitsDF$Kits,
          #               selected = safekitsDF$Kits,
          #               id = "cavv_safekitsDF_Kits"
          #             )
          #           )
          #         ),
          # 
          #         div(
          #           style = "width: 100%; display: flex; flex-direction: column; align-items: center; padding-top: 0px;",
          #           div(
          #             style = "width: 100%; display: flex; justify-content: center; align-items: center;",
          #             div(
          #               style = "flex: 1; display: flex; justify-content: center; margin-right: 10px",
          #               # botón para seleccionar el año
          #               createDropdownCheckbox(
          #                 label = "Seleccione Año(s):",
          #                 choices = safekitsDF$Año,
          #                 selected = safekitsDF$Año,
          #                 id = "cavv_safekitsDF_Año"
          #               )
          #             ),
          #             div(
          #               style = "flex: 1; display: flex; justify-content: center; margin-left: 0px;",
          #               showDataCheckbox("showTable_safekitsDF")
          #             )
          #           )
          #         ),
          # 
          #         # Output UI para la tabla de datos
          #         uiOutput("dataTableUI_safekitsDF")
          # 
          #       ),
          # 
          #     # Sección principal con los gráficos
          #     mainPanel(
          #       style = "height: calc(100vh - 150px); padding-bottom: 10px;",
          #       fluidRow(
          #         column(12,
          #                div(id = "scrollable-plot",
          #                    div(id = "plot-title", uiOutput("plot_title_safekitsDF")),
          #                    plotlyOutput("barPlot_safekitsDF"),  height = "100%"))
          #       ),
          #       tags$div(style = "padding-bottom: 10px;"),
          #       tags$div(
          #         style = "padding-bottom: 10px;",
          #         div(
          #           class = "card",
          #           style = "padding: 15px;color: white; background-color: #3e3f3a; border-radius: 5px; margin-top: 0; width: 100%;",
          #           h4(
          #             strong(actualizacion_cavv1, style="margin: 0px;")
          #           ),
          #           p(
          #             "Los datos representados en esta gráfica corresponden a la
          #             tendencia del equipo de recolecta de evidencia de los
          #             SAKs Kits en casos de violencia sexual, según el estado de querella,
          #             desde el año 2019 al 2026.Los datos para el año 2026
          #             son preliminares.",
          # 
          #             style = "font-size: 16px;padding: 0px;"
          #           )
          #         )
          #       )
          #     )
          #   )
          # ),
          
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
                      id = "cavv_safekitsDF_Kits"
                    )
                  ),
                  
                  # AÑO
                  div(
                    class = "filter-box",
                    
                    createPickerFilter(
                      label = "Seleccione Año(s):",
                      choices = safekitsDF$Año,
                      selected = safekitsDF$Año,
                      id = "cavv_safekitsDF_Año"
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
                      actualizacion_cavv1
                    ),
                    
                    p(
                      "Los datos representados en esta gráfica corresponden a la
                tendencia del equipo de recolecta de evidencia de los
                SAKs Kits en casos de violencia sexual, según el estado de
                querella, desde el año 2019 al 2026. Los datos para el año
                2026 son preliminares."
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
          # tabPanel(
          #   lowercaseTitle("Tendencia de SAKs Kits por categoría de edad"), 
          #   br(), br(),
          #   sidebarLayout(
          #     sidebarPanel(
          #       style = "display: flex; flex-direction: column; align-items: center;",
          #       
          #       # seleccionar valor de la variable
          #       div(
          #         style = "width: 100%; display: flex; justify-content: center; margin-bottom: 20px;",
          #         div(
          #           style = "text-align: center; display: inline-block;",
          #           # botón para seleccionar el estado de querella
          #           createDropdownCheckbox(
          #             label = "Seleccione Categoría:",
          #             choices = safekitsDF_edades$Categoria,
          #             selected = safekitsDF_edades$Categoria,
          #             id = "cavv_safekitsDF_edades_Categoria"
          #           )
          #         )
          #       ),
          #       
          #       div(
          #         style = "width: 100%; display: flex; flex-direction: column; align-items: center; padding-top: 0px;",
          #         div(
          #           style = "width: 100%; display: flex; justify-content: center; align-items: center;",
          #           div(
          #             style = "flex: 1; display: flex; justify-content: center; margin-right: 10px",
          #             # botón para seleccionar el año
          #             createDropdownCheckbox(
          #               label = "Seleccione Año(s):",
          #               choices = safekitsDF_edades$Año,
          #               selected = safekitsDF_edades$Año,
          #               id = "cavv_safekitsDF_edades_Año"
          #             )
          #           ),
          #           div(
          #             style = "flex: 1; display: flex; justify-content: center; margin-left: 0px;", 
          #             showDataCheckbox("showTable_safekitsDF_edades")
          #           )
          #         )
          #       ),
          #       
          #       # Output UI para la tabla de datos
          #       uiOutput("dataTableUI_safekitsDF_edades")
          #       
          #     ),
          #     
          #     # Sección principal con los gráficos
          #     mainPanel(
          #       style = "height: calc(100vh - 150px); padding-bottom: 10px;",
          #       fluidRow(
          #         column(12, 
          #                div(id = "scrollable-plot", 
          #                    div(id = "plot-title", uiOutput("plot_title_safekitsDF_edades")),
          #                    plotlyOutput("barPlot_safekitsDF_edades"),  height = "100%"))
          #       ),
          #       tags$div(style = "padding-bottom: 10px;"),
          #       tags$div(
          #         style = "padding-bottom: 10px;",
          #         div(
          #           class = "card",
          #           style = "padding: 15px;color: white; background-color: #3e3f3a; border-radius: 5px; margin-top: 0; width: 100%;",
          #           h4(
          #             strong(actualizacion_cavv2, style="margin: 0px;") 
          #           ),
          #           p(
          #             "Los datos representados en esta gráfica corresponden a la
          #             tendencia del equipo de recolecta de evidencia de los
          #             SAKs Kits en casos de violencia sexual para aquellos casos con querellas
          #             segun la clasificacion del individuo (menor de edad o mayor de edad)
          #             desde el año 2019 al 2026. Los datos para el año 2026 
          #             son preliminares.",
          #             
          #             style = "font-size: 16px;padding: 0px;" 
          #           )
          #         )
          #       )
          #     )
          #   )
          # ),
          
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
                      id = "cavv_safekitsDF_edades_Categoria"
                    )
                  ),
                  
                  # AÑO
                  div(
                    class = "filter-box",
                    
                    createPickerFilter(
                      label = "Seleccione Año(s):",
                      choices = safekitsDF_edades$Año,
                      selected = safekitsDF_edades$Año,
                      id = "cavv_safekitsDF_edades_Año"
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
                      actualizacion_cavv2
                    ),
                    
                    p(
                      "Los datos representados en esta gráfica corresponden a la
            tendencia del equipo de recolecta de evidencia de los
            SAKs Kits en casos de violencia sexual para aquellos casos
            con querellas, según la clasificación del individuo
            (menor de edad o mayor de edad), desde el año 2019 al 2026.
            Los datos para el año 2026 son preliminares."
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
          # tabPanel(
          #   lowercaseTitle("Kits de agresión sexual analizados"), 
          #   br(), br(),
          #   sidebarLayout(
          #     sidebarPanel(
          #       style = "display: flex; flex-direction: column; align-items: center;",
          #       
          #       # # seleccionar valor de la variable
          #       div(
          #         style = "width: 100%; display: flex; justify-content: center; margin-bottom: 20px;",  
          #         div(
          #           style = "text-align: center; display: inline-block;",  
          #           # botón para seleccionar el estado de querella
          #           createDropdownCheckbox(
          #             label = "Seleccione Laboratorio(s):",
          #             choices = safekitsDF_analizados$Laboratorio,
          #             selected = safekitsDF_analizados$Laboratorio,
          #             id = "cavv_safekitsDF_analizados_Laboratorio"
          #           )
          #         )
          #       ),
          #       
          #       div(
          #         style = "width: 100%; display: flex; flex-direction: column; align-items: center; padding-top: 0px;",
          #         div(
          #           style = "width: 100%; display: flex; justify-content: center; align-items: center;",
          #           div(
          #             style = "flex: 1; display: flex; justify-content: center; margin-right: 10px",
          #             # botón para seleccionar el año
          #             createDropdownCheckbox(
          #               label = "Seleccione Año(s):",
          #               choices = safekitsDF_analizados$Año,
          #               selected = safekitsDF_analizados$Año,
          #               id = "cavv_safekitsDF_analizados_Año"
          #             )
          #           ),
          #           div(
          #             style = "flex: 1; display: flex; justify-content: center; margin-left: 0px;", 
          #             showDataCheckbox("showTable_safekitsDF_analizados")
          #           )
          #         )
          #       ),
          #       
          #       # Output UI para la tabla de datos
          #       uiOutput("dataTableUI_safekitsDF_analizados")
          #       
          #     ),
          #     
          #     # Sección principal con los gráficos
          #     mainPanel(
          #       style = "height: calc(100vh - 150px); padding-bottom: 10px;",
          #       fluidRow(
          #         column(12, 
          #                div(id = "scrollable-plot", 
          #                    div(id = "plot-title", uiOutput("plot_title_safekitsDF_analizados")),
          #                    plotlyOutput("barPlot_safekitsDF_analizados"),  height = "100%"))
          #       ),
          #       tags$div(style = "padding-bottom: 10px;"),
          #       tags$div(
          #         style = "padding-bottom: 10px;",
          #         div(
          #           class = "card",
          #           style = "padding: 15px;color: white; background-color: #3e3f3a; border-radius: 5px; margin-top: 0; width: 100%;",
          #           h4(
          #             strong(actualizacion_cavv3, style="margin: 0px;") 
          #           ),
          #           p(
          #             "Los datos representados en esta gráfica corresponden a la
          #         cantidad de kits de agresión sexual que han sido analizados
          #         desde el año 2021 al 2026.Los datos para el año 2026 son preliminares.",
          #             
          #             style = "font-size: 16px;padding: 0px;" 
          #           )
          #         )
          #       )
          #     )
          #   )
          # ),
          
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
                      id = "cavv_safekitsDF_analizados_Laboratorio"
                    )
                  ),
                  
                  # AÑO
                  div(
                    class = "filter-box",
                    
                    createPickerFilter(
                      label = "Seleccione Año(s):",
                      choices = safekitsDF_analizados$Año,
                      selected = safekitsDF_analizados$Año,
                      id = "cavv_safekitsDF_analizados_Año"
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
                      actualizacion_cavv3
                    ),
                    
                    p(
                      "Los datos representados en esta gráfica corresponden a la
            cantidad de kits de agresión sexual que han sido analizados
            desde el año 2021 al 2026. Los datos para el año 2026
            son preliminares."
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
          
          #### tab con datos del mapa SAFE Kits recibidos por region (mapa_cavv) ####
          # tabPanel(
          #   lowercaseTitle("Mapas de SAKs Kits recibidos por región policiaca"),
          #   br(), br(),
          #   
          #   # Menu sidebar con widgets
          #   sidebarLayout(
          #     sidebarPanel(
          #       # botón para seleccionar año
          #       selectInput("select_mapaCAVV_año", "Seleccione Año:",
          #                   choices = levels(mapa_cavv$Año),
          #                   selected = 1),
          #       
          #       # Centrar el checkbox y la tabla
          #       div(
          #         style = "flex: 0.7; display: flex; justify-content: center;",
          #         
          #         # Checkbox para mostrar/ocultar la tabla de datos
          #         showDataCheckbox("showTable_mapaCAVV"),
          #       ),
          # 
          #       # Output UI para la tabla de datos
          #       uiOutput("dataTableUI_mapaCAVV")
          #     ),
          #     
          #     # Sección principal con los gráficos
          #     mainPanel(
          #       fluidRow(
          #         column(12, 
          #                div(id = "scrollable-plot", 
          #                    div(id = "plot-title", uiOutput("plot_title_mapaCAVV")),
          #                    leafletOutput("map_mapaCAVV", height = "450px"),  height = "100%"))
          #       ),
          #       #plotlyOutput("map_just_mapaDeli"),
          #       tags$div(style = "padding-bottom: 10px;"),
          #       tags$div(
          #         style = "padding-bottom: 10px;",
          #         div(
          #           class = "card",
          #           style = "padding: 15px;color: white; background-color: #3e3f3a; border-radius: 5px; margin-top: 0; width: 100%;",
          #           h4(
          #             strong(actualizacion_cavv4, style="margin: 0px;") 
          #           ),
          #           p(
          #             "Los datos representados en este mapa corresponden a
          #             la cantidad de kits recibidos por región policiaca
          #             desde el 2021 al 2026. Los datos para el año 2026 
          #             son preliminares.",
          #             
          #             style = "font-size: 16px;padding: 0px;" 
          #           )
          #         )
          #       )
          #     )
          #   )
          # ), 
          
          tabPanel(
            lowercaseTitle("Mapas de SAKs Kits recibidos por región policiaca"),
            
            div(
              class = "dashboard-container",
              
              # MAPA
              div(
                class = "maps-card",
                
                div(
                  class = "plot-title",
                  uiOutput("plot_title_mapaCAVV")
                ),
                
                div(
                  class = "map-section",
                  
                  leafletOutput(
                    "map_mapaCAVV",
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
                      "select_mapaCAVV_año",
                      "Seleccione Año:",
                      choices = levels(mapa_cavv$Año),
                      selected = 1
                    )
                  ),
                  
                  # MOSTRAR DATOS
                  div(
                    class = "filter-switch",
                    
                    showDataToggle("showTable_mapaCAVV")
                  )
                )
              ),
              
              # TABLA + INFORMACIÓN
              div(
                class = "bottom-row",
                
                # TABLA DE DATOS
                uiOutput("dataTableUI_mapaCAVV"),
                
                # INFORMACIÓN
                div(
                  class = "info-column",
                  
                  # NOTA IMPORTANTE
                  div(
                    class = "info-card",
                    
                    h4(
                      class = "info-card-title",
                      actualizacion_cavv4
                    ),
                    
                    p(
                      "Los datos representados en este mapa corresponden a
            la cantidad de kits recibidos por región policiaca
            desde el 2021 al 2026. Los datos para el año 2026
            son preliminares."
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
          
          #### tab de Publicaciones del CAVV ####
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
                    sectionTitle("Centro de Ayuda a Víctimas de Violación", "24px")),
            fluidRow(
              column(12, DTOutput("dataTable_Def_cavv"))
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
          
          # tab de los autores del proyecto
          tabPanel(
            lowercaseTitle("Autores"),
            div(
              authorTag(
                nombre = 'Génesis N. Pérez González',
                email = 'genesis.perez@estadisticas.pr',
                puesto = 'Programadora Estadística',
                grados = c(
                  'BS Ciencia de Datos, Universidad de Puerto Rico Humacao',
                  'BS Matemáticas Computacionales, Universidad de Puerto Rico Humacao'
                )
              ),
              
              authorTag(
                nombre = 'Félix A. Báez Santiago',
                email = 'felix.baez@estadisticas.pr',
                puesto = 'Programador Estadístico',
                grados = 'BS Ciencia de Datos, Iowa State University'
              ),
              
              authorTag(
                nombre = 'Orlando Hernández',
                email = 'orlando.hernandez@estadisticas.pr',
                puesto = 'Asistente de Proyectos Estadísticos',
                grados = 'BBA Contabilidad y Estadísticas, Universidad de Puerto Rico Rio Piedras'
              ),
              
              authorTag(
                nombre = 'Aisha M. Cruz De Jesús',
                email = 'aisha.cruz@estadisticas.pr',
                puesto = 'Programadora Estadística',
                grados = 'BS Ciencias de Computos, Universidad de Puerto Rico Arecibo'
              ),
              
              authorTag(
                nombre = 'Manuel Mangual Martínez',
                email = 'manuel.mangual@estadisticas.pr',
                puesto = 'Gerente de Proyectos: Prevención, Apoyo, Rescate y Educación de la Violencia de Género',
                grados = c('MS Investigación y Evaluación de la Salud, Universidad de Puerto Rico',
                           'BS Biología, Universidad de Puerto Rico')
              ),
              
              authorTag(
                nombre = 'Frankie Rodríguez Rivera',
                email = 'frankie.rodriguez@estadisticas.pr',
                puesto = 'Analista de Datos',
                grados = c('MS Administración de Agencias Públicas, Universidad del Turabo',
                           'BS Trabajo Social, Universidad Interamericana')
              ),
              
              authorTag(
                nombre = 'Mariluz Bezares Salinas',
                email = 'mariluz.bezares@estadisticas.pr',
                puesto = 'Gerente de Proyectos Estadísticos',
                grados = c('MS Ciencias en Demografía, Universidad de Puerto Rico',
                           'BA Ciencias Sociales - Geografía, Universidad de Puerto Rico')
              ),
              
              authorTag(
                nombre = 'Raúl Figueroa Rodríguez',
                email = 'raul.figueroa@estadisticas.pr',
                puesto = 'Analista de Datos: Proyectos de Prevención, Apoyo, Rescate y Educación de la Violencia de Género',
                grados = c('MS Demografía, Universidad de Puerto Rico',
                           'BS Ciencias Naturales, Universidad de Puerto Rico')
              ),
              
              authorTag(
                nombre = 'Dr. Orville M. Disdier Flores',
                email = 'orville.disdier@estadisticas.pr',
                puesto = 'Director Ejecutivo',
                grados = c(
                  'Ed.D Liderazgo Educativo, Universidad del Turabo',
                  'MS Epidemiología, Universidad de Puerto Rico',
                  'BS Ciencias Naturales, Universidad de Puerto Rico'
                )
              ), 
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
                       a(img(src = 'IEPRlocal.png', height = 300),
                         href = "https://www.google.com/maps/place/Instituto+de+Estad%C3%ADsticas+de+Puerto+Rico/@18.4279999,-66.056444,17.5z/data=!4m5!3m4!1s0x8c0368a432af0b3d:0x274ac1c656b89f89!8m2!3d18.4275192!4d-66.0562994"),
                       style = "padding-left: 50px; padding-top: 60px; text-align: center;"),
                
                # Columna 3: Segunda imagen
                column(3,
                       class = "image-column",  # Clase para aplicar estilos personalizados
                       br(),
                       a(img(src='IEPRmap.png', height=300),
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





