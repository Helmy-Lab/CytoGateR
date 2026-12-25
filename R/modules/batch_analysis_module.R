
# Batch Analysis Module for Flow Cytometry Analysis Tool

#' UI for the Batch Analysis Module
#' @param id Module ID
#' @return UI elements for batch analysis
batchAnalysisModuleUI <- function(id) {
  ns <- NS(id)
  
  fluidPage(
    shinyjs::useShinyjs(),
    
    # Enhanced CSS for better styling - matching compensation and gating modules
    tags$head(
      tags$style(HTML("
        .batch-workflow {
          background: linear-gradient(135deg, #667eea 0%, #764ba2 100%);
          color: white;
          padding: 15px;
          border-radius: 8px;
          margin-bottom: 20px;
        }
        .parameter-group {
          background-color: #e3f2fd;
          padding: 10px;
          border-radius: 5px;
          margin-bottom: 10px;
        }
        .sample-panel {
          background-color: #f8f9fa;
          padding: 15px;
          border-radius: 8px;
          margin-bottom: 10px;
          border: 1px solid #dee2e6;
        }
        .method-controls {
          background-color: #f1f8e9;
          padding: 8px;
          border-radius: 5px;
          margin: 5px 0;
        }
        .clustering-panel {
          background-color: #fff3cd;
          padding: 10px;
          border-radius: 5px;
          margin-bottom: 10px;
        }
      "))
    ),
    
    # Workflow Progress Header
    div(class = "batch-workflow",
        h3(icon("layer-group"), "Batch Analysis Workflow"),
        p("Upload multiple samples, configure batch processing parameters, and compare across groups")
    ),
    
    fluidRow(
      # Left Panel - Analysis Parameters Only
      column(3,
        # Sample Grouping Options (moved here from sample management)
        shinydashboard::box(
          title = "Sample Grouping", status = "primary", solidHeader = TRUE,
          width = 12, collapsible = TRUE,
          
          selectInput(ns("groupingVariable"), "Group Samples By:",
                      choices = c("Manual Assignment", "Filename Pattern"),
                      selected = "Manual Assignment"),
          # Replace conditionalPanel with server-side rendering
          uiOutput(ns("groupingPatternUI"))
        ),
          
          # Every sample goes through the boxes below in order
          # (preprocessFlowData(), then normalisation, then analysis).

          # 01 Quality Control
          shinydashboard::box(
            title = "01 Quality Control", status = "warning", solidHeader = TRUE,
            width = 12, collapsible = TRUE,
            div(class = "parameter-group",
              checkboxInput(ns("batchPerformQC"), "Perform Quality Control", value = TRUE),
              uiOutput(ns("batchQCParametersUI"))
            )
          ),

          # 02 Compensation
          shinydashboard::box(
            title = "02 Compensation", status = "info", solidHeader = TRUE,
            width = 12, collapsible = TRUE,
            div(class = "parameter-group",
              checkboxInput(ns("batchApplyCompensation"), "Apply spillover compensation", value = TRUE),
              uiOutput(ns("batchCompensationStatusUI"))
            )
          ),

          # 03 Preprocessing
          shinydashboard::box(
            title = "03 Preprocessing", status = "success", solidHeader = TRUE,
            width = 12, collapsible = TRUE,

            # Marker Selection
            uiOutput(ns("batchMarkerSelectUI")),

            div(class = "parameter-group",
              h5(icon("magic"), "Transformation"),
              checkboxInput(ns("batchTransform"), "Apply arcsinh transformation", value = TRUE),
              numericInput(ns("batchCofactor"), "Transformation cofactor", value = 5, min = 1, max = 10)
            ),
            # Cross-sample normalisation (Framework §2.3)
            div(class = "parameter-group",
              h5(icon("balance-scale"), "Cross-sample normalisation"),
              checkboxInput(ns("batchNormalize"),
                            "Apply gaussNorm (align samples to a reference)",
                            value = FALSE),
              uiOutput(ns("batchNormalizationUI")),
              helpText("Runs on each sample's analysed population (after step 04), ",
                       "so the landmarks being aligned are those of that population.")
            )
          ),

          # 04 Gating
          shinydashboard::box(
            title = "04 Population to analyse", status = "warning", solidHeader = TRUE,
            width = 12, collapsible = TRUE,
            div(class = "parameter-group",
              uiOutput(ns("batchPopulationSelectUI")),
              helpText("The gate tree from the Interactive Gating tab is applied to every ",
                       "sample. Gate live cells there to remove dead cells."),
              numericInput(ns("batchEvents"), "Events per sample", value = 5000, min = 100, step = 1000),
              helpText("Sampled from each sample's chosen population.")
            )
          ),

          # 05 Analysis: dimensionality reduction
          shinydashboard::box(
            title = "05 Dimensionality Reduction", status = "info", solidHeader = TRUE,
            width = 12, collapsible = TRUE,
            
            div(class = "parameter-group",
              h5(icon("project-diagram"), "Method Selection"),
              selectInput(ns("batchDimRedMethod"), "Reduction Method", 
                          choices = c("t-SNE", "UMAP", "PCA", "MDS"), selected = "t-SNE")
            ),
            
            # Replace conditionalPanels with server-side rendering
            uiOutput(ns("batchDimReductionParametersUI"))
          ),
          
          # Clustering Options Section
          shinydashboard::box(
            title = "05 Clustering Analysis", status = "success", solidHeader = TRUE,
            width = 12, collapsible = TRUE,
            
            checkboxInput(ns("showBatchClustering"), "Enable Clustering", value = TRUE),
            
            # Replace conditionalPanel with server-side rendering
            uiOutput(ns("batchClusteringOptionsUI"))
          ),
          
          # Execute Analysis Section
          shinydashboard::box(
            title = "Execute Analysis", status = "primary", solidHeader = TRUE,
            width = 12,
            
            actionButton(ns("runBatchAnalysis"), "Run Batch Analysis", 
                         class = "btn-primary btn-lg",
                         icon = icon("play"),
                         style = "width: 100%; font-weight: bold;")
          )
        ),
        # Main Analysis Panel - Enhanced with shinydashboard boxes
        column(9,
          # Sample Management Panel
          shinydashboard::box(
            title = "Sample Management", status = "primary", solidHeader = TRUE,
            width = 12,
            
            tabsetPanel(
              tabPanel("Sample Overview",
                br(),
                # File Upload Section
                shinydashboard::box(
                  title = "File Upload", status = "primary", solidHeader = TRUE,
                  width = 12,
                  
                  fluidRow(
                    column(8,
                      fileInput(ns("batchFile"), "Upload FCS/CSV/TSV Files", 
                                accept = c(".fcs", ".csv", ".tsv"), 
                                multiple = TRUE,
                                buttonLabel = "Browse Files...",
                                placeholder = "No files selected"),
                      
                      helpText(icon("info-circle"), 
                               "Upload multiple flow cytometry files for batch analysis.")
                    )
                  )
                ),
                
                # Sample Groups Table
                shinydashboard::box(
                  title = "Sample Groups", status = "info", solidHeader = TRUE,
                  width = 12,
                  DT::dataTableOutput(ns("batchSampleTable"))
                ),
                
                # Manual Assignment UI (conditional)
                conditionalPanel(
                  condition = paste0("input['", ns("groupingVariable"), "'] == 'Manual Assignment' && output['", ns("hasSamples"), "']"),
                  shinydashboard::box(
                    title = "Manual Group Assignment", status = "warning", solidHeader = TRUE,
                    width = 12,
                    p(icon("hand-pointer"), "Manually assign groups to each sample:"),
                    uiOutput(ns("batchSampleList"))
                  )
                ),
                
                shinydashboard::box(
                  title = "Sample Management Actions", status = "warning", solidHeader = TRUE,
                  width = 12,
                  # Vertically stacked buttons for perfect alignment
                  actionButton(ns("clearSamples"), "Clear All Samples", 
                               class = "btn-warning",
                               icon = icon("trash"),
                               style = "width: 100%; margin-bottom: 10px;"),
                  downloadButton(ns("downloadSampleConfig"), "Save Sample Config", 
                                 class = "btn-success",
                                 icon = icon("save"),
                                 style = "width: 100%; margin-bottom: 10px;"),
                  downloadButton(ns("downloadNormalizationParams"), "Save Normalisation Params",
                                 class = "btn-info",
                                 icon = icon("sliders-h"),
                                 style = "width: 100%; margin-bottom: 10px;"),
                  fileInput(ns("uploadSampleConfig"), "Load Config",
                            accept = c(".csv"),
                            buttonLabel = "Browse",
                            placeholder = "Choose CSV file",
                            width = "100%")
                )
              ),
              
              tabPanel("Sample Visualization",
                br(),
                uiOutput(ns("batchNormalizationStatus")),
                # Sample Selection
                shinydashboard::box(
                  title = "Sample Selection", status = "primary", solidHeader = TRUE,
                  width = 12,
                  fluidRow(
                    column(4, selectInput(ns("viewSample"), "Select Sample:", choices = NULL)),
                    column(8, h4(textOutput(ns("sampleViewTitle")), align = "center"))
                  )
                ),
                
                # Dimensionality Reduction Plot
                shinydashboard::box(
                  title = "Dimensionality Reduction Visualization", status = "success", solidHeader = TRUE,
                  width = 12,
                  shinycssloaders::withSpinner(plotlyOutput(ns("sampleDimensionalityPlot"), height = "600px"))
                ),
                
                # Clustering Results (conditional)
                # Replace conditionalPanel with server-side rendering
                uiOutput(ns("batchClusteringResultsUI"))
              ),
              
              tabPanel("Control vs Treated Comparison",
                br(),
                # Sample Selection for Comparison
                shinydashboard::box(
                  title = "Sample Comparison Setup", status = "primary", solidHeader = TRUE,
                  width = 12,
                  fluidRow(
                    column(6, selectInput(ns("compareViewControl"), "Control Sample:", choices = NULL)),
                    column(6, selectInput(ns("compareViewTreated"), "Treated Sample:", choices = NULL))
                  )
                ),
                
                # Comparison Visualization
                shinydashboard::box(
                  title = "Dimensionality Reduction Comparison", status = "success", solidHeader = TRUE,
                  width = 12,
                  fluidRow(
                    column(6, shinycssloaders::withSpinner(plotlyOutput(ns("controlSamplePlot"), height = "600px"))),
                    column(6, shinycssloaders::withSpinner(plotlyOutput(ns("treatedSamplePlot"), height = "600px")))
                  )
                )
              ),
              
              tabPanel("Cluster Comparison Analysis",
                br(),
                conditionalPanel(
                  condition = paste0("input['", ns("showBatchClustering"), "'] === true"),
                  
                  # Cluster Comparison Setup
                  shinydashboard::box(
                    title = "Cluster Comparison Setup", status = "primary", solidHeader = TRUE,
                    width = 12,
                    fluidRow(
                      column(6, selectInput(ns("clusterCompareControl"), "Control Sample:", choices = NULL)),
                      column(6, selectInput(ns("clusterCompareTreated"), "Treated Sample:", choices = NULL))
                    )
                  ),
                  
                  # Cluster Mapping Analysis
                  shinydashboard::box(
                    title = "Cluster Relationship Mapping", status = "warning", solidHeader = TRUE,
                    width = 12,
                    p(icon("info-circle"), "Visualize how clusters from Control and Treated samples relate to each other based on marker expression similarity"),
                    shinycssloaders::withSpinner(plotOutput(ns("clusterMappingHeatmap"), height = "650px"))
                  ),
                  
                  # Signature Markers Analysis
                  shinydashboard::box(
                    title = "Signature Markers by Cluster", status = "success", solidHeader = TRUE,
                    width = 12,
                    shinycssloaders::withSpinner(plotOutput(ns("signatureMarkerHeatmap"), height = "650px"))
                  )
                )
              )
            )
          )
        )
      )
    )
}

#' Server function for the Batch Analysis Module
#' 
#' @param id Module ID
#' @param app_state Reactive values with global app state
#' @return List with batch analysis results
batchAnalysisModuleServer <- function(id, app_state) {
  moduleServer(id, function(input, output, session) {

    # §6.6: static plot settings -- removes the app_state$plot_settings reactive
    # dependency. get_plot_settings() is a plain function, not reactive, so ps$*
    # inside renderPlotly does not create reactive dependencies or cause
    # cascading re-renders.
    ps <- get_plot_settings()
    
    # Session cleanup handler (Framework 2.1): flags the session as closed so
    # any future_promise() result that resolves after disconnect is discarded
    # instead of writing to dead reactives, and logs the disconnect reason.
    session_closed <- FALSE
    session$onSessionEnded(function() {
      session_closed <<- TRUE
      logSessionEnded(id, sessionEndReason(session))



    })
    
    # ============================================================================
    # SERVER-SIDE CONDITIONAL UI RENDERING
    # ============================================================================
    
    # Grouping pattern UI
    output$groupingPatternUI <- renderUI({
      if (!is.null(input$groupingVariable) && input$groupingVariable == "Filename Pattern") {
        tagList(
          textInput(session$ns("patternControl"), "Control Pattern", value = "control|ctrl"),
          textInput(session$ns("patternTreated"), "Treated Pattern", value = "treated|sample")
        )
      }
    })
    
    # 02 Compensation: what each sample will get
    output$batchCompensationStatusUI <- renderUI({
      tab <- app_state$spillover_matrix
      msg <- if (!isTRUE(input$batchApplyCompensation)) {
        "Compensation turned off"
      } else if (!is.null(tab)) {
        sprintf("Each sample: the Compensation tab's matrix (%d channels) if it matches the sample's channels, else the sample's own $SPILL.", ncol(tab))
      } else {
        "Each sample: its own spillover matrix ($SPILL) if the file has one. Build or load a matrix in the Compensation tab to use it instead."
      }
      helpText(icon("info-circle"), msg)
    })

    # 04 Gating: population from the Interactive Gating tab's gate tree
    output$batchPopulationSelectUI <- renderUI({
      tree <- app_state$gate_tree
      pops <- if (is.null(tree)) character(0) else tree$nodes$path
      selected <- isolate(input$batchPopulation)
      if (is.null(selected) || !selected %in% pops) selected <- "root"
      selectInput(session$ns("batchPopulation"), "Population to analyse:",
                  choices = c("All events" = "root", setNames(pops, pops)),
                  selected = selected)
    })

    # QC parameters UI
    output$batchQCParametersUI <- renderUI({
      if (isTRUE(input$batchPerformQC)) {
        numericInput(session$ns("batchMaxAnomalies"), "Max Anomalies (%)", value = 10, min = 0, max = 50)
      }
    })

    # §2.3 — reference-sample selector (dynamic: reflects uploaded samples)
    output$batchNormalizationUI <- renderUI({
      if (!isTRUE(input$batchNormalize)) return(NULL)
      samples <- batchSamples()
      if (length(samples) == 0) {
        return(helpText(icon("exclamation-triangle"),
                        "Upload samples first, then choose a reference."))
      }
      choices <- setNames(names(samples), sapply(samples, function(s) s$name))
      tagList(
        selectInput(session$ns("batchReferenceSample"), "Reference sample", choices = choices),
        numericInput(session$ns("batchNormMaxLms"), "Max landmarks per channel",
                     value = 2, min = 1, max = 5, step = 1),
        helpText("All other samples are aligned to the reference via gaussNorm.")
      )
    })

    # §2.3 [R4] — UI status statement
    output$batchNormalizationStatus <- renderUI({
      np <- batchNormParams()
      if (is.null(np)) {
        div(class = "parameter-group",
            style = "background-color:#fff3cd;border-left:4px solid #ffc107;",
            icon("info-circle"),
            " No cross-sample normalisation applied. For multi-batch data, enable normalisation above.")
      } else {
        div(class = "parameter-group",
            style = "background-color:#e8f5e9;border-left:4px solid #4caf50;",
            icon("check-circle"),
            sprintf(" gaussNorm applied. Reference: %s  ·  Channels: %d  ·  Max landmarks: %s",
                    np$reference, length(np$channels), np$max_landmarks),
            if (any(np$landmarks_used < np$max_landmarks)) {
              fewer <- np$landmarks_used[np$landmarks_used < np$max_landmarks]
              tags$div(style = "margin-top:4px;",
                       "Fewer peaks in the reference, so fewer landmarks used: ",
                       paste0(names(fewer), " (", fewer, ")", collapse = ", "))
            })
      }
    })

    # §2.3 [R3] — export normalisation parameters as JSON (jsonlite ships with shiny)
    output$downloadNormalizationParams <- downloadHandler(
      filename = function() paste0("normalisation_params_",
                                   format(Sys.time(), "%Y%m%d_%H%M%S"), ".json"),
      content = function(file) {
        np <- batchNormParams()
        payload <- if (is.null(np)) list(normalisation_applied = FALSE)
                   else c(list(normalisation_applied = TRUE), np)
        writeLines(jsonlite::toJSON(payload, auto_unbox = TRUE, pretty = TRUE), file)
      }
    )
    
    # Batch dimensionality reduction parameters UI
    output$batchDimReductionParametersUI <- renderUI({
      req(input$batchDimRedMethod)
      
      method <- input$batchDimRedMethod
      
      if (method == "t-SNE") {
        div(class = "method-controls", style = "background-color: #e3f2fd; padding: 10px; border-radius: 5px; margin: 10px 0;",
          h6(icon("cog"), "t-SNE Parameters"),
          sliderInput(session$ns("batchPerplexity"), "Perplexity", min = 5, max = 50, value = 30),
          checkboxInput(session$ns("batch_use_barnes_hut"), "Use Barnes-Hut Approximation (faster)", value = TRUE),
          # Barnes-Hut specific options
          uiOutput(session$ns("batchBarnesHutOptionsUI")),
          numericInput(session$ns("batch_tsne_max_iter"), "Maximum Iterations", value = 1000, min = 100, max = 10000, step = 100)
        )
      } else if (method == "UMAP") {
        div(class = "method-controls", style = "background-color: #f3e5f5; padding: 10px; border-radius: 5px; margin: 10px 0;",
          h6(icon("cog"), "UMAP Parameters"),
          sliderInput(session$ns("batchNeighbors"), "n_neighbors", min = 2, max = 100, value = 15)
        )
      } else if (method == "PCA") {
        div(class = "method-controls", style = "background-color: #e8f5e8; padding: 10px; border-radius: 5px; margin: 10px 0;",
          h6(icon("cog"), "PCA Parameters"),
          numericInput(session$ns("batchPcaComponents"), "Number of Components", value = 2, min = 2, max = 10)
        )
      } else if (method == "MDS") {
        div(class = "method-controls", style = "background-color: #fff3e0; padding: 10px; border-radius: 5px; margin: 10px 0;",
          h6(icon("cog"), "MDS Parameters"),
          p("MDS uses Euclidean distances by default."),
          tags$small("Note: MDS can be slow for large datasets.")
        )
      }
    })
    
    # Barnes-Hut options UI
    output$batchBarnesHutOptionsUI <- renderUI({
      if (isTRUE(input$batch_use_barnes_hut)) {
        sliderInput(session$ns("batchTsneTheta"), "Barnes-Hut theta", 
                    min = 0.0, max = 1.0, value = 0.5, step = 0.1)
      } else if (isFALSE(input$batch_use_barnes_hut)) {
        div(class = "alert alert-warning", style = "padding: 8px; margin: 5px 0;",
            icon("exclamation-triangle"), " Exact t-SNE is very slow for datasets > 1000 cells.")
      }
    })
    
    # Batch clustering options UI
    output$batchClusteringOptionsUI <- renderUI({
      if (isTRUE(input$showBatchClustering)) {
        tagList(
          # Clustering method selection
          div(class = "clustering-panel",
            h5(icon("sitemap"), "Clustering Method"),
            selectInput(session$ns("batchClusterMethod"), "Algorithm:",
                        choices = c("K-means", "FlowSOM", "DBSCAN", "Phenograph"),
                        selected = "FlowSOM")
          ),
          
          # Method-specific parameters (server-side rendering)
          uiOutput(session$ns("batchClusteringMethodParametersUI")),
          
          # Population identification
          div(class = "parameter-group",
            h5(icon("search"), "Population Identification"),
            checkboxInput(session$ns("batchIdentifyPops"), "Identify Cell Populations", value = TRUE),
            checkboxInput(session$ns("batchShowPopLabels"), "Show Population Labels", value = TRUE),
            
            # Population identification parameters conditionally rendered
            uiOutput(session$ns("batchPopulationParametersUI"))
          ),
          
          # Cluster visualization controls
          div(class = "parameter-group",
            h5(icon("eye"), "Visualization Controls"),
            checkboxInput(session$ns("showClusterLabels"), "Show Population Labels", value = TRUE),
            
            fluidRow(
              column(6,
                actionButton(session$ns("showMergeModal"), "Merge Clusters", 
                             class = "btn-info btn-sm", 
                             icon = icon("object-group"),
                             style = "width: 100%;")
              ),
              column(6,
                actionButton(session$ns("resetMerging"), "Reset Clusters", 
                             class = "btn-warning btn-sm", 
                             icon = icon("undo"),
                             style = "width: 100%;")
              )
            )
          )
        )
      }
    })
    
    # Batch clustering method parameters UI
    output$batchClusteringMethodParametersUI <- renderUI({
      req(input$batchClusterMethod)
      
      method <- input$batchClusterMethod
      
      if (method == "K-means") {
        div(class = "method-controls", style = "background-color: #e3f2fd; padding: 10px; border-radius: 5px; margin: 10px 0;",
          h6(icon("cog"), "K-means Parameters"),
          numericInput(session$ns("batchNumClusters"), "Number of Clusters", value = 8, min = 2, max = 30),
          helpText("Specify the number of clusters to create.")
        )
      } else if (method == "FlowSOM") {
        div(class = "method-controls", style = "background-color: #e8f5e8; padding: 10px; border-radius: 5px; margin: 10px 0;",
          h6(icon("cog"), "FlowSOM Parameters"),
          fluidRow(
            column(6,
              numericInput(session$ns("batchSomXdim"), "SOM Grid X dimension", value = 6, min = 2, max = 20)
            ),
            column(6,
              numericInput(session$ns("batchSomYdim"), "SOM Grid Y dimension", value = 6, min = 2, max = 20)
            )
          ),
          numericInput(session$ns("batchSomRlen"), "Training iterations", value = 10, min = 5, max = 50, step = 5),
          numericInput(session$ns("batchSomClusters"), "Number of clusters", value = 12, min = 2, max = 30),
          helpText("FlowSOM creates a self-organizing map then clusters the nodes.")
        )
      } else if (method == "DBSCAN") {
        div(class = "method-controls", style = "background-color: #f3e5f5; padding: 10px; border-radius: 5px; margin: 10px 0;",
          h6(icon("cog"), "DBSCAN Parameters"),
          numericInput(session$ns("batchDbscanEps"), "Epsilon (neighborhood size)", value = 0.5, min = 0.1, max = 5, step = 0.1),
          helpText("Maximum distance between two samples for one to be considered as neighbors."),
          numericInput(session$ns("batchDbscanMinPts"), "MinPts (min samples in neighborhood)", value = 5, min = 3, max = 50),
          helpText("Minimum number of samples in a neighborhood for a point to be considered a core point.")
        )
      } else if (method == "Phenograph") {
        div(class = "method-controls", style = "background-color: #fff3e0; padding: 10px; border-radius: 5px; margin: 10px 0;",
          h6(icon("cog"), "Phenograph Parameters"),
          numericInput(session$ns("batchPhenoK"), "k (nearest neighbors)", value = 30, min = 5, max = 100),
          helpText("Number of nearest neighbors used for building the KNN graph for clustering.")
        )
      }
    })
    
    # Batch population parameters UI
    output$batchPopulationParametersUI <- renderUI({
      if (isTRUE(input$batchIdentifyPops)) {
        tagList(
          sliderInput(session$ns("batchHighExpressionThreshold"), "High Expression Threshold",
                      min = 0, max = 2, value = 0.5, step = 0.1),
          sliderInput(session$ns("batchLowExpressionThreshold"), "Low Expression Threshold",
                      min = -2, max = 0, value = -0.5, step = 0.1),
          sliderInput(session$ns("batchMinConfidenceThreshold"), "Minimum Confidence Threshold (%)",
                      min = 0, max = 100, value = 30, step = 5)
        )
      }
    })
    
    # Batch clustering results UI (for main analysis panel)
    output$batchClusteringResultsUI <- renderUI({
      if (isTRUE(input$showBatchClustering)) {
        tagList(
          # Clustering Visualization
          shinydashboard::box(
            title = "Clustering Analysis", status = "warning", solidHeader = TRUE,
            width = 12,
            fluidRow(
              column(6, shinycssloaders::withSpinner(plotlyOutput(session$ns("sampleClusterPlot"), height = "550px"))),
              column(6, shinycssloaders::withSpinner(plotOutput(session$ns("sampleHeatmap"), height = "550px")))
            )
          ),
          
          # Cluster Statistics
          shinydashboard::box(
            title = "Cluster Statistics", status = "info", solidHeader = TRUE,
            width = 12,
            shinycssloaders::withSpinner(DT::dataTableOutput(session$ns("sampleClusterStats")))
          ),
          
          # Marker Expression Analysis
          shinydashboard::box(
            title = "Marker Expression by Cluster", status = "success", solidHeader = TRUE,
            width = 12,
            fluidRow(
              column(4, selectInput(session$ns("sampleMarkerSelect"), "Select Marker:", choices = NULL)),
              column(8, shinycssloaders::withSpinner(plotlyOutput(session$ns("markerExpressionByCluster"), height = "550px")))
            )
          )
        )
      }
    })

    # Create reactive values to store batch samples and their results
    batchSamples <- reactiveVal(list())
    batchNormParams <- reactiveVal(NULL)   # §2.3 gaussNorm parameters (status + export)
    batchResults <- reactiveVal(list())
    
    # Add reactive values to track cluster merging
    mergeHistory <- reactiveVal(list(
      active = FALSE,
      current_clusters = NULL,
      original_clusters = NULL,
      current_mapping = NULL,
      operations = list()
    ))
    
    # Function to add samples to the batch list when files are uploaded
    observeEvent(input$batchFile, {
      req(input$batchFile)
      
      # Get current sample list
      current_samples <- batchSamples()
      
      # Process new files
      for (i in 1:nrow(input$batchFile)) {
        file_data <- input$batchFile[i, ]
        sample_id <- paste0("sample_", length(current_samples) + 1)
        
        # Determine group based on filename pattern or default to "Unknown"
        group <- "Unknown"
        if (!is.null(input$groupingVariable) && input$groupingVariable == "Filename Pattern") {
          if (!is.null(input$patternControl) && grepl(input$patternControl, file_data$name, ignore.case = TRUE)) {
            group <- "Control"
          } else if (!is.null(input$patternTreated) && grepl(input$patternTreated, file_data$name, ignore.case = TRUE)) {
            group <- "Treated"
          }
        }
        
        # Add the sample to the list
        current_samples[[sample_id]] <- list(
          id = sample_id,
          name = file_data$name,
          path = file_data$datapath,
          group = group,
          added = Sys.time()
        )
      }
      
      # Update the sample list
      batchSamples(current_samples)
      
      # Show notification
      showNotification(paste("Added", nrow(input$batchFile), "sample(s) to batch analysis"), 
                       type = "message")
    })
    
    # Clear all samples
    observeEvent(input$clearSamples, {
      batchSamples(list())
      batchResults(list())
    })
    
    # UI for sample list management
    output$batchSampleList <- renderUI({
      samples <- batchSamples()
      if (length(samples) == 0) {
        return(div(
          style = "margin-top: 15px; text-align: center;",
          "No samples added yet. Use the file selector above to add samples."
        ))
      }
      
      # Create a panel for each sample
      sample_panels <- lapply(names(samples), function(id) {
        sample <- samples[[id]]
        div(
          style = "border: 1px solid #ddd; border-radius: 5px; padding: 10px; margin-bottom: 10px;",
          div(
            style = "display: flex; justify-content: space-between;",
            strong(sample$name),
            selectInput(
              inputId = session$ns(paste0("group_", id)),
              label = NULL,
              choices = c("Control", "Treated", "Unknown"),
              selected = sample$group,
              width = "120px"
            )
          ),
          div(
            style = "display: flex; justify-content: space-between; margin-top: 5px;",
            span(paste("Added:", format(sample$added, "%Y-%m-%d %H:%M"))),
            actionButton(
              inputId = session$ns(paste0("remove_", id)),
              label = "Remove",
              class = "btn-danger btn-sm"
            )
          )
        )
      })
      
      # Return the UI
      div(
        style = "max-height: 300px; overflow-y: auto; padding: 10px; border: 1px solid #eee; margin-top: 10px;",
        do.call(tagList, sample_panels)
      )
    })
    
    # Update sample groups when changed in UI
    observe({
      samples <- batchSamples()
      if (length(samples) == 0) return()
      
      # Check for group changes
      updated <- FALSE
      for (id in names(samples)) {
        group_input_id <- paste0("group_", id)
        if (!is.null(input[[group_input_id]])) {
          if (samples[[id]]$group != input[[group_input_id]]) {
            samples[[id]]$group <- input[[group_input_id]]
            updated <- TRUE
          }
        }
      }
      
      # Update samples if needed
      if (updated) {
        batchSamples(samples)
      }
    })
    
    # Handle sample removal buttons - improved version
    observe({
      samples <- batchSamples()
      if (length(samples) == 0) return()
      
      # Check for remove button clicks
      for (id in names(samples)) {
        remove_id <- paste0("remove_", id)
        
        # Check if the remove button was clicked
        if (!is.null(input[[remove_id]]) && input[[remove_id]] > 0) {
          # Use isolate to prevent reactive dependencies
          isolate({
            current_samples <- batchSamples()
            if (id %in% names(current_samples)) {
              current_samples[[id]] <- NULL
              batchSamples(current_samples)
              showNotification(paste("Removed sample:", samples[[id]]$name), type = "message")
            }
          })
        }
      }
    })
    
    # Display the sample table
    output$batchSampleTable <- DT::renderDataTable({
      samples <- batchSamples()
      if (length(samples) == 0) {
        return(data.frame(
          "Sample Name" = character(0),
          "Group" = character(0),
          "Status" = character(0)
        ))
      }
      
      # Create a data frame for the table
      df <- data.frame(
        "Sample ID" = sapply(samples, function(s) s$id),
        "Sample Name" = sapply(samples, function(s) s$name),
        "Group" = sapply(samples, function(s) s$group),
        "Status" = sapply(samples, function(s) {
          if (!is.null(batchResults()[[s$id]])) {
            "Analyzed"
          } else {
            "Pending"
          }
        }),
        stringsAsFactors = FALSE
      )
      
      DT::datatable(
        df,
        options = list(
          pageLength = 10,
          searching = TRUE,
          dom = 'tip',
          scrollX = TRUE
        ),
        rownames = FALSE
      )
    })
    
    # Output to control visibility of manual assignment UI
    output$hasSamples <- reactive({
      length(batchSamples()) > 0
    })
    outputOptions(output, "hasSamples", suspendWhenHidden = FALSE)
    
    # Create marker selection UI for batch analysis
    output$batchMarkerSelectUI <- renderUI({
      samples <- batchSamples()
      if (length(samples) == 0) {
        return(div("Add samples first to select markers"))
      }
      
      # Try to get markers from the first sample
      first_sample <- samples[[1]]
      
      # Load the sample data
      tryCatch({
        file_data <- loadFlowData(first_sample$path, first_sample$name)$data
        
        if (inherits(file_data, "flowFrame")) {
          exprs_data <- exprs(file_data)
          params <- parameters(file_data)
          choices <- setNames(colnames(exprs_data), paste0(colnames(exprs_data), " - ", params$desc))
        } else {
          exprs_data <- file_data
          choices <- colnames(exprs_data)
        }
        
        selectInput(
          session$ns("batchSelectedMarkers"), 
          "Select Markers/Channels", 
          choices = choices, 
          selected = choices[1:min(8, length(choices))], 
          multiple = TRUE
        )
      }, error = function(e) {
        div("Error loading sample data:", e$message)
      })
    })
    
    # Handle save/load sample configuration 
    output$downloadSampleConfig <- downloadHandler(
      filename = function() {
        paste0("flowcyto_samples_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".csv")
      },
      content = function(file) {
        samples <- batchSamples()
        if (length(samples) == 0) return(NULL)
        
        # Create a data frame for export
        df <- data.frame(
          id = sapply(samples, function(s) s$id),
          name = sapply(samples, function(s) s$name),
          path = sapply(samples, function(s) s$path),
          group = sapply(samples, function(s) s$group),
          stringsAsFactors = FALSE
        )
        
        write.csv(df, file, row.names = FALSE)
      }
    )
    
    # Handle loading sample configuration
    observeEvent(input$uploadSampleConfig, {
      req(input$uploadSampleConfig)
      
      tryCatch({
        config <- read.csv(input$uploadSampleConfig$datapath, stringsAsFactors = FALSE)
        
        # Validate the config
        if (!all(c("id", "name", "path", "group") %in% colnames(config))) {
          showNotification("Invalid configuration file format", type = "error")
          return()
        }
        
        # Create sample list from config
        samples <- list()
        for (i in 1:nrow(config)) {
          samples[[config$id[i]]] <- list(
            id = config$id[i],
            name = config$name[i],
            path = config$path[i],
            group = config$group[i],
            added = Sys.time()
          )
        }
        
        batchSamples(samples)
        showNotification("Sample configuration loaded", type = "message")
      }, error = function(e) {
        showNotification(paste("Error loading configuration:", e$message), type = "error")
      })
    })
    
    # Run the batch analysis
    observeEvent(input$runBatchAnalysis, {
      samples <- batchSamples()
      
      if (length(samples) == 0) {
        showNotification("No samples to analyze", type = "warning")
        return()
      }
      
      req(input$batchSelectedMarkers)

      # §2.3 guard: normalisation needs a reference sample.
      if (isTRUE(input$batchNormalize) &&
          (is.null(input$batchReferenceSample) || !nzchar(input$batchReferenceSample))) {
        showNotification(
          "Select a reference sample for normalisation, or disable normalisation.",
          type = "warning"
        )
        return()
      }
      
      # Pre-computation guard: batch analysis loads and processes every
      # sample sequentially, so the wait scales with the number of samples.
      if (length(samples) > 10) {
        showNotification(
          paste0(length(samples), " samples queued. Batch analysis may take several minutes."),
          type = "warning", duration = 8
        )
      }
      
      # Prepare common preprocessing parameters
      preprocessing_params <- list(
        markers = input$batchSelectedMarkers,
        transform = input$batchTransform,
        cofactor = input$batchCofactor,
        n_events = input$batchEvents,
        perform_qc = isTRUE(input$batchPerformQC),                    # 01
        perform_compensation = isTRUE(input$batchApplyCompensation),  # 02
        spillover_matrix = app_state$spillover_matrix,
        perform_gating = TRUE,                                        # 04
        gate_tree = app_state$gate_tree,
        population = input$batchPopulation %||% "root",
        scale_data = TRUE,
        seed = 123
      )

      # Add QC settings if enabled (sample_name is set per sample below)
      if (isTRUE(input$batchPerformQC)) {
        preprocessing_params$qc_settings <- list(
          max_anomalies = (input$batchMaxAnomalies %||% 10) / 100,  # percentage -> proportion
          write_report = FALSE
        )
      }
      
      # Capture every input$ the worker needs BEFORE entering future_promise()
      # -- Shiny inputs are not readable inside the async worker process.
      batch_settings <- list(
        selected_markers = input$batchSelectedMarkers,
        dim_red_method   = input$batchDimRedMethod,
        perplexity       = input$batchPerplexity,
        tsne_max_iter    = input$batch_tsne_max_iter,
        use_barnes_hut   = isTRUE(input$batch_use_barnes_hut),
        tsne_theta       = input$batchTsneTheta,
        n_neighbors      = input$batchNeighbors,
        pca_components   = input$batchPcaComponents,
        do_clustering    = isTRUE(input$showBatchClustering),
        cluster_method   = input$batchClusterMethod,
        num_clusters     = input$batchNumClusters,
        dbscan_eps       = input$batchDbscanEps,
        dbscan_minpts    = input$batchDbscanMinPts,
        som_xdim         = input$batchSomXdim,
        som_ydim         = input$batchSomYdim,
        som_clusters     = input$batchSomClusters,
        som_rlen         = input$batchSomRlen,
        pheno_k          = input$batchPhenoK,
        identify_pops    = isTRUE(input$batchIdentifyPops),
        high_threshold   = input$batchHighExpressionThreshold,
        low_threshold    = input$batchLowExpressionThreshold,
        min_confidence   = input$batchMinConfidenceThreshold / 100,
        # §2.3 cross-sample normalisation
        normalize        = isTRUE(input$batchNormalize),
        reference_id     = input$batchReferenceSample,
        norm_max_lms     = if (is.null(input$batchNormMaxLms)) 2L else as.integer(input$batchNormMaxLms)
      )
      
      showNotification(
        paste("Running batch analysis on", length(samples), "samples..."),
        id = "batch_msg", duration = NULL
      )
      
      # ==========================================================================
      # BATCH PROCESSING -- ASYNC (Framework 2.1)
      #
      # Batch analysis loads every sample's file, preprocesses it, runs
      # dimensionality reduction, and optionally clusters it -- easily minutes
      # of work once there is more than a handful of samples. Running this
      # synchronously inside withProgress() blocked the R session for the
      # entire batch and was one of the causes of server disconnections. The
      # whole loop now runs inside a single future_promise() on a worker
      # process (plan(multisession) set in global.R).
      # ==========================================================================
      future_promise(seed = TRUE, {
        
        tryCatch({
          # Explicit library() calls -- multisession workers do not reliably
          # inherit the main session's attached packages.
          library(flowCore); library(data.table); library(Rtsne); library(uwot)
          library(dbscan);   library(FlowSOM);    library(Rphenograph); library(igraph)
          library(flowStats)  # §2.3 cross-sample normalisation
          
          reduceAndCluster <- function(sample, preprocess_results, settings, normalization_params) {
            # Same seed as the Data Upload tab, so each sample's t-SNE/UMAP
            # and clusters are the same on every run.
            set.seed(123)
            # Load the file data
            # §2.3: file already loaded upstream (three-phase pipeline).
            
            # Process the data using the common parameters
            # §2.3: preprocess_results supplied as an argument.
            
            # Perform dimensionality reduction
            if (settings$dim_red_method == "t-SNE") {
              perplexity_value <- min(settings$perplexity, max(5, nrow(preprocess_results$scaled_data) / 10))
              data_matrix <- as.matrix(preprocess_results$scaled_data)
              tsne_params <- list(
                dims       = 2,
                perplexity = perplexity_value,
                max_iter   = settings$tsne_max_iter,
                verbose    = FALSE,
                theta      = if (settings$use_barnes_hut) settings$tsne_theta else 0.0,
                # As in the Data Upload tab: transformed data has repeated
                # rows (values clipped at 0), which Rtsne refuses by default.
                check_duplicates = FALSE
              )
              dr_result <- do.call(Rtsne::Rtsne, c(list(X = data_matrix), tsne_params))
              reduced_data <- data.frame(dim1 = dr_result$Y[, 1], dim2 = dr_result$Y[, 2])
              
              # MEMORY OPTIMIZATION: clear t-SNE intermediates immediately
              rm(dr_result, data_matrix, tsne_params); gc(verbose = FALSE)
              
            } else if (settings$dim_red_method == "UMAP") {
              umap_result <- uwot::umap(preprocess_results$scaled_data, n_neighbors = settings$n_neighbors)
              reduced_data <- data.frame(dim1 = umap_result[, 1], dim2 = umap_result[, 2])
              rm(umap_result); gc(verbose = FALSE)
              
            } else if (settings$dim_red_method == "PCA") {
              num_components <- settings$pca_components
              pca_result <- prcomp(preprocess_results$scaled_data, center = TRUE, scale. = TRUE)
              reduced_data <- data.frame(dim1 = pca_result$x[, 1], dim2 = pca_result$x[, 2])
              if (num_components > 2) {
                for (i in 3:num_components) reduced_data[[paste0("PC", i)]] <- pca_result$x[, i]
              }
              rm(pca_result, num_components); gc(verbose = FALSE)
              
            } else if (settings$dim_red_method == "MDS") {
              mds_result  <- classicalMDS(preprocess_results$scaled_data)
              reduced_data <- data.frame(dim1 = mds_result[, 1], dim2 = mds_result[, 2])
              rm(mds_result)
            }
            
            # Create plot data
            plot_data <- as.data.frame(preprocess_results$sampled_data)
            colnames(plot_data) <- settings$selected_markers
            plot_data$dim1 <- reduced_data$dim1
            plot_data$dim2 <- reduced_data$dim2
            
            # Run clustering if enabled
            cluster_results <- NULL
            if (settings$do_clustering) {
              # Cluster the scaled events, as single-sample analysis does (the
              # population thresholds are on this z-score scale).
              marker_data <- as.data.frame(preprocess_results$scaled_data)[, settings$selected_markers, drop = FALSE]
              method <- settings$cluster_method
              params <- list()
              
              if (method == "K-means") {
                params$num_clusters <- max(2L, min(100L, as.integer(settings$num_clusters)))
              } else if (method == "DBSCAN") {
                params$eps    <- max(0.001, min(100, as.numeric(settings$dbscan_eps)))
                params$minPts <- max(1L, min(1000L, as.integer(settings$dbscan_minpts)))
              } else if (method == "FlowSOM") {
                params$xdim           <- max(2L, min(20L, as.integer(settings$som_xdim)))
                params$ydim           <- max(2L, min(20L, as.integer(settings$som_ydim)))
                params$n_metaclusters <- max(2L, min(50L, as.integer(settings$som_clusters)))
                params$rlen           <- max(1L, min(1000L, as.integer(settings$som_rlen)))
              } else if (method == "Phenograph") {
                params$k <- max(5L, min(500L, as.integer(settings$pheno_k)))
              }
              
              cluster_results <- runClustering(marker_data, method, params)
              if (!is.null(cluster_results)) {
                plot_data$Cluster <- as.factor(cluster_results$cluster_ids)
              }
            }
            
            # Run population identification if enabled and clustering succeeded
            populations <- NULL
            if (settings$identify_pops && !is.null(cluster_results)) {
              populations <- identify_cell_populations(
                cluster_results$centers,
                settings$selected_markers,
                high_threshold = settings$high_threshold,
                low_threshold  = settings$low_threshold,
                min_confidence = settings$min_confidence,
                reference      = preprocess_results$population_reference,
                descriptions   = preprocess_results$descriptions
              )

              if (!is.null(populations)) {
                population_map <- setNames(populations$Population, populations$Cluster)
                plot_data$Population <- population_map[as.character(plot_data$Cluster)]
              }
            }
            
            # MEMORY OPTIMIZATION: final cleanup for this sample
            sample_result <- list(
              id = sample$id,
              name = sample$name,
              group = sample$group,
              preprocess_results = preprocess_results,
              plot_data = plot_data,
              cluster_results = cluster_results,
              populations = populations,
              dim_red_method = settings$dim_red_method,
              normalized = isTRUE(settings$normalize),          # §2.3
              normalization = normalization_params,             # §2.3
              num_cells = nrow(plot_data),
              processed_time = Sys.time()
            )
            gc(verbose = FALSE)
            
            sample_result
          }
          
          # ── §2.3 THREE-PHASE PIPELINE ────────────────────────────────────
          # Phase 1 — preprocess every sample WITHOUT scaling (scaling must run
          # AFTER cross-sample normalisation). arcsinh still applies inside
          # preprocessFlowData. Keep only sampled_data + metrics to bound memory
          # while all samples are held at once for normalisation.
          preprocessing_params$scale_data <- FALSE
          preprocessed <- list()
          for (i in seq_along(samples)) {
            s  <- samples[[i]]
            fd <- loadFlowData(s$path, s$name)$data
            params_i <- preprocessing_params
            if (!is.null(params_i$qc_settings)) params_i$qc_settings$sample_name <- s$name
            pr <- tryCatch(preprocessFlowData(fd, params_i), error = function(e) {
              stop(s$name, ": ", conditionMessage(e), call. = FALSE)
            })
            preprocessed[[s$id]] <- list(
              sample = s,
              pr = list(
                sampled_data    = pr$sampled_data,
                sampled_indices = pr$sampled_indices,
                population_reference = pr$population_reference,
                descriptions    = markerDescriptions(fd, batch_settings$selected_markers),
                metrics         = pr$metrics
              )
            )
            rm(fd, pr); gc(verbose = FALSE)
          }

          # Phase 2 — optional cross-sample normalisation to the reference.
          normalization_params <- NULL
          if (isTRUE(batch_settings$normalize)) {
            norm <- applyGaussNorm(
              sampled_list = lapply(preprocessed, function(x) x$pr$sampled_data),
              markers      = batch_settings$selected_markers,
              reference_id = batch_settings$reference_id,
              max_lms      = batch_settings$norm_max_lms
            )
            for (sid in names(preprocessed)) {
              preprocessed[[sid]]$pr$sampled_data <- norm$normalized[[sid]]
            }
            normalization_params <- norm$params
          }

          # Phase 3 — scale (post-normalisation) then DR + clustering.
          out <- list()
          for (sid in names(preprocessed)) {
            s  <- preprocessed[[sid]]$sample
            pr <- preprocessed[[sid]]$pr
            pr$scaled_data <- scale(pr$sampled_data)   # mirrors preprocessFlowData Step 6
            # Gate reference for population labels, on the same scale. gaussNorm
            # moves the gated events but not the reference, so it is not used then.
            pr$population_reference <- if (is.null(normalization_params))
              scaleReference(pr$population_reference, pr$scaled_data) else NULL
            out[[sid]] <- reduceAndCluster(s, pr, batch_settings, normalization_params)
            preprocessed[[sid]] <- NULL; gc(verbose = FALSE)
          }
          attr(out, "normalization") <- normalization_params
          out
          
        }, error = function(e) {
          stop(paste("Batch analysis error:", conditionMessage(e)))
        })
        
        # Promise success handler -- back on the main Shiny thread. Only here
        # is it safe to write to reactiveVal() / update the UI.
      }) %...>% (function(results) {
        if (isSessionClosedGuard(session_closed)) {
          logDiscardedAfterSessionEnd(id, outcome = "success")
          return(invisible(NULL))
        }
        
        batchResults(results)
        batchNormParams(attr(results, "normalization"))   # §2.3
        removeNotification("batch_msg")
        
        # Update sample selection dropdown for visualization
        updateSelectInput(session, "viewSample",
                          choices = setNames(
                            names(results),
                            sapply(results, function(r) r$name)
                          ))
        
        # Update comparison dropdowns
        control_ids <- c()
        treated_ids <- c()
        control_names <- c()
        treated_names <- c()
        
        for (id in names(results)) {
          sample <- results[[id]]
          if (sample$group == "Control") {
            control_ids <- c(control_ids, id)
            control_names <- c(control_names, sample$name)
          } else if (sample$group == "Treated") {
            treated_ids <- c(treated_ids, id)
            treated_names <- c(treated_names, sample$name)
          }
        }
        
        if (length(control_ids) > 0) {
          updateSelectInput(session, "compareViewControl",
                            choices = setNames(control_ids, control_names))
          updateSelectInput(session, "clusterCompareControl",
                            choices = setNames(control_ids, control_names))
        }
        
        if (length(treated_ids) > 0) {
          updateSelectInput(session, "compareViewTreated",
                            choices = setNames(treated_ids, treated_names))
          updateSelectInput(session, "clusterCompareTreated",
                            choices = setNames(treated_ids, treated_names))
        }
        
        # Update marker comparison dropdown
        if (length(results) > 0) {
          updateSelectInput(session, "sampleMarkerSelect",
                            choices = input$batchSelectedMarkers,
                            selected = input$batchSelectedMarkers[1])
        }
        
        # Show batch analysis completion notification
        showNotification(paste("Batch analysis complete for", length(results), "samples"),
                         type = "message",
                         duration = 5)
        
        # Promise error handler -- catches any error thrown inside
        # future_promise() so the user gets visible feedback instead of a
        # spinner that never resolves.
      }) %...!% (function(err) {
        if (isSessionClosedGuard(session_closed)) {
          logDiscardedAfterSessionEnd(id, outcome = "failure", detail = conditionMessage(err))

          return(invisible(NULL))
        }
        removeNotification("batch_msg")
        showNotification(
          paste("Batch analysis failed:", conditionMessage(err)),
          type = "error", duration = 8
        )
      })
    })
    
    # Single sample view title
    output$sampleViewTitle <- renderText({
      req(input$viewSample)
      results <- batchResults()
      if (is.null(results) || is.null(results[[input$viewSample]])) {
        return("No sample selected")
      }
      
      sample <- results[[input$viewSample]]
      paste0(sample$name, " (", sample$group, ")")
    })
    
    # Render individual sample dimensionality reduction plot
    output$sampleDimensionalityPlot <- renderPlotly({
      # Explicitly use plot settings to force reactivity
      font_size <- ps$font_size
      point_size <- ps$point_size
      color_palette <- ps$color_palette
      plot_width <- ps$width
      plot_height <- ps$height
      
      req(input$viewSample)
      results <- batchResults()
      if (is.null(results) || is.null(results[[input$viewSample]])) {
        return(NULL)
      }
      
      sample <- results[[input$viewSample]]
      plot_data <- sample$plot_data
      
      # If clustering was performed, color by cluster
      if (!is.null(sample$cluster_results) && "Cluster" %in% colnames(plot_data)) {
        # Create hover text based on available information
        if ("Population" %in% colnames(plot_data)) {
          hover_text <- paste(
            "Cluster:", plot_data$Cluster,
            "<br>Population:", plot_data$Population,
            "<br>", sample$dim_red_method, "1:", round(plot_data$dim1, 2),
            "<br>", sample$dim_red_method, "2:", round(plot_data$dim2, 2)
          )
        } else {
          hover_text <- paste(
            "Cluster:", plot_data$Cluster,
            "<br>", sample$dim_red_method, "1:", round(plot_data$dim1, 2),
            "<br>", sample$dim_red_method, "2:", round(plot_data$dim2, 2)
          )
        }
        
        # Determine what to use for color mapping - Population or Cluster
        color_by <- "Cluster"
        if ("Population" %in% colnames(plot_data)) {
          color_by <- "Population"
        }
        
        # Create a ggplot object first
        p <- ggplot(plot_data, aes(x = dim1, y = dim2, color = .data[[color_by]], text = hover_text)) +
          geom_point(alpha = 0.7, size = point_size/2) +
          getDiscreteColorScale(color_palette) +
          labs(
            title = paste(sample$dim_red_method, "Plot Colored by", if(color_by == "Population") "Cell Population" else "Cluster"),
            x = paste(sample$dim_red_method, "1"),
            y = paste(sample$dim_red_method, "2"),
            color = if(color_by == "Population") "Cell Population" else "Cluster"
          ) +
          get_standard_theme(font_size) +
          coord_fixed(ratio = 1) # Add fixed coordinate ratio to prevent squeezing
        
        # Convert to plotly with completely explicit font settings
        p_plotly <- ggplotly(p, tooltip = "text", width = plot_width, height = plot_height)
        
        # Apply completely explicit font settings to ensure they're properly applied
        p_plotly <- p_plotly %>% layout(
          font = list(
            family = "Arial",
            size = font_size,
            color = "black"
          ),
          title = list(
            text = paste(sample$dim_red_method, "Plot Colored by", if(color_by == "Population") "Cell Population" else "Cluster"),
            font = list(
              family = "Arial",
              size = font_size * 1.2,
              color = "black"
            )
          ),
          xaxis = list(
            title = list(
              text = paste(sample$dim_red_method, "1"),
              font = list(
                family = "Arial",
                size = font_size * 1.1,
                color = "black"
              )
            ),
            tickfont = list(
              family = "Arial",
              size = font_size
            ),
            scaleanchor = "y",
            scaleratio = 1
          ),
          yaxis = list(
            title = list(
              text = paste(sample$dim_red_method, "2"),
              font = list(
                family = "Arial",
                size = font_size * 1.1,
                color = "black"
              )
            ),
            tickfont = list(
              family = "Arial",
              size = font_size
            )
          ),
          legend = list(
            title = list(
              text = if(color_by == "Population") "Cell Population" else "Cluster",
              font = list(
                family = "Arial",
                size = font_size,
                color = "black"
              )
            ),
            font = list(
              family = "Arial",
              size = font_size * 0.9,
              color = "black"
            ),
            bgcolor = "rgba(255, 255, 255, 0.9)",
            bordercolor = "rgba(0, 0, 0, 0.2)",
            borderwidth = 1,
            x = 0.5,
            xanchor = "center",
            y = -0.15,
            yanchor = "top",
            orientation = "h"
          ),
          hoverlabel = list(
            bgcolor = "white",
            font = list(
              family = "Arial",
              size = font_size * 0.9
            )
          ),
          margin = list(b = 100, l = 80, t = 100, r = 80)
        )
        
        return(p_plotly)
      } else {
        # If no clustering, create a simple plot
        hover_text <- paste(
          sample$dim_red_method, "1:", round(plot_data$dim1, 2),
          "<br>", sample$dim_red_method, "2:", round(plot_data$dim2, 2)
        )
        
        # If we have markers, add them to hover
        for (marker in input$batchSelectedMarkers) {
          if (marker %in% colnames(plot_data)) {
            hover_text <- paste0(hover_text, "<br>", marker, ": ", round(plot_data[[marker]], 2))
          }
        }
        
        # Create a ggplot object first
        p <- ggplot(plot_data, aes(x = dim1, y = dim2, text = hover_text)) +
          geom_point(alpha = 0.7, size = point_size/2, color = "#3366CC") +
          labs(
            title = paste(sample$dim_red_method, "Plot"),
            x = paste(sample$dim_red_method, "1"),
            y = paste(sample$dim_red_method, "2")
          ) +
          get_standard_theme(font_size) +
          coord_fixed(ratio = 1) # Add fixed coordinate ratio to prevent squeezing
        
        # Convert to plotly with completely explicit font settings
        p_plotly <- ggplotly(p, tooltip = "text", width = plot_width, height = plot_height)
        
        # Apply completely explicit font settings to ensure they're properly applied
        p_plotly <- p_plotly %>% layout(
          font = list(
            family = "Arial",
            size = font_size,
            color = "black"
          ),
          title = list(
            text = paste(sample$dim_red_method, "Plot"),
            font = list(
              family = "Arial",
              size = font_size * 1.2,
              color = "black"
            )
          ),
          xaxis = list(
            title = list(
              text = paste(sample$dim_red_method, "1"),
              font = list(
                family = "Arial",
                size = font_size * 1.1,
                color = "black"
              )
            ),
            tickfont = list(
              family = "Arial",
              size = font_size
            ),
            scaleanchor = "y",
            scaleratio = 1
          ),
          yaxis = list(
            title = list(
              text = paste(sample$dim_red_method, "2"),
              font = list(
                family = "Arial",
                size = font_size * 1.1,
                color = "black"
              )
            ),
            tickfont = list(
              family = "Arial",
              size = font_size
            )
          ),
          hoverlabel = list(
            bgcolor = "white",
            font = list(
              family = "Arial",
              size = font_size * 0.9
            )
          ),
          margin = list(b = 100, l = 80, t = 100, r = 80)
        )
        
        return(p_plotly)
      }
    })
    
    # §6.3/§6.6: the two observe() blocks that used to force plot redraws via
    # the banned custom-message-based forced re-render pattern (refreshClusterPlot / refreshPlots / plotly-replot)
    # on app_state$plot_settings changes have been removed -- banned pattern.
    # Plots already re-render through normal Shiny reactivity on data changes;
    # appearance now comes from the static ps <- get_plot_settings() below.
    
    output$sampleClusterPlot <- renderPlotly({
      # Force reactivity to plot settings - convert to local variables
      font_size <- ps$font_size
      point_size <- ps$point_size
      color_palette <- ps$color_palette
      width <- ps$width
      height <- ps$height
      
      req(input$viewSample)
      results <- batchResults()
      if (is.null(results) || is.null(results[[input$viewSample]])) {
        return(NULL)
      }
      
      sample <- results[[input$viewSample]]
      if (is.null(sample$cluster_results) || !("Cluster" %in% colnames(sample$plot_data))) {
        return(NULL)
      }
      
      plot_data <- sample$plot_data
      
      # Check if we have merged clusters
      current_merge_history <- mergeHistory()
      if (current_merge_history$active) {
        # Create a temporary data frame with merged clusters
        plot_data <- plot_data
        plot_data$Cluster <- as.factor(current_merge_history$current_clusters)
        
        # Add population information if available
        if (!is.null(current_merge_history$current_mapping)) {
          # Create mapping between cluster ID and population name
          population_map <- setNames(
            current_merge_history$current_mapping$Population,
            current_merge_history$current_mapping$Cluster
          )
          
          # Add population column
          plot_data$Population <- population_map[as.character(plot_data$Cluster)]
        }
      }
      
      # Determine what to use for color mapping - Population or Cluster
      color_by <- "Cluster"
      if ("Population" %in% colnames(plot_data)) {
        color_by <- "Population"
      }
      
      # Create a base ggplot with correct color palette
      p <- ggplot(plot_data, aes(x = dim1, y = dim2, color = .data[[color_by]])) +
        geom_point(alpha = 0.7, size = point_size/2) +
        getDiscreteColorScale(color_palette) +
        labs(
          title = paste("Clusters from", sample$cluster_results$method),
          x = paste(sample$dim_red_method, "1"),
          y = paste(sample$dim_red_method, "2"),
          color = if(color_by == "Population") "Cell Population" else "Cluster"
        ) +
        get_standard_theme(font_size)
      
      # Convert to plotly with completely explicit font settings
      p_plotly <- ggplotly(p, tooltip = c("color", "x", "y"), width = width, height = height)
      
      # Apply completely explicit font settings to ensure they're properly applied
      p_plotly <- p_plotly %>% layout(
        font = list(
          family = "Arial",
          size = font_size,
          color = "black"
        ),
        title = list(
          text = paste("Clusters from", sample$cluster_results$method),
          font = list(
            family = "Arial",
            size = font_size * 1.2,
            color = "black"
          )
        ),
        xaxis = list(
          title = list(
            text = paste(sample$dim_red_method, "1"),
            font = list(
              family = "Arial",
              size = font_size * 1.1,
              color = "black"
            )
          ),
          tickfont = list(
            family = "Arial",
            size = font_size
          ),
          scaleanchor = "y",
          scaleratio = 1
        ),
        yaxis = list(
          title = list(
            text = paste(sample$dim_red_method, "2"),
            font = list(
              family = "Arial",
              size = font_size * 1.1,
              color = "black"
            )
          ),
          tickfont = list(
            family = "Arial",
            size = font_size
          )
        ),
        legend = list(
          title = list(
            text = if(color_by == "Population") "Cell Population" else "Cluster",
            font = list(
              family = "Arial",
              size = font_size,
              color = "black"
            )
          ),
          font = list(
            family = "Arial",
            size = font_size * 0.9,
            color = "black"
          ),
          bgcolor = "rgba(255, 255, 255, 0.9)",
          bordercolor = "rgba(0, 0, 0, 0.2)",
          borderwidth = 1,
          x = 0.5,
          xanchor = "center",
          y = -0.15,
          yanchor = "top",
          orientation = "h"
        ),
        hoverlabel = list(
          bgcolor = "white",
          font = list(
            family = "Arial",
            size = font_size * 0.9
          )
        ),
        margin = list(b = 120, l = 80, t = 100, r = 50)
      )
      
      # Add cluster labels if showing population names and user has enabled labels
      if (color_by == "Population" && isTRUE(input$showClusterLabels)) {
        # Calculate cluster centers for label positioning
        cluster_centers <- plot_data %>%
          group_by(Cluster, Population) %>%
          summarize(
            x = mean(dim1, na.rm = TRUE),
            y = mean(dim2, na.rm = TRUE),
            .groups = 'drop'
          )
        
        # Add annotations to plot
        for (i in 1:nrow(cluster_centers)) {
          p_plotly <- p_plotly %>% add_annotations(
            x = cluster_centers$x[i],
            y = cluster_centers$y[i],
            text = cluster_centers$Population[i],
            showarrow = TRUE,
            arrowhead = 0.5,
            arrowsize = 0.5,
            arrowwidth = 1,
            ax = 20,
            ay = -20,
            bgcolor = "rgba(255, 255, 255, 0.8)",
            bordercolor = "rgba(0, 0, 0, 0.5)",
            borderwidth = 1,
            font = list(size = font_size)
          )
        }
      }
      
      return(p_plotly)
    })
    
    # Render sample heatmap
    output$sampleClusterHeatmap <- renderPlot({
      req(input$viewSample)
      results <- batchResults()
      if (is.null(results) || is.null(results[[input$viewSample]])) {
        return(NULL)
      }
      
      sample <- results[[input$viewSample]]
      if (is.null(sample$cluster_results) || !("Cluster" %in% colnames(sample$plot_data))) {
        return(NULL)
      }
      
      # Get center data
      centers <- sample$cluster_results$centers
      method <- sample$cluster_results$method
      
      # Get population data - use merged populations if available
      current_merge_history <- mergeHistory()
      if (current_merge_history$active) {
        population_data <- current_merge_history$current_mapping
      } else {
        population_data <- sample$populations
      }
      
      # Create heatmap
      createClusterHeatmap(
        centers = centers,
        method = method,
        title = paste("Marker Expression by Cluster -", sample$name),
        font_size = ps$font_size,
        population_data = population_data
      )
    }, width = function() ps$width,
    height = function() ps$height)
    
    # Render sample cluster statistics
    output$sampleClusterStats <- DT::renderDataTable({
      req(input$viewSample)
      results <- batchResults()
      if (is.null(results) || is.null(results[[input$viewSample]])) {
        return(NULL)
      }
      
      sample <- results[[input$viewSample]]
      if (is.null(sample$cluster_results) || !("Cluster" %in% colnames(sample$plot_data))) {
        return(NULL)
      }
      
      # Calculate cluster statistics
      plot_data <- sample$plot_data
      
      # Check whether to use merged or original clusters
      current_merge_history <- mergeHistory()
      cluster_ids <- sample$cluster_results$cluster_ids
      population_data <- sample$populations
      
      if (current_merge_history$active) {
        cluster_ids <- current_merge_history$current_clusters
        population_data <- current_merge_history$current_mapping
      }
      
      # Format stats
      stats_df <- formatClusterStats(
        cluster_ids = cluster_ids,
        total_cells = nrow(plot_data),
        population_data = population_data
      )
      
      # Add merge history if available
      if (current_merge_history$active && length(current_merge_history$operations) > 0) {
        # Create a data frame to show merge history
        merge_history_df <- do.call(rbind, lapply(current_merge_history$operations, function(op) {
          data.frame(
            MergeOperation = paste0("Merge ", which(current_merge_history$operations == op)),
            NewPopulation = op$new_name,
            TargetCluster = op$target_cluster,
            OriginalClusters = paste(op$merged_clusters, collapse=", "),
            Timestamp = format(op$timestamp, "%Y-%m-%d %H:%M:%S")
          )
        }))
        
        # Return combined data frame with history at the top
        combined_df <- rbind(
          cbind(stats_df[1, 1:2], MergeHistory = "Cluster Merge History", stringsAsFactors = FALSE),
          cbind(merge_history_df, Cells = NA, Percentage = NA, Confidence = NA)[, c(3,2,1,4,5,6,7,8)],
          stats_df
        )
        
        DT::datatable(
          combined_df,
          options = list(
            pageLength = 15,
            scrollX = TRUE
          ),
          rownames = FALSE,
          caption = paste("Cluster Statistics for", sample$name, "with Merge History")
        ) %>% formatRound(columns = c("Percentage", "Confidence"), digits = 2)
      } else {
        # Just show regular stats
        DT::datatable(
          stats_df,
          options = list(
            pageLength = 15,
            scrollX = TRUE
          ),
          rownames = FALSE,
          caption = paste("Cluster Statistics for", sample$name)
        ) %>% formatRound(columns = c("Percentage", "Confidence"), digits = 2)
      }
    })
    
    # Single sample marker expression by cluster
    output$markerExpressionByCluster <- renderPlotly({
      # Static plot settings (§6.6) -- no reactive dependency, no cascading re-renders
      font_size <- ps$font_size
      point_size <- ps$point_size
      color_palette <- ps$color_palette
      width <- ps$width
      height <- ps$height
      
      req(input$viewSample, input$sampleMarkerSelect)
      results <- batchResults()
      
      if (is.null(results) || is.null(results[[input$viewSample]]) || 
          is.null(results[[input$viewSample]]$cluster_results)) {
        return(NULL)
      }
      
      sample <- results[[input$viewSample]]
      marker <- input$sampleMarkerSelect
      
      # Check if marker exists in sample data
      if (!(marker %in% colnames(sample$plot_data))) {
        return(NULL)
      }
      
      # Create marker expression plot and convert to plotly
      p <- createMarkerExpressionPlot(
        plot_data = sample$plot_data,
        marker = marker,
        color_palette = color_palette,
        font_size = font_size,
        include_violin = TRUE
      )
      
      # Convert to plotly with explicit font settings
      p_plotly <- ggplotly(p, width = width, height = height)
      
      # Apply explicit font settings
      p_plotly <- p_plotly %>% layout(
        font = list(
          family = "Arial",
          size = font_size,
          color = "black"
        ),
        title = list(
          text = paste("Distribution of", marker, "by Cluster"),
          font = list(
            family = "Arial",
            size = font_size * 1.2,
            color = "black"
          )
        ),
        xaxis = list(
          title = list(
            text = "Cluster",
            font = list(
              family = "Arial",
              size = font_size * 1.1,
              color = "black"
            )
          ),
          tickfont = list(
            family = "Arial",
            size = font_size
          )
        ),
        yaxis = list(
          title = list(
            text = marker,
            font = list(
              family = "Arial",
              size = font_size * 1.1,
              color = "black"
            )
          ),
          tickfont = list(
            family = "Arial",
            size = font_size
          )
        ),
        hoverlabel = list(
          bgcolor = "white",
          font = list(
            family = "Arial",
            size = font_size * 0.9
          )
        )
      )
      
      return(p_plotly)
    })
    
    # Render comparison plots between control and treated samples
    output$controlSamplePlot <- renderPlotly({
      # Static plot settings (§6.6) -- no reactive dependency, no cascading re-renders
      font_size <- ps$font_size
      point_size <- ps$point_size
      color_palette <- ps$color_palette
      width <- ps$width
      height <- ps$height
      
      req(input$compareViewControl)
      results <- batchResults()
      if (is.null(results) || is.null(results[[input$compareViewControl]])) {
        return(NULL)
      }
      
      sample <- results[[input$compareViewControl]]
      plot_data <- sample$plot_data
      
      # If clustering was performed, color by cluster
      if (!is.null(sample$cluster_results) && "Cluster" %in% colnames(plot_data)) {
        # Determine what to use for color mapping - Population or Cluster
        color_by <- "Cluster"
        if ("Population" %in% colnames(plot_data)) {
          color_by <- "Population"
        }
        
        # Create base ggplot with correct colors
        p <- ggplot(plot_data, aes(x = dim1, y = dim2, color = .data[[color_by]])) +
          geom_point(alpha = 0.7, size = point_size/2) +
          getDiscreteColorScale(color_palette) +
          labs(
            title = paste("Control:", sample$name),
            x = paste(sample$dim_red_method, "1"),
            y = paste(sample$dim_red_method, "2"),
            color = if(color_by == "Population") "Cell Population" else "Cluster"
          ) +
          get_standard_theme(font_size) +
          coord_fixed(ratio = 1) # Add fixed ratio for proper scaling
        
        # Convert to plotly with completely explicit font settings
        p_plotly <- ggplotly(p, tooltip = c("color", "x", "y"), width = width, height = height)
        
        # Apply completely explicit font settings to ensure they're properly applied
        p_plotly <- p_plotly %>% layout(
          font = list(
            family = "Arial",
            size = font_size,
            color = "black"
          ),
          title = list(
            text = paste("Control:", sample$name),
            font = list(
              family = "Arial",
              size = font_size * 1.2,
              color = "black"
            )
          ),
          xaxis = list(
            title = list(
              text = paste(sample$dim_red_method, "1"),
              font = list(
                family = "Arial",
                size = font_size * 1.1,
                color = "black"
              )
            ),
            tickfont = list(
              family = "Arial",
              size = font_size
            ),
            scaleanchor = "y",
            scaleratio = 1
          ),
          yaxis = list(
            title = list(
              text = paste(sample$dim_red_method, "2"),
              font = list(
                family = "Arial",
                size = font_size * 1.1,
                color = "black"
              )
            ),
            tickfont = list(
              family = "Arial",
              size = font_size
            )
          ),
          legend = list(
            title = list(
              text = if(color_by == "Population") "Cell Population" else "Cluster",
              font = list(
                family = "Arial",
                size = font_size,
                color = "black"
              )
            ),
            font = list(
              family = "Arial",
              size = font_size * 0.9,
              color = "black"
            ),
            bgcolor = "rgba(255, 255, 255, 0.9)",
            bordercolor = "rgba(0, 0, 0, 0.2)",
            borderwidth = 1,
            x = 0.5,
            xanchor = "center",
            y = -0.15,
            yanchor = "top",
            orientation = "h"
          ),
          hoverlabel = list(
            bgcolor = "white",
            font = list(
              family = "Arial",
              size = font_size * 0.9
            )
          ),
          margin = list(b = 80, l = 80, t = 100, r = 50)
        )
        
        return(p_plotly)
      } else {
        # If no clustering, create a simple ggplot and convert to plotly
        p <- ggplot(plot_data, aes(x = dim1, y = dim2)) +
          geom_point(alpha = 0.7, size = point_size/2, color = "steelblue") +
          labs(
            title = paste("Control:", sample$name, "(No Clustering)"),
            x = paste(sample$dim_red_method, "1"),
            y = paste(sample$dim_red_method, "2")
          ) +
          get_standard_theme(font_size) +
          coord_fixed(ratio = 1) # Add fixed ratio for proper scaling
        
        # Convert to plotly with completely explicit font settings
        p_plotly <- ggplotly(p, tooltip = c("x", "y"), width = width, height = height)
        
        # Apply completely explicit font settings to ensure they're properly applied
        p_plotly <- p_plotly %>% layout(
          font = list(
            family = "Arial",
            size = font_size,
            color = "black"
          ),
          title = list(
            text = paste("Control:", sample$name, "(No Clustering)"),
            font = list(
              family = "Arial",
              size = font_size * 1.2,
              color = "black"
            )
          ),
          xaxis = list(
            title = list(
              text = paste(sample$dim_red_method, "1"),
              font = list(
                family = "Arial",
                size = font_size * 1.1,
                color = "black"
              )
            ),
            tickfont = list(
              family = "Arial",
              size = font_size
            ),
            scaleanchor = "y",
            scaleratio = 1
          ),
          yaxis = list(
            title = list(
              text = paste(sample$dim_red_method, "2"),
              font = list(
                family = "Arial",
                size = font_size * 1.1,
                color = "black"
              )
            ),
            tickfont = list(
              family = "Arial",
              size = font_size
            )
          ),
          hoverlabel = list(
            bgcolor = "white",
            font = list(
              family = "Arial",
              size = font_size * 0.9
            )
          ),
          margin = list(b = 80, l = 80, t = 100, r = 50)
        )
        
        return(p_plotly)
      }
    })
    
    output$treatedSamplePlot <- renderPlotly({
      # Static plot settings (§6.6) -- no reactive dependency, no cascading re-renders
      font_size <- ps$font_size
      point_size <- ps$point_size
      color_palette <- ps$color_palette
      width <- ps$width
      height <- ps$height
      
      req(input$compareViewTreated)
      results <- batchResults()
      if (is.null(results) || is.null(results[[input$compareViewTreated]])) {
        return(NULL)
      }
      
      sample <- results[[input$compareViewTreated]]
      plot_data <- sample$plot_data
      
      # If clustering was performed, color by cluster
      if (!is.null(sample$cluster_results) && "Cluster" %in% colnames(plot_data)) {
        # Determine what to use for color mapping - Population or Cluster
        color_by <- "Cluster"
        if ("Population" %in% colnames(plot_data)) {
          color_by <- "Population"
        }
        
        # Create base ggplot with correct colors
        p <- ggplot(plot_data, aes(x = dim1, y = dim2, color = .data[[color_by]])) +
          geom_point(alpha = 0.7, size = point_size/2) +
          getDiscreteColorScale(color_palette) +
          labs(
            title = paste("Treated:", sample$name),
            x = paste(sample$dim_red_method, "1"),
            y = paste(sample$dim_red_method, "2"),
            color = if(color_by == "Population") "Cell Population" else "Cluster"
          ) +
          get_standard_theme(font_size) +
          coord_fixed(ratio = 1) # Add fixed ratio for proper scaling
        
        # Convert to plotly with completely explicit font settings
        p_plotly <- ggplotly(p, tooltip = c("color", "x", "y"), width = width, height = height)
        
        # Apply completely explicit font settings to ensure they're properly applied
        p_plotly <- p_plotly %>% layout(
          font = list(
            family = "Arial",
            size = font_size,
            color = "black"
          ),
          title = list(
            text = paste("Treated:", sample$name),
            font = list(
              family = "Arial",
              size = font_size * 1.2,
              color = "black"
            )
          ),
          xaxis = list(
            title = list(
              text = paste(sample$dim_red_method, "1"),
              font = list(
                family = "Arial",
                size = font_size * 1.1,
                color = "black"
              )
            ),
            tickfont = list(
              family = "Arial",
              size = font_size
            ),
            scaleanchor = "y",
            scaleratio = 1
          ),
          yaxis = list(
            title = list(
              text = paste(sample$dim_red_method, "2"),
              font = list(
                family = "Arial",
                size = font_size * 1.1,
                color = "black"
              )
            ),
            tickfont = list(
              family = "Arial",
              size = font_size
            )
          ),
          legend = list(
            title = list(
              text = if(color_by == "Population") "Cell Population" else "Cluster",
              font = list(
                family = "Arial",
                size = font_size,
                color = "black"
              )
            ),
            font = list(
              family = "Arial",
              size = font_size * 0.9,
              color = "black"
            ),
            bgcolor = "rgba(255, 255, 255, 0.9)",
            bordercolor = "rgba(0, 0, 0, 0.2)",
            borderwidth = 1,
            x = 0.5,
            xanchor = "center",
            y = -0.15,
            yanchor = "top",
            orientation = "h"
          ),
          hoverlabel = list(
            bgcolor = "white",
            font = list(
              family = "Arial",
              size = font_size * 0.9
            )
          ),
          margin = list(b = 80, l = 80, t = 100, r = 50)
        )
        
        return(p_plotly)
      } else {
        # If no clustering, create a simple ggplot and convert to plotly
        p <- ggplot(plot_data, aes(x = dim1, y = dim2)) +
          geom_point(alpha = 0.7, size = point_size/2, color = "firebrick") +
          labs(
            title = paste("Treated:", sample$name, "(No Clustering)"),
            x = paste(sample$dim_red_method, "1"),
            y = paste(sample$dim_red_method, "2")
          ) +
          get_standard_theme(font_size) +
          coord_fixed(ratio = 1) # Add fixed ratio for proper scaling
        
        # Convert to plotly with completely explicit font settings
        p_plotly <- ggplotly(p, tooltip = c("x", "y"), width = width, height = height)
        
        # Apply completely explicit font settings to ensure they're properly applied
        p_plotly <- p_plotly %>% layout(
          font = list(
            family = "Arial",
            size = font_size,
            color = "black"
          ),
          title = list(
            text = paste("Treated:", sample$name, "(No Clustering)"),
            font = list(
              family = "Arial",
              size = font_size * 1.2,
              color = "black"
            )
          ),
          xaxis = list(
            title = list(
              text = paste(sample$dim_red_method, "1"),
              font = list(
                family = "Arial",
                size = font_size * 1.1,
                color = "black"
              )
            ),
            tickfont = list(
              family = "Arial",
              size = font_size
            ),
            scaleanchor = "y",
            scaleratio = 1
          ),
          yaxis = list(
            title = list(
              text = paste(sample$dim_red_method, "2"),
              font = list(
                family = "Arial",
                size = font_size * 1.1,
                color = "black"
              )
            ),
            tickfont = list(
              family = "Arial",
              size = font_size
            )
          ),
          hoverlabel = list(
            bgcolor = "white",
            font = list(
              family = "Arial",
              size = font_size * 0.9
            )
          ),
          margin = list(b = 80, l = 80, t = 100, r = 50)
        )
        
        return(p_plotly)
      }
    })
    
    # Cluster mapping heatmap for comparison
    output$clusterMappingHeatmap <- renderPlot({
      req(input$clusterCompareControl, input$clusterCompareTreated)
      results <- batchResults()
      
      if (is.null(results) || is.null(results[[input$clusterCompareControl]]) || 
          is.null(results[[input$clusterCompareTreated]])) {
        return(NULL)
      }
      
      # Get the samples
      control_sample <- results[[input$clusterCompareControl]]
      treated_sample <- results[[input$clusterCompareTreated]]
      
      # Check if clustering was performed for both samples
      if (is.null(control_sample$cluster_results) || is.null(treated_sample$cluster_results)) {
        return(NULL)
      }
      
      # Get population data - use merged populations if available
      current_merge_history <- mergeHistory()
      control_pops <- control_sample$populations
      treated_pops <- treated_sample$populations
      
      if (current_merge_history$active) {
        control_pops <- current_merge_history$current_mapping
        treated_pops <- current_merge_history$current_mapping
      }
      
      # Create comparison heatmap
      createClusterComparisonHeatmap(
        control_centers = control_sample$cluster_results$centers,
        treated_centers = treated_sample$cluster_results$centers,
        control_pops = control_pops,
        treated_pops = treated_pops,
        font_size = ps$font_size
      )
    }, width = function() ps$width,
    height = function() ps$height)
    
    # Signature marker heatmap for comparison
    output$signatureMarkerHeatmap <- renderPlot({
      req(input$clusterCompareControl, input$clusterCompareTreated)
      results <- batchResults()
      
      if (is.null(results) || is.null(results[[input$clusterCompareControl]]) || 
          is.null(results[[input$clusterCompareTreated]])) {
        return(NULL)
      }
      
      # Get the samples
      control_sample <- results[[input$clusterCompareControl]]
      treated_sample <- results[[input$clusterCompareTreated]]
      
      # Check if clustering was performed for both samples
      if (is.null(control_sample$cluster_results) || is.null(treated_sample$cluster_results)) {
        return(NULL)
      }
      
      # Create signature marker heatmap
      createSignatureMarkerHeatmap(
        control_centers = control_sample$cluster_results$centers,
        treated_centers = treated_sample$cluster_results$centers,
        markers = input$batchSelectedMarkers,
        control_pops = control_sample$populations,
        treated_pops = treated_sample$populations,
        font_size = ps$font_size,
        control_name = control_sample$name,
        treated_name = treated_sample$name
      )
    }, width = function() ps$width,
    height = function() ps$height)
    
    # Cluster merge modal
    observeEvent(input$showMergeModal, {
      req(input$viewSample)
      results <- batchResults()
      if (is.null(results) || is.null(results[[input$viewSample]])) {
        return(NULL)
      }
      
      sample <- results[[input$viewSample]]
      
      # Check if we have clusters
      if (is.null(sample$cluster_results)) {
        showNotification("No clustering results available for this sample", type = "error")
        return(NULL)
      }
      
      # Initialize merge history for this sample if not already done
      current_merge_history <- mergeHistory()
      if (!current_merge_history$active) {
        # Store original cluster IDs
        original_clusters <- sample$cluster_results$cluster_ids
        
        # Set up initial merge history
        mergeHistory(list(
          active = TRUE,
          current_clusters = original_clusters,
          original_clusters = original_clusters,
          current_mapping = if (!is.null(sample$populations)) sample$populations else data.frame(Cluster = unique(original_clusters), Population = paste0("Cluster ", unique(original_clusters))),
          operations = list()
        ))
      }
      
      # Get current clusters and populations
      current_merge_history <- mergeHistory()
      current_clusters <- unique(current_merge_history$current_clusters)
      
      # Create cluster choices
      if (!is.null(sample$populations)) {
        # Use population names if available
        populations <- current_merge_history$current_mapping
        cluster_choices <- setNames(
          as.character(populations$Cluster),
          paste0(populations$Cluster, ": ", populations$Population)
        )
      } else {
        # Just use cluster IDs
        cluster_choices <- setNames(
          as.character(current_clusters),
          paste0("Cluster ", current_clusters)
        )
      }
      
      # Show modal
      showModal(modalDialog(
        title = "Merge Similar Clusters",
        
        fluidRow(
          column(12,
            checkboxGroupInput(session$ns("clustersToMerge"),
                              "Select clusters to merge:",
                              choices = cluster_choices,
                              selected = NULL),
            textInput(session$ns("mergedClusterName"), "Name for merged cluster:",
                     value = "Merged Cell Population")
          )
        ),
        
        tags$div(class = "alert alert-info",
                "This merge will be added to any previous merges. Use 'Reset to Original Clusters' to start over."),
        
        footer = tagList(
          actionButton(session$ns("performMerge"), "Merge Clusters", 
                       class = "btn-primary"),
          modalButton("Cancel")
        ),
        
        size = "m",
        easyClose = TRUE
      ))
    })
    
    # Handle cluster merging
    observeEvent(input$performMerge, {
      req(input$clustersToMerge, length(input$clustersToMerge) >= 2)
      
      # Get current state (either original or already-merged clusters)
      current_merge_history <- mergeHistory()
      
      current_clusters <- current_merge_history$current_clusters
      new_clusters <- current_clusters
      
      # Get current mapping
      new_mapping <- current_merge_history$current_mapping
      
      # Get lowest cluster ID from selection (to use as the merged ID)
      merged_id <- min(as.numeric(input$clustersToMerge))
      
      # Change all selected clusters to the merged ID
      for (cluster_id in input$clustersToMerge) {
        new_clusters[current_clusters == cluster_id] <- merged_id
      }
      
      # Update name for the merged cluster
      new_mapping$Population[new_mapping$Cluster == merged_id] <- input$mergedClusterName
      
      # Remove rows for clusters that were merged (except the target)
      new_mapping <- new_mapping[!(new_mapping$Cluster %in% setdiff(input$clustersToMerge, merged_id)), ]
      
      # Add to merge history
      operations <- current_merge_history$operations
      operations[[length(operations) + 1]] <- list(
        timestamp = Sys.time(),
        merged_clusters = input$clustersToMerge,
        target_cluster = merged_id,
        new_name = input$mergedClusterName
      )
      
      # Update merge history
      mergeHistory(list(
        active = TRUE,
        current_clusters = new_clusters,
        original_clusters = current_merge_history$original_clusters,
        current_mapping = new_mapping,
        operations = operations
      ))
      
      # Close modal and show success notification
      removeModal()
      
      # Calculate remaining clusters and show notification
      remaining_clusters <- length(unique(new_clusters))
      total_merges <- length(operations)
      
      showNotification(
        paste0("Merged into '", input$mergedClusterName, "'. You now have ",
               remaining_clusters, " clusters (", total_merges, " merge operations)"),
        type = "message"
      )
      
      # Cluster plots re-render automatically because they read mergeHistory()
      # reactively (§6.3 -- no forced sendCustomMessage re-render needed).
    })
    
    # Reset merging
    observeEvent(input$resetMerging, {
      req(input$viewSample)
      
      # Reset merge history
      mergeHistory(list(
        active = FALSE,
        current_clusters = NULL,
        original_clusters = NULL,
        current_mapping = NULL,
        operations = list()
      ))
      
      # Show notification
      showNotification("Reset to original clusters", type = "message")
      
      # Cluster plots re-render automatically because they read mergeHistory()
      # reactively (§6.3 -- no forced sendCustomMessage re-render needed).
    })
    
    # Return reactive values that might be needed by other modules
    return(list(
      batch_samples = batchSamples,
      batch_results = batchResults
    ))
  })
}
