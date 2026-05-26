# app.R

library(shiny)
library(DT)
library(openxlsx)
# source your functions and table creation scripts
source("tableCreator.R")
source("functions.R")
source("valueOverReplacement.R")

ui <- fluidPage(
  titlePanel("Fantasy Football Stats Generator"),
  sidebarLayout(
    sidebarPanel(
      tags$head(
        tags$style(HTML("
          details {
            margin: 10px 0;
            padding: 5px 10px;
            border: 1px solid #ccc;
            border-radius: 6px;
            background-color: #fafafa;
          }

          details summary {
            font-weight: bold;
            cursor: pointer;
            list-style: none; /* hide default disclosure triangle */
            position: relative;
            padding-left: 1.2em;
          }

          /* custom arrow icon */
          details summary::before {
            content: '▶';
            position: absolute;
            left: 0;
            transition: transform 0.2s ease;
          }

          details[open] summary::before {
            transform: rotate(90deg); /* arrow rotates when open */
          }
        "))
      ),
      tags$details(
        open = TRUE, # start expanded by default
        tags$summary("Scoring Settings"),
        # Input fields for user configuration
        numericInput("currentYear", "Current Year", value = 2024, min = 2000, max = 2100),
        helpText("Last full NFL season to collect data from (so for 2025 put '2024')"),
        numericInput("passingYardMultiplier", "Passing Yard Multiplier", value = 0.04),
        helpText(".04 = 1 point per 25 yards"),
        numericInput("passingTDMultiplier", "Passing TD Multiplier", value = 4),
        numericInput("pointsPerReceptionMultiplier", "Points Per Reception Multiplier", value = 0),
        helpText("Set to 0 for no PPR, 1 for 1 point per reception, etc.")
      ),
      tags$details(
        # open = FALSE,
        tags$summary("Advanced Scoring Settings"),
        numericInput("rushingYardMultiplier", "Rushing Yard Multiplier", value = 0.1),
        numericInput("rushingTDMultiplier", "Rushing TD Multiplier", value = 6),
        numericInput("receivingYardMultiplier", "Receiving Yard Multiplier", value = 0.1),
        numericInput("teReceivingYardMultiplier", "TE Receiving Yard Multiplier", value = 0.1),
        helpText("Most leagues this will match receivingYardMultiplier. Except in TE Premium leagues"),
        numericInput("receivingTDMultiplier", "Receiving TD Multiplier", value = 6),
        numericInput("interceptionMultiplier", "Interception Multiplier", value = -2),
        numericInput("fumbleMultiplier", "Fumble Multiplier", value = -2)
      ),
      tags$details(
        open = TRUE,
        tags$summary("VoRP Fields"),
        # VORP fields
        numericInput("leagueSize", "League Size (teams)", value = 12, min = 1),
        numericInput("qbStarters", "QBs per team", value = 1, min = 0),
        numericInput("rbStarters", "RBs per team", value = 2, min = 0),
        numericInput("wrStarters", "WRs per team", value = 2, min = 0),
        numericInput("teStarters", "TEs per team", value = 1, min = 0),
        numericInput("flexSpots", "Flex spots (RB/WR/TE) per team", value = 1, min = 0)
        # checkboxGroupInput("flexPositions", "Flex positions allowed", choices = c("RB", "WR", "TE"), selected = c("RB", "WR", "TE"))
      ),
      # Custom title for Excel files
      textInput("customTitle", "Custom Title (optional)", value = ""),
      # Action buttons for running analysis and downloading files
      actionButton("runAnalysis", "Run Analysis"),
      downloadButton("downloadExcel", "Download Excel"),
      downloadButton("downloadVorp", "Download VoRP Analysis")
    ),
    mainPanel(
      tabsetPanel(
        tabPanel("VoRP Table", DTOutput("vorpTable")),
        tabPanel("QB Table", DTOutput("qbTable")),
        tabPanel("RB Table", DTOutput("rbTable")),
        tabPanel("WR Table", DTOutput("wrTable")),
        tabPanel("TE Table", DTOutput("teTable")),
      )
    )
  )
)

runAnalysisCode <- function(input, results) {
  # Set config variables from input
  currentYear <- input$currentYear
  passingYardMultiplier <- input$passingYardMultiplier
  passingTDMultiplier <- input$passingTDMultiplier
  rushingYardMultiplier <- input$rushingYardMultiplier
  rushingTDMultiplier <- input$rushingTDMultiplier
  receivingYardMultiplier <- input$receivingYardMultiplier
  teReceivingYardMultiplier <- input$teReceivingYardMultiplier
  receivingTDMultiplier <- input$receivingTDMultiplier
  pointsPerReceptionMultiplier <- input$pointsPerReceptionMultiplier
  interceptionMultiplier <- input$interceptionMultiplier
  fumbleMultiplier <- input$fumbleMultiplier
  customTitle <- input$customTitle

  # Set config variables from input
  currentYear <- input$currentYear
  passingYardMultiplier <- input$passingYardMultiplier
  passingTDMultiplier <- input$passingTDMultiplier
  rushingYardMultiplier <- input$rushingYardMultiplier
  rushingTDMultiplier <- input$rushingTDMultiplier
  receivingYardMultiplier <- input$receivingYardMultiplier
  teReceivingYardMultiplier <- input$teReceivingYardMultiplier
  receivingTDMultiplier <- input$receivingTDMultiplier
  pointsPerReceptionMultiplier <- input$pointsPerReceptionMultiplier
  interceptionMultiplier <- input$interceptionMultiplier
  fumbleMultiplier <- input$fumbleMultiplier
  customTitle <- input$customTitle

  # Set league size and starter counts
  leagueSize <- input$leagueSize
  qbStarters <- input$qbStarters
  rbStarters <- input$rbStarters
  wrStarters <- input$wrStarters
  teStarters <- input$teStarters
  flexSpots <- input$flexSpots

  starter_counts <- list(
    QB = leagueSize * qbStarters,
    RB = leagueSize * rbStarters,
    WR = leagueSize * wrStarters,
    TE = leagueSize * teStarters,
    FLEX = leagueSize * flexSpots
  )

  # You may need to set these as global variables or pass them to your functions
  # Example: QB <- multiYearTable("passing", currentYear, passingYardMultiplier, ...)
  # For now, assuming your functions use global variables

  # Run your data processing (adapt as needed)
  passing <- multiYearTable("passing")
  rushing <- multiYearTable("rushing")
  receiving <- multiYearTable("receiving")
  kicking <- multiYearTable("kicking")

  # ...merge and process as in main.R, using the input values...

  # Example for QB (adapt for other positions)
  # mergeCategories <- c("Year", "Player", "Pos", "Team", "Age", "G", "GS")
  mergeCategories <- c("Year", "Player", "Pos", "Team", "Age", "G", "GS")
  mergeCategoriesRb <- c(mergeCategories, "Fmb")

  QB <- merge(x = passing, y = rushing, by.x = mergeCategories, by.y = mergeCategories, all.x = TRUE)
  QB <- QB[QB$Pos %in% "QB", ]
  QB[is.na(QB)] <- 0
  QB$"Fantasy_Points" <- passingYardMultiplier * QB$`Pa_Yds` +
    passingTDMultiplier * QB$`Pa_TDs` +
    interceptionMultiplier * QB$`Int` +
    rushingYardMultiplier * QB$`Ru_Yds` +
    rushingTDMultiplier * QB$`Ru_TDs` +
    fumbleMultiplier * QB$`Fmb`

  # Repeat for RB, WR, TE...
  # RB <- ...
  RB <- merge(x = rushing, y = receiving, by.x = mergeCategoriesRb, by.y = mergeCategoriesRb, all.x = TRUE)
  # RB <- merge(x = rushing, y = receiving, by.x = mergeCategories, by.y = mergeCategories, all.x = TRUE)
  RB <- RB[RB$Pos %in% "RB", ]
  RB[is.na(RB)] <- 0
  RB$"Fantasy_Points" <- rushingYardMultiplier * RB$`Ru_Yds` + rushingTDMultiplier * RB$`Ru_TDs` + fumbleMultiplier * RB$`Fmb` + receivingYardMultiplier * RB$`Re_Yds` + receivingTDMultiplier * RB$`Re_TDs` + pointsPerReceptionMultiplier * RB$`Rec`

  # WR <- ...
  WR <- receiving[receiving$Pos %in% "WR", ]
  WR$"Fantasy_Points" <- receivingYardMultiplier * WR$`Re_Yds` + receivingTDMultiplier * WR$`Re_TDs` + pointsPerReceptionMultiplier * WR$`Rec` + fumbleMultiplier * WR$`Fmb`

  # TE <- ...
  TE <- receiving[receiving$Pos %in% "TE", ]
  TE$"Fantasy_Points" <- teReceivingYardMultiplier * TE$`Re_Yds` + receivingTDMultiplier * TE$`Re_TDs` + pointsPerReceptionMultiplier * TE$`Rec` + fumbleMultiplier * TE$`Fmb`

  # Create export tables (tables from most recent year)
  QB.export <- createTableToExport(QB, currentYear)
  RB.export <- createTableToExport(RB, currentYear)
  WR.export <- createTableToExport(WR, currentYear)
  TE.export <- createTableToExport(TE, currentYear)

  # Store results
  # results$QB <- QB
  # results$RB <- RB
  # results$WR <- WR
  # results$TE <- TE
  results$QB <- QB.export
  results$RB <- RB.export
  results$WR <- WR.export
  results$TE <- TE.export
}

runVorpAnalysis <- function(input, results) {
  library(dplyr)
  QB <- results$QB
  RB <- results$RB
  WR <- results$WR
  TE <- results$TE

  # Defensive checks for input tables
  if (is.null(QB) || is.null(RB) || is.null(WR) || is.null(TE)) {
    stop("One or more position tables are missing. Please run analysis first.")
  }

  # Starter counts from input
  leagueSize <- as.numeric(input$leagueSize)
  qbStarters <- as.numeric(input$qbStarters)
  rbStarters <- as.numeric(input$rbStarters)
  wrStarters <- as.numeric(input$wrStarters)
  teStarters <- as.numeric(input$teStarters)
  flexSpots <- as.numeric(input$flexSpots)

  # Defensive checks for starter counts
  if (any(is.na(c(leagueSize, qbStarters, rbStarters, wrStarters, teStarters, flexSpots)))) {
    stop("Starter counts must be numeric and not NA.")
  }

  starter_counts <- list(
    QB = leagueSize * qbStarters,
    RB = leagueSize * rbStarters,
    WR = leagueSize * wrStarters,
    TE = leagueSize * teStarters,
    FLEX = leagueSize * flexSpots
  )

  top_n <- 100
  avg_QB <- getAvgPointsByRank(QB, "QB", top_n)
  avg_RB <- getAvgPointsByRank(RB, "RB", top_n)
  avg_WR <- getAvgPointsByRank(WR, "WR", top_n)
  avg_TE <- getAvgPointsByRank(TE, "TE", top_n)

  # Assign flex starters using the averaged rank data
  starter_counts <- assign_flex_starters(avg_RB, avg_WR, avg_TE, starter_counts)

  # Defensive checks for VORP tables
  for (df in list(avg_QB, avg_RB, avg_WR, avg_TE)) {
    if (!("Rank" %in% colnames(df)) || !("Avg_Fantasy_Points" %in% colnames(df))) {
      stop("VORP calculation failed: missing columns in average points tables.")
    }
    if (!is.numeric(df$Rank) || !is.numeric(df$Avg_Fantasy_Points)) {
      stop("VORP calculation failed: Rank and Avg_Fantasy_Points must be numeric.")
    }
  }

  avg_QB <- calculateVoRP(avg_QB, starter_counts$QB)
  avg_RB <- calculateVoRP(avg_RB, starter_counts$RB)
  avg_WR <- calculateVoRP(avg_WR, starter_counts$WR)
  avg_TE <- calculateVoRP(avg_TE, starter_counts$TE)

  avg_all_vorp <- bind_rows(avg_QB, avg_RB, avg_WR, avg_TE)
  avg_all_vorp$Label <- paste0(avg_all_vorp$Position, avg_all_vorp$Rank)
  avg_all_vorp$Pos <- avg_all_vorp$Position
  avg_all_vorp_sorted <- avg_all_vorp[order(-avg_all_vorp$VoRP), c("Label", "VoRP", "Avg_Fantasy_Points", "Pos")]
  avg_all_vorp_sorted$VoRP <- round(avg_all_vorp_sorted$VoRP, 1)
  avg_all_vorp_sorted$Avg_Fantasy_Points <- round(avg_all_vorp_sorted$Avg_Fantasy_Points, 1)

  results$avg_QB <- avg_QB
  results$avg_RB <- avg_RB
  results$avg_WR <- avg_WR
  results$avg_TE <- avg_TE
  results$VoRP <- avg_all_vorp_sorted

  # Add a # or Index column
  results$VoRP <- results$VoRP %>%
    mutate(`#` = row_number()) %>%
    relocate(`#`, .before = 1)
}

# Function to apply gradient coloring to a single column
apply_column_gradient <- function(dt, df, column, n = 32, high_is_good = TRUE) {
  # Subset top n rows
  df_subset <- df[1:min(n, nrow(df)), , drop = FALSE]

  # Get the values to scale
  values <- df_subset[[column]]

  # Defensive check: skip if all NA or no variance
  if (all(is.na(values)) || diff(range(values, na.rm = TRUE)) == 0) {
    message(sprintf("Skipping gradient for column '%s' (all NA or zero range)", column))
    return(dt)
  }

  # Define min/max
  min_val <- min(values, na.rm = TRUE)
  max_val <- max(values, na.rm = TRUE)

  # Palette
  if (high_is_good) {
    pal <- colorRampPalette(c("red", "white", "green"))
  } else {
    pal <- colorRampPalette(c("green", "white", "red"))
  }

  # large amount of steps for smooth gradient
  colors <- pal(20)
  breaks <- seq(min_val, max_val, length.out = length(colors) + 1)
  cuts <- breaks[-c(1, length(breaks))]
  backgroundColor <- styleInterval(cuts, colors)

  # Apply style to dt and return it
  dt <- dt %>%
    formatStyle(
      columns = column,
      backgroundColor = backgroundColor
    )

  return(dt)
}

# Function to render any position table
render_position_table <- function(df, pos, order_col = "Fantasy_Points",
                                  round_cols = NULL,
                                  gradient_cols = NULL,
                                  gradient_n = 32,
                                  gradient_direction = NULL) {
  # Top-N cutoff based on Fantasy_Points
  top_n <- ifelse(pos %in% c("QB", "TE"), 32, 64)

  # Sort by Fantasy_Points and slice top N (used for gradients)
  df_top <- df %>%
    dplyr::arrange(dplyr::desc(Fantasy_Points)) %>%
    dplyr::slice_head(n = top_n)

  # Define hidden columns
  hidden_cols_all <- c("Year", "Pos", "Team", "GS")
  hidden_cols_qb <- c(
    "QBrec", "Cmp", "Pa_Att", "TD.", "Int.", "Pa_1D", "Succ..x", "Pa_Lng",
    "AY_A", "Yd_Com", "QBR", "Sk", "Sk_Yds", "Sk.", "X4QC", "GWD", "Ru_Att",
    "Ru_1D", "Succ..y", "Ru_Lng", "Ru_Yds_G", "A.G", "Fmb", "Awards"
  )
  hidden_cols_rb <- c(
    "Fmb", "Ru_1D", "Succ..x", "Ru_Lng", "A.G", "Awards.x", "Rec", "Re_1D",
    "Succ..y", "Re_Lng", "Re_G", "Ctch.", "Tgt", "Y.Tgt", "Awards.y"
  )
  hidden_cols_wrte <- c("Re_1D", "Succ.", "Re_Lng", "Re_G", "Fmb", "Awards")

  hidden_cols <- hidden_cols_all
  if (pos == "QB") hidden_cols <- c(hidden_cols, hidden_cols_qb)
  if (pos == "RB") hidden_cols <- c(hidden_cols, hidden_cols_rb)
  if (pos %in% c("WR", "TE")) hidden_cols <- c(hidden_cols, hidden_cols_wrte)

  # ---- Debug: show available columns
  message("Available df cols: ", paste(names(df), collapse = ", "))

  # Never hide these (safety)
  protect_cols <- unique(c(order_col, "Fantasy_Points"))

  # Match against real df names (no make.names)
  hidden_cols_matched <- intersect(hidden_cols, names(df))
  hidden_cols_matched <- setdiff(hidden_cols_matched, protect_cols)

  # Build indices
  hidden_idx_r <- which(names(df) %in% hidden_cols_matched) # R: 1-based
  hidden_idx_js <- hidden_idx_r - 1 # DataTables: 0-based

  # ---- Debug: what we asked to hide, matched, and indices
  # message("Requested hidden cols: ", paste(hidden_cols, collapse = ", "))
  # message("Hidden cols matched: ", paste(hidden_cols_matched, collapse = ", "))
  # message("Hidden cols NOT found: ", paste(setdiff(hidden_cols, names(df)), collapse = ", "))
  # message("Protected (never hide) cols: ", paste(protect_cols, collapse = ", "))
  # message("Hidden indices (R 1-based): ", paste(hidden_idx_r, collapse = ", "))
  # message("Hidden indices (DT 0-based): ", paste(hidden_idx_js, collapse = ", "))
  # # Optional: show mapping 1-based index -> name
  # message("Index->Name map: ", paste(sprintf("%d=%s", seq_along(names(df)), names(df)), collapse = ", "))

  # Build the datatable (NOTE: we still show full df; gradients use df_top)
  dt <- DT::datatable(
    df,
    extensions = c("Buttons", "ColReorder", "FixedHeader"),
    options = list(
      dom = "Bfrtip",
      buttons = c("colvis"),
      pageLength = top_n, # rows per page
      autoWidth = TRUE,
      colReorder = TRUE,
      fixedHeader = TRUE,
      order = list(list(which(colnames(df) == order_col) - 1, "desc")), # DT expects 0-based here too
      columnDefs = list(list(visible = FALSE, targets = hidden_idx_js))
    ),
    rownames = FALSE
  )

  # Round numeric columns
  if (!is.null(round_cols)) {
    dt <- dt %>% formatRound(columns = round_cols, digits = 1)
  }

  # Apply gradient coloring per column
  if (!is.null(gradient_cols)) {
    for (col in gradient_cols) {
      high_good <- if (!is.null(gradient_direction) && col %in% names(gradient_direction)) {
        gradient_direction[[col]]
      } else {
        TRUE
      }

      dt <- apply_column_gradient(dt, df_top, col, n = gradient_n, high_is_good = high_good)
    }
  }

  return(dt)
}

# Gradient direction maps
qb_gradient <- c(
  "Cmp." = TRUE, "Pa_Yds" = TRUE, "Pa_TDs" = TRUE, "Pa_Yds_A" = TRUE, "Pa_Yds_G" = TRUE,
  "NY.A" = TRUE, "ANY.A" = TRUE, "Ru_Yds" = TRUE, "Ru_TDs" = TRUE, "Ru_Yds_A" = TRUE,
  "Fantasy_Points" = TRUE
)
rb_gradient <- c(
  "Ru_Att." = TRUE, "Ru_Yds" = TRUE, "Ru_TDs" = TRUE, "Ru_Yds_A" = TRUE, "Ru_Yds_G" = TRUE,
  "Tgt" = TRUE, "Re_Yds" = TRUE, "Yd_Rec" = TRUE, "Re_TDs" = TRUE, "Y.Tgt" = TRUE, "Fantasy_Points" = TRUE
)
wrte_gradient <- c(
  "Tgt" = TRUE, "Re_Yds" = TRUE, "Yd_Rec" = TRUE, "Re_TDs" = TRUE, "Re_Yds_G" = TRUE, "Y.Tgt" = TRUE, "Fantasy_Points" = TRUE
)

# For high-to-low columns like Age or Int
high_to_low_cols <- c("Age", "Int")

server <- function(input, output, session) {
  # Store results in reactive values
  results <- reactiveValues(
    QB = NULL, RB = NULL, WR = NULL, TE = NULL
  )

  observeEvent(input$runAnalysis, {
    runAnalysisCode(input, results)
    runVorpAnalysis(input, results)
  })

  # Position tables
  output$qbTable <- renderDT({
    req(results$QB)
    render_position_table(
      results$QB,
      pos = "QB",
      round_cols = c("Fantasy_Points"),
      gradient_cols = c(names(qb_gradient), high_to_low_cols),
      gradient_direction = c(qb_gradient, setNames(rep(FALSE, length(high_to_low_cols)), high_to_low_cols)),
      gradient_n = 32
    )
  })

  output$rbTable <- renderDT({
    req(results$RB)
    render_position_table(
      results$RB,
      pos = "RB",
      round_cols = c("Fantasy_Points"),
      gradient_cols = c(names(rb_gradient), high_to_low_cols),
      gradient_direction = c(rb_gradient, setNames(rep(FALSE, length(high_to_low_cols)), high_to_low_cols)),
      gradient_n = 64
    )
  })

  output$wrTable <- renderDT({
    req(results$WR)
    render_position_table(
      results$WR,
      pos = "WR",
      round_cols = c("Fantasy_Points"),
      gradient_cols = c(names(wrte_gradient), high_to_low_cols),
      gradient_direction = c(wrte_gradient, setNames(rep(FALSE, length(high_to_low_cols)), high_to_low_cols)),
      gradient_n = 64
    )
  })

  output$teTable <- renderDT({
    req(results$TE)
    render_position_table(
      results$TE,
      pos = "TE",
      round_cols = c("Fantasy_Points"),
      gradient_cols = c(names(wrte_gradient), high_to_low_cols),
      gradient_direction = c(wrte_gradient, setNames(rep(FALSE, length(high_to_low_cols)), high_to_low_cols)),
      gradient_n = 32
    )
  })

  # VoRP table with gradient on Avg_Fantasy_Points, all rows
  output$vorpTable <- renderDT({
    req(results$VoRP)

    # VoRP table sorting
    voRP_col_index <- which(colnames(results$VoRP) == "VoRP")
    if (length(voRP_col_index) == 0) {
      voRP_col_index <- which(sapply(results$VoRP, is.numeric))[1]
    }

    datatable(
      results$VoRP,
      extensions = c("Buttons", "ColReorder", "FixedHeader"),
      options = list(
        dom = "Bfrtip",
        buttons = c("colvis"),
        pageLength = 25,
        autoWidth = TRUE,
        colReorder = TRUE,
        fixedHeader = TRUE,
        order = list(list(2, "desc")),
        columnDefs = list(list(visible = FALSE, targets = which(colnames(results$VoRP) == "Pos") - 1))
      ),
      rownames = FALSE
    ) %>%
      formatRound(columns = c("VoRP", "Avg_Fantasy_Points"), digits = 1) %>%
      formatStyle(
        "Label",
        color = styleEqual(
          c("QB", "RB", "WR", "TE"),
          c("#00AA00", "#0000FF", "#FF0000", "#FF8800")
        ),
        valueColumns = "Pos"
      ) %>%
      formatStyle(
        "Avg_Fantasy_Points",
        background = styleColorBar(results$VoRP$Avg_Fantasy_Points, "lightgreen"),
        fontWeight = styleInterval(mean(results$VoRP$Avg_Fantasy_Points), c("normal", "bold"))
      )
  })

  # Download Excel
  output$downloadExcel <- downloadHandler(
    filename = function() {
      paste0(input$currentYear, "_Stats", if (input$customTitle != "") paste0("_", input$customTitle) else "", ".xlsx")
    },
    content = function(file) {
      wb <- createWorkbook()
      addWorksheet(wb, "QB")
      writeData(wb, "QB", results$QB)
      addWorksheet(wb, "RB")
      writeData(wb, "RB", results$RB)
      addWorksheet(wb, "WR")
      writeData(wb, "WR", results$WR)
      addWorksheet(wb, "TE")
      writeData(wb, "TE", results$TE)
      saveWorkbook(wb, file, overwrite = TRUE)
    }
  )

  # Download VoRP Analysis
  output$downloadVorp <- downloadHandler(
    filename = function() {
      paste0("VoRP_Analysis_", Sys.Date(), ".xlsx")
    },
    content = function(file) {
      # Always run analysis before download
      runAnalysisCode(input, results)
      runVorpAnalysis(input, results)

      # Pull VORP table from results
      avg_QB <- results$avg_QB
      avg_RB <- results$avg_RB
      avg_WR <- results$avg_WR
      avg_TE <- results$avg_TE
      avg_all_vorp_sorted <- results$VoRP
      req(avg_all_vorp_sorted)

      # Create league details dataframe
      league_details <- data.frame(
        Setting = c("Teams", "QBs", "RBs", "WRs", "TEs", "Flex (RB/WR/TE)"),
        Value = c(
          as.numeric(input$leagueSize),
          as.numeric(input$qbStarters),
          as.numeric(input$rbStarters),
          as.numeric(input$wrStarters),
          as.numeric(input$teStarters),
          as.numeric(input$flexSpots)
        )
      )

      wb <- createWorkbook()
      addWorksheet(wb, "All Positions")
      addWorksheet(wb, "QB")
      addWorksheet(wb, "RB")
      addWorksheet(wb, "WR")
      addWorksheet(wb, "TE")

      # Create the 1st "All Positions" sheet
      writeData(wb, "All Positions", avg_all_vorp_sorted)
      # Add league details data to "All Positions" starting at column F (col = 6), row 2
      league_details_start_col <- 6
      league_details_start_row <- 2
      writeData(wb, "All Positions", league_details, startCol = league_details_start_col, startRow = league_details_start_row)


      # League details table styling

      # Add border style
      border_style <- createStyle(border = c("TOP", "BOTTOM", "LEFT", "RIGHT"), borderStyle = "thin")

      # Add borders around league details table
      addStyle(
        wb,
        sheet = "All Positions",
        style = border_style,
        rows = league_details_start_row:(nrow(league_details) + league_details_start_row), # +1 if you want to include header
        cols = league_details_start_col:(league_details_start_col + 1),
        gridExpand = TRUE,
        stack = TRUE
      )

      ### Add extra styling

      # All Positions sheet styling

      # Assume avg_all_vorp_sorted is your table with columns: Label, VoRP, Avg_Fantasy_Points
      # leagueSize is your number of teams

      # --- 1. Add a line after last positive VoRP player ---
      last_positive_row <- max(which(avg_all_vorp_sorted$VoRP >= 0))
      line_style <- openxlsx::createStyle(
        border = "BOTTOM", # must match exactly LEFT, RIGHT, TOP, BOTTOM
        borderStyle = "thick",
        borderColour = "#000000"
      )

      addStyle(
        wb,
        sheet = "All Positions",
        style = line_style,
        rows = last_positive_row + 1, # +1 if header row exists
        cols = 1:ncol(avg_all_vorp_sorted),
        gridExpand = TRUE,
        stack = TRUE
      )

      # --- 2. Make every nth player bold for each position ---
      bold_style <- createStyle(textDecoration = "bold")
      league_size <- as.numeric(input$leagueSize)
      # Bold every nth row (excluding header), where n = league size
      n_rows <- nrow(avg_all_vorp_sorted)
      bold_rows <- which((seq_len(n_rows) %% league_size) == 0)
      if (length(bold_rows) > 0) {
        addStyle(
          wb,
          sheet = "All Positions",
          style = bold_style,
          rows = bold_rows + 1, # +1 for header row
          cols = 1:ncol(avg_all_vorp_sorted),
          gridExpand = TRUE,
          stack = TRUE
        )
      }


      writeData(wb, "All Positions", avg_all_vorp_sorted)
      # Apply styles for Label (1st) column based on position
      style_QB <- createStyle(fontColour = "#00AA00") # green
      style_RB <- createStyle(fontColour = "#0000FF") # blue
      style_WR <- createStyle(fontColour = "#FF0000") # red
      style_TE <- createStyle(fontColour = "#FF8800") # orange

      labels_col_index <- 2
      labels <- avg_all_vorp_sorted$Label
      for (i in seq_along(labels)) {
        if (startsWith(labels[i], "QB")) {
          addStyle(wb, "All Positions", style_QB, rows = i + 1, cols = labels_col_index, gridExpand = TRUE)
        } else if (startsWith(labels[i], "RB")) {
          addStyle(wb, "All Positions", style_RB, rows = i + 1, cols = labels_col_index, gridExpand = TRUE)
        } else if (startsWith(labels[i], "WR")) {
          addStyle(wb, "All Positions", style_WR, rows = i + 1, cols = labels_col_index, gridExpand = TRUE)
        } else if (startsWith(labels[i], "TE")) {
          addStyle(wb, "All Positions", style_TE, rows = i + 1, cols = labels_col_index, gridExpand = TRUE)
        }
      }

      writeData(wb, "QB", avg_QB)
      writeData(wb, "RB", avg_RB)
      writeData(wb, "WR", avg_WR)
      writeData(wb, "TE", avg_TE)
      saveWorkbook(wb, file, overwrite = TRUE)
    }
  )
}

shinyApp(ui, server)
