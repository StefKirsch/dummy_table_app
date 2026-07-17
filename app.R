# app.R
# Install once if needed:
# install.packages(c("shiny", "DT", "writexl"))

library(shiny)
library(DT)

set.seed(42)

# Fake qualitative coding data
n <- 25

interview_counts <- as.vector(
  rmultinom(1, n - 3, prob = rep(1, 3))
) + 1

interviews <- rep(
  paste0("Interview ", 1:3),
  times = interview_counts
)

base_data <- data.frame(
  Interview = interviews,
  Speaker = rep("<Select Speaker>", n),
  Theme = sample(
    c("Trust", "Usability", "Confusion", "Motivation", "Barrier", "Delight"),
    n,
    replace = TRUE
  ),
  Sentiment = sample(
    c("Positive", "Neutral", "Negative", "Mixed"),
    n,
    replace = TRUE
  ),
  Confidence = round(runif(n, 0.35, 0.99), 2),
  Mentions = rep(NA_integer_, n),
  Comment = rep("Enter Comment here", n),
  stringsAsFactors = FALSE
)

ui <- fluidPage(
  tags$head(
    tags$style(HTML("
      body {
        background: #f8fafc;
        font-family: Inter, system-ui, -apple-system, BlinkMacSystemFont, 'Segoe UI', sans-serif;
      }

      .app-title {
        margin-top: 22px;
        margin-bottom: 6px;
        font-weight: 800;
        letter-spacing: -0.03em;
      }

      .subtitle {
        color: #64748b;
        margin-bottom: 18px;
      }

      .status-pill {
        display: inline-block;
        padding: 7px 12px;
        border-radius: 999px;
        font-weight: 800;
        margin-bottom: 16px;
      }

      .status-saved {
        background: #dcfce7;
        color: #166534;
      }

      .status-unsaved {
        background: #fee2e2;
        color: #991b1b;
      }

      .toolbar {
        display: flex;
        gap: 10px;
        margin-bottom: 18px;
        flex-wrap: wrap;
      }

      .btn {
        border-radius: 999px;
        font-weight: 700;
      }

      .panel {
        background: white;
        border: 1px solid #e2e8f0;
        border-radius: 20px;
        padding: 18px;
        box-shadow: 0 12px 30px rgba(15, 23, 42, 0.07);
      }

      table.dataTable tbody tr:hover {
        background-color: #f1f5f9 !important;
      }

      table.dataTable tbody td {
        vertical-align: middle;
      }

      .speaker-select {
        width: 100%;
        min-width: 145px;
        padding: 5px 8px;
        border-radius: 999px;
        border: 1px solid #cbd5e1;
        background: white;
        font-weight: 700;
        color: #0f172a;
      }

      .editable-note {
        color: #475569;
        margin-bottom: 10px;
      }

      .theme-badge {
        display: inline-block;
        color: #0f172a;
        padding: 5px 10px;
        border-radius: 999px;
        font-weight: 800;
        font-size: 12px;
        border: 1px solid rgba(15, 23, 42, 0.08);
      }

      .sentiment-badge {
        display: inline-block;
        color: white;
        padding: 5px 10px;
        border-radius: 999px;
        font-weight: 800;
        font-size: 12px;
      }

      .bar-wrap {
        position: relative;
        height: 25px;
        width: 110px;
        background: #e2e8f0;
        border-radius: 999px;
        overflow: hidden;
        font-size: 12px;
        font-weight: 800;
        color: #0f172a;
        text-align: center;
        line-height: 25px;
      }

      .bar-fill {
        position: absolute;
        left: 0;
        top: 0;
        bottom: 0;
        background: linear-gradient(90deg, #93c5fd, #2563eb);
        z-index: 0;
      }

      .bar-wrap span {
        position: relative;
        z-index: 1;
      }

      .positive-row {
        box-shadow: inset 5px 0 0 #16a34a;
      }

      .low-confidence {
        box-shadow: inset 5px 0 0 #dc2626;
      }

      .excerpt-cell {
        max-width: 480px;
        white-space: normal !important;
        line-height: 1.35;
      }

      .dtrg-group {
        background: #0f172a !important;
        color: white !important;
        font-weight: 800;
      }
    ")),
    
    # Warn only when there are unsaved edits.
    tags$script(HTML("
      window.hasUnsavedChanges = false;

      Shiny.addCustomMessageHandler('unsaved-status', function(value) {
        window.hasUnsavedChanges = value;
      });

      window.addEventListener('beforeunload', function(e) {
        if (window.hasUnsavedChanges) {
          e.preventDefault();
          e.returnValue = '';
        }
      });
    "))
  ),
  
  h1("Editable Qualitative Coding Table", class = "app-title"),
  
  div(
    "Edit the table, select speakers from the dropdowns, then export to CSV or Excel. Closing the tab warns only when changes are unsaved.",
    class = "subtitle"
  ),
  
  uiOutput("save_status"),
  
  div(
    class = "toolbar",
    downloadButton("save_csv", "Save current table as CSV"),
    downloadButton("save_excel", "Save current table as Excel")
  ),
  
  div(
    class = "panel",
    div(
      "Tip: select the speaker from the dropdown. Editable cells include Mentions and Comment.",
      class = "editable-note"
    ),
    DTOutput("coding_table")
  )
)

server <- function(input, output, session) {
  raw_data <- reactiveVal(base_data)
  unsaved <- reactiveVal(FALSE)
  
  mark_unsaved <- function(value) {
    unsaved(value)
    session$sendCustomMessage("unsaved-status", value)
  }
  
  output$save_status <- renderUI({
    if (isTRUE(unsaved())) {
      div("Unsaved changes", class = "status-pill status-unsaved")
    } else {
      div("All changes saved", class = "status-pill status-saved")
    }
  })
  
  make_speaker_dropdown <- function(value, row_id) {
    choices <- c("<Select Speaker>", "Participant", "Moderator", "Observer")
    
    options_html <- paste(
      vapply(
        choices,
        function(choice) {
          selected <- if (identical(value, choice)) " selected" else ""
          
          sprintf(
            '<option value="%s"%s>%s</option>',
            htmltools::htmlEscape(choice),
            selected,
            htmltools::htmlEscape(choice)
          )
        },
        character(1)
      ),
      collapse = ""
    )
    
    sprintf(
      '<select class="speaker-select" data-row-id="%s">%s</select>',
      row_id,
      options_html
    )
  }
  
  make_display_data <- function(df) {
    theme_colors <- c(
      Trust = "#dbeafe",
      Usability = "#dcfce7",
      Confusion = "#fee2e2",
      Motivation = "#fef3c7",
      Barrier = "#f3e8ff",
      Delight = "#ccfbf1",
      "Type here" = "#ffedd5"
    )
    
    sentiment_colors <- c(
      Positive = "#16a34a",
      Neutral = "#64748b",
      Negative = "#dc2626",
      Mixed = "#9333ea",
      "Type here" = "#f97316"
    )
    
    theme_bg <- ifelse(
      df$Theme %in% names(theme_colors),
      theme_colors[df$Theme],
      "#e0f2fe"
    )
    
    sentiment_bg <- ifelse(
      df$Sentiment %in% names(sentiment_colors),
      sentiment_colors[df$Sentiment],
      "#0ea5e9"
    )
    
    confidence_pct <- pmax(
      0,
      pmin(100, round(as.numeric(df$Confidence) * 100))
    )
    
    display <- df
    
    display$Speaker <- mapply(
      make_speaker_dropdown,
      df$Speaker,
      seq_len(nrow(df)),
      USE.NAMES = FALSE
    )
    
    display$Theme <- sprintf(
      '<span class="theme-badge" style="background:%s;">%s</span>',
      theme_bg,
      htmltools::htmlEscape(df$Theme)
    )
    
    display$Sentiment <- sprintf(
      '<span class="sentiment-badge" style="background:%s;">%s</span>',
      sentiment_bg,
      htmltools::htmlEscape(df$Sentiment)
    )
    
    display$Confidence <- sprintf(
      '<div class="bar-wrap"><div class="bar-fill" style="width:%s%%;"></div><span>%s%%</span></div>',
      confidence_pct,
      confidence_pct
    )
    
    display
  }
  
  output$coding_table <- renderDT({
    display_data <- make_display_data(raw_data())
    
    datatable(
      display_data,
      rownames = FALSE,
      escape = FALSE,
      editable = list(
        target = "cell",
        
        # Zero-based column indices after removing Segment:
        # 0 Interview
        # 1 Speaker
        # 2 Theme
        # 3 Sentiment
        # 4 Confidence
        # 5 Mentions
        # 6 Comment
        #
        # Disable normal DT editing for HTML-rendered columns.
        # Speaker is handled by the dropdown.
        disable = list(columns = c(0, 1, 2, 3, 4))
      ),
      extensions = c("RowGroup", "FixedHeader"),
      class = "stripe hover compact",
      options = list(
        pageLength = 12,
        autoWidth = TRUE,
        fixedHeader = TRUE,
        
        # Group rows by Interview.
        rowGroup = list(dataSrc = 0),
        
        # Hide the Interview column because it is used as the group header.
        columnDefs = list(
          list(visible = FALSE, targets = 0),
          list(width = "160px", targets = 1),
          list(width = "110px", targets = 2),
          list(width = "110px", targets = 3),
          list(width = "130px", targets = 4),
          list(className = "excerpt-cell", targets = 6)
        ),
        
        # Row-level styling.
        createdRow = JS("
          function(row, data, dataIndex) {
            var sentiment = $('<div>' + data[3] + '</div>').text();
            var confidenceText = $('<div>' + data[4] + '</div>').text();
            var confidence = parseInt(confidenceText, 10);

            if (sentiment === 'Positive') {
              $(row).addClass('positive-row');
            }

            if (confidence < 55) {
              $(row).addClass('low-confidence');
            }
          }
        "),
        
        # Listen to dropdown changes and send them back to Shiny.
        drawCallback = JS("
          function(settings) {
            $('.speaker-select').off('change').on('change', function() {
              Shiny.setInputValue(
                'speaker_changed',
                {
                  row_id: $(this).data('row-id'),
                  value: $(this).val(),
                  nonce: Math.random()
                },
                {priority: 'event'}
              );
            });
          }
        ")
      )
    ) |>
      formatStyle(
        "Mentions",
        background = styleInterval(
          c(5, 10, 15),
          c("#ffffff", "#fef9c3", "#fed7aa", "#fecaca")
        ),
        fontWeight = styleInterval(
          c(10),
          c("normal", "bold")
        )
      )
  })
  
  observeEvent(input$coding_table_cell_edit, {
    info <- input$coding_table_cell_edit
    
    df <- raw_data()
    
    row <- info$row
    col <- info$col + 1
    value <- info$value
    column_name <- names(df)[col]
    
    if (column_name %in% c("Confidence", "Mentions")) {
      value <- suppressWarnings(as.numeric(value))
      
      if (is.na(value)) {
        showNotification(
          paste("Invalid numeric value for", column_name),
          type = "error"
        )
        return()
      }
    }
    
    if (column_name == "Confidence") {
      value <- max(0, min(1, value))
    }
    
    if (column_name == "Mentions") {
      value <- max(0, round(value))
    }
    
    old_value <- df[row, col]
    
    if (!identical(as.character(old_value), as.character(value))) {
      df[row, col] <- value
      raw_data(df)
      mark_unsaved(TRUE)
    }
  })
  
  observeEvent(input$speaker_changed, {
    info <- input$speaker_changed
    
    df <- raw_data()
    
    row_id <- as.integer(info$row_id)
    
    if (is.na(row_id) || row_id < 1 || row_id > nrow(df)) {
      showNotification(
        "Could not identify the changed speaker row.",
        type = "error"
      )
      return()
    }
    
    old_value <- df$Speaker[row_id]
    new_value <- info$value
    
    if (!identical(old_value, new_value)) {
      df$Speaker[row_id] <- new_value
      raw_data(df)
      mark_unsaved(TRUE)
    }
  })
  
  output$save_csv <- downloadHandler(
    filename = function() {
      paste0("coding_table_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".csv")
    },
    content = function(file) {
      write.csv(raw_data(), file, row.names = FALSE, na = "")
      mark_unsaved(FALSE)
    }
  )
  
  output$save_excel <- downloadHandler(
    filename = function() {
      paste0("coding_table_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".xlsx")
    },
    content = function(file) {
      if (!requireNamespace("writexl", quietly = TRUE)) {
        stop("Package 'writexl' is required. Install it with install.packages('writexl').")
      }
      
      writexl::write_xlsx(raw_data(), file)
      mark_unsaved(FALSE)
    }
  )
}

shinyApp(ui, server)