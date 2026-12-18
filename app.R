#calculating dilution based on Nanodrop concentration output in tsv file

library(shiny)
library(readr)
library(dplyr)
library(DT)
library(openxlsx)

ui <- fluidPage(
  titlePanel("Keck MS & Proteomics Resource Nanodrop Result Processor"),
  
  sidebarLayout(
    sidebarPanel(
      fileInput("file", "Upload TSV File", accept = c(".tsv", ".txt")),
      textInput("sample_name", "Sample Name"),
      textInput("instrument", "Instrument"),
      numericInput("total_volume", "Total Volume (µL)", value = 40),
      numericInput("rtc_volume", "RTC Volume (ul, 1/4dil)", value = NA, step = 1),
      numericInput("conc_factor", "Concentration Factor (ug/ul)", value = 0.05, step = 0.01),
      textAreaInput("descriptions", "Descriptions (1 per line)",
                    value = "Samples dissolved in 30ul LB (98%H2O, 2%ACN, 0.2%TFA)\n#for .250ug (calc) on column (5ul injection at 0.05 ug/ul)"
      ),
      actionButton("process", "Preview"),
      downloadButton("savexlsx", "Save"),
      fileInput("savefile", "Choose Excel file to append to", accept = ".xlsx"),
      actionButton("save", "Append"),
      downloadButton("downloadExcel", "Download Appended Excel")
    ),
    
    mainPanel(
      h4("File Status"),
      verbatimTextOutput("file_status"),
      h4("Preview"),
      h5("Click the Preview button to update the table after making changes in the left panel. Changes made directly to the table are saved automatically"),
      verbatimTextOutput("title_preview"),
      DTOutput("table_preview"),
      uiOutput("desc_preview"),
      verbatimTextOutput("save_status")
    )
  )
)

server <- function(input, output, session) {
  
  raw_data <- reactive({
    req(input$file)
    tryCatch({
      read_tsv(input$file$datapath, show_col_types = FALSE)
    }, error = function(e) {
      output$file_status <- renderText(paste("❌ Failed to read TSV:", e$message))
      NULL
    })
  })
  
  # Store processed data that can be edited
  data_store <- reactiveValues(data = NULL)
  title_text <- reactiveVal()
  desc_lines <- reactiveVal()
  
  observe({
    req(input$conc_factor)
    calc_mass <- input$conc_factor * 5
    new_desc <- paste0("Samples dissolved in 30ul LB (98%H2O, 2%ACN, 0.2%TFA)\n#for ",
                       sprintf("%.3f", calc_mass), "ug (calc) on column (5ul injection at ",
                       input$conc_factor, " ug/ul)")
    updateTextAreaInput(session, "descriptions", value = new_desc)
  })
  
  # Function to detect and parse date/time columns
  parse_datetime <- function(df) {
    col_names <- colnames(df)
    
    # Look for common date/time column patterns
    date_col_idx <- which(grepl("date|time|created|modified|measured", col_names, ignore.case = TRUE))[1]
    
    if (!is.na(date_col_idx)) {
      date_col <- df[[date_col_idx]]
      
      # Try different date/time formats, prioritizing AM/PM format based on your data
      parsed_dt <- tryCatch({
        # Try MM/DD/YYYY HH:MM:SS AM/PM format (your data format)
        as.POSIXct(date_col, format = "%m/%d/%Y %I:%M:%S %p")
      }, error = function(e) {
        tryCatch({
          # Try M/D/YYYY HH:MM:SS AM/PM format (single digit month/day)
          as.POSIXct(date_col, format = "%m/%d/%Y %I:%M:%S %p")
        }, error = function(e) {
          tryCatch({
            # Try 24-hour format
            as.POSIXct(date_col, format = "%m/%d/%Y %H:%M:%S")
          }, error = function(e) {
            tryCatch({
              # Try standard datetime formats
              as.POSIXct(date_col, format = "%Y-%m-%d %H:%M:%S")
            }, error = function(e) {
              tryCatch({
                as.POSIXct(date_col, format = "%d/%m/%Y %H:%M:%S")
              }, error = function(e) {
                tryCatch({
                  # Try just date formats
                  as.POSIXct(paste(date_col, "00:00:00"), format = "%Y-%m-%d %H:%M:%S")
                }, error = function(e) {
                  tryCatch({
                    as.POSIXct(paste(date_col, "00:00:00"), format = "%m/%d/%Y %H:%M:%S")
                  }, error = function(e) {
                    # If all else fails, try automatic parsing
                    as.POSIXct(date_col)
                  })
                })
              })
            })
          })
        })
      })
      
      if (!all(is.na(parsed_dt))) {
        return(parsed_dt)
      }
    }
    
    # If no date/time column found or parsing failed, return row numbers as fallback
    return(1:nrow(df))
  }
  
  observeEvent(input$process, {
    df <- raw_data()
    req(df)
    
    col_names <- colnames(df)
    
    sample_col_idx <- which(grepl("sample.*id|sample.*name|^sample$", col_names, ignore.case = TRUE))[1]
    protein_col_idx <- which(grepl("protein|conc.*ug|concentration", col_names, ignore.case = TRUE))[1]
    a280_col_idx <- which(grepl("280|a280|abs.*280", col_names, ignore.case = TRUE))[1]
    ratio_col_idx <- which(grepl("260.*280|ratio|260/280", col_names, ignore.case = TRUE))[1]
    
    if (is.na(sample_col_idx) || is.na(protein_col_idx)) {
      output$title_preview <- renderText("❓ Column Detection")
      output$table_preview <- renderDT({
        col_info <- data.frame(
          Column_Number = 1:length(col_names),
          Column_Name = col_names,
          Sample_Data = sapply(df, function(col) paste(head(col, 3), collapse = ", "))
        )
        datatable(col_info, options = list(dom = 't'), rownames = FALSE)
      })
      output$desc_preview <- renderUI({
        tags$div(
          p("Expected columns: Sample ID/Name, Protein Conc (ug/ul), A280, 260/280 Ratio"),
          p("Optional: Date/Time column for chronological ordering")
        )
      })
      return()
    }
    
    tv <- input$total_volume
    cf <- input$conc_factor
    rtc <- if (is.null(input$rtc_volume) || is.na(input$rtc_volume)) tv / 10 else input$rtc_volume
    
    df$sample_id <- df[[sample_col_idx]]
    df$protein <- as.numeric(df[[protein_col_idx]])
    df$a280 <- if (!is.na(a280_col_idx)) as.numeric(df[[a280_col_idx]]) else df$protein
    df$ratio <- if (!is.na(ratio_col_idx)) as.numeric(df[[ratio_col_idx]]) else rep(1.8, nrow(df))
    
    # Parse date/time for ordering
    df$datetime_order <- parse_datetime(df)
    
    # Order by date/time and preserve the earliest datetime for each sample group
    result <- df %>%
      filter(!is.na(sample_id), sample_id != "") %>%
      arrange(datetime_order) %>%  # Order by date/time first
      group_by(sample_id) %>%
      summarise(
        `Reading 1` = round(mean(protein, na.rm = TRUE), 3),
        `Reading 2` = round(mean(a280, na.rm = TRUE), 3),
        `A260/A280` = round(mean(ratio, na.rm = TRUE), 2),
        first_datetime = min(datetime_order, na.rm = TRUE),  # Keep earliest datetime for each group
        .groups = 'drop'
      ) %>%
      arrange(first_datetime) %>%  # Order by the earliest datetime for each sample group
      select(-first_datetime) %>%  # Remove the helper column
      mutate(
        `nanodrop conc (ug/ul)` = round((`Reading 1` + `Reading 2`) / 2, 3),
        `Total volume` = tv,
        `ul 10X RTC (1/4dil)` = rtc,
        `ul sample needed#` = round(cf * tv / `nanodrop conc (ug/ul)`, 2),
        `ul LB added` = round(tv - `ul 10X RTC (1/4dil)` - `ul sample needed#`, 2)
      ) %>%
      rename(Samples = sample_id) %>%
      select(
        Samples, `Reading 1`, `Reading 2`, `A260/A280`,
        `nanodrop conc (ug/ul)`, `ul sample needed#`, 
        `ul 10X RTC (1/4dil)`, `ul LB added`, `Total volume`
      )
    
    data_store$data <- result
    
    # title and description  
    date_string <- format(Sys.Date(), "%m%d%y")
    title <- paste0(input$sample_name, "_", date_string, "(", input$instrument, ")")
    title_text(title)
    desc_lines(unlist(strsplit(input$descriptions, "\n")))
    
    output$title_preview <- renderText(title_text())
    output$file_status <- renderText("✅ TSV processed successfully.")
    
    output$table_preview <- renderDT({
      datatable(
        data_store$data,
        options = list(
          dom = 't',
          paging = FALSE
        ),
        rownames = FALSE,
        editable = list(target = "cell", disable = list(columns = 0:7))
      )
    })
    
    output$desc_preview <- renderUI({
      tagList(
        h5("Descriptions:"),
        tags$ul(lapply(desc_lines(), function(line) tags$li(line)))
      )
    })
  })
  
  # Handle cell edits
  observeEvent(input$table_preview_cell_edit, {
    info <- input$table_preview_cell_edit
    i <- info$row
    j <- info$col + 1  # JS 0-based to R 1-based
    v <- as.numeric(info$value)
    
    isolate({
      if (!is.na(v) && colnames(data_store$data)[j] == "Total volume") {
        df <- data_store$data
        nd_conc <- df[i, "nanodrop conc (ug/ul)"]
        cf <- input$conc_factor
        
        # If rtc_volume input is NA or NULL, calculate per row as v/10, else use input rtc_volume
        rtc <- if (is.null(input$rtc_volume) || is.na(input$rtc_volume)) v / 10 else input$rtc_volume
        
        df[i, "Total volume"] <- v
        df[i, "ul 10X RTC (1/4dil)"] <- rtc
        df[i, "ul sample needed#"] <- round(cf * v / nd_conc, 2)
        df[i, "ul LB added"] <- round(v - rtc - df[i, "ul sample needed#"], 2)
        
        data_store$data <- df
      }
    })
  })
  
  # Create workbook for direct download (without appending)
  direct_wb <- reactive({
    req(data_store$data, title_text())
    Sample <- data_store$data
    
    # Create new workbook
    wb <- createWorkbook()
    addWorksheet(wb, "Sheet1")
    sheet <- "Sheet1"
    
    start_row <- 1
    header_row <- start_row + 1
    data_rows <- (header_row + 1):(header_row + nrow(Sample))
    
    # Styles
    bold_style <- createStyle(textDecoration = "bold")
    header_style <- createStyle(textDecoration = "bold", halign = "center", wrapText = TRUE, 
                                border = "TopBottomLeftRight", borderStyle = "thin")
    center_style <- createStyle(halign = "center", 
                                border = "TopBottomLeftRight", borderStyle = "thin")
    first_col_style <- createStyle(textDecoration = "bold", 
                                   border = "TopBottomLeftRight", borderStyle = "thin")
    data_first_col_style <- createStyle(border = "TopBottomLeftRight", borderStyle = "thin")
    
    
    # Write title
    writeData(wb, sheet, title_text(), startCol = 1, startRow = start_row, colNames = FALSE)
    addStyle(wb, sheet, bold_style, rows = start_row, cols = 1, gridExpand = TRUE)
    
    # Write data
    writeData(wb, sheet, Sample, startCol = 1, startRow = header_row, colNames = TRUE)
    
    #add full borders
    addStyle(wb, sheet, first_col_style, rows = header_row, cols = 1, gridExpand = TRUE)
    addStyle(wb, sheet, header_style, rows = header_row, cols = 2:ncol(Sample), gridExpand = TRUE)
    addStyle(wb, sheet, data_first_col_style, rows = data_rows, cols = 1, gridExpand = TRUE)
    addStyle(wb, sheet, center_style, rows = data_rows, cols = 2:ncol(Sample), gridExpand = TRUE)
    
    # set width for sample column
    max_length <- max(nchar(as.character(c(colnames(Sample)[1], Sample[[1]]))))
    col_width <- max(10, max_length * 1.2)
    setColWidths(wb, sheet, cols = 1, widths = col_width)
    
    # Write descriptions
    descriptions <- unlist(strsplit(input$descriptions, "\n"))
    if (length(descriptions) > 0) {
      desc_df <- data.frame(V1 = descriptions, stringsAsFactors = FALSE)
      desc_start_row <- header_row + nrow(Sample) + 1
      writeData(wb, sheet, desc_df, startCol = 1, startRow = desc_start_row, colNames = FALSE)
    }
    
    # Set page setup: Letter size and Landscape orientation
    pageSetup(wb, sheet, orientation = "landscape", paperSize = 1)
    
    wb
  })
  
  # Download handler for direct Excel download
  output$savexlsx <- downloadHandler(
    filename = function() {
      # Generate filename based on sample name and date
      date_string <- format(Sys.Date(), "%m%d%y")
      sample_name <- if(input$sample_name != "") input$sample_name else "nanodrop_results"
      paste0(sample_name, "_", date_string, ".xlsx")
    },
    content = function(file) {
      wb <- direct_wb()
      saveWorkbook(wb, file, overwrite = TRUE)
    }
  )
  
  # Reactive to create updated workbook (with appending)
  updated_wb <- reactive({
    req(data_store$data, title_text(), input$savefile)
    Sample <- data_store$data
    wb <- loadWorkbook(input$savefile$datapath)
    sheet <- "Sheet1"
    
    existing_data <- tryCatch(
      read.xlsx(input$savefile$datapath, sheet = sheet, colNames = FALSE, skipEmptyRows = FALSE),
      error = function(e) NULL
    )
    start_row <- if (!is.null(existing_data)) nrow(existing_data) + 2 else 1
    header_row <- start_row + 1
    data_rows <- (header_row + 1):(header_row + nrow(Sample))
    
    bold_style <- createStyle(textDecoration = "bold")
    header_style <- createStyle(textDecoration = "bold", halign = "center", wrapText = TRUE)
    center_style <- createStyle(halign = "center")
    
    writeData(wb, sheet, title_text(), startCol = 1, startRow = start_row, colNames = FALSE)
    addStyle(wb, sheet, bold_style, rows = start_row, cols = 1, gridExpand = TRUE)
    
    writeData(wb, sheet, Sample, startCol = 1, startRow = header_row, colNames = TRUE)
    addStyle(wb, sheet, bold_style, rows = header_row, cols = 1:ncol(Sample), gridExpand = TRUE)
    addStyle(wb, sheet, header_style, rows = header_row, cols = 2:ncol(Sample), gridExpand = TRUE)
    addStyle(wb, sheet, center_style, rows = data_rows, cols = 2:ncol(Sample), gridExpand = TRUE)
    
    descriptions <- unlist(strsplit(input$descriptions, "\n"))
    if (length(descriptions) > 0) {
      desc_df <- data.frame(V1 = descriptions, stringsAsFactors = FALSE)
      desc_start_row <- header_row + nrow(Sample) + 1
      writeData(wb, sheet, desc_df, startCol = 1, startRow = desc_start_row, colNames = FALSE)
    }
    
    wb
  })
  
  output$downloadExcel <- downloadHandler(
    filename = function() {
      paste0(tools::file_path_sans_ext(input$savefile$name), "_updated.xlsx")
    },
    content = function(file) {
      wb <- updated_wb()
      saveWorkbook(wb, file, overwrite = TRUE)
    }
  )
  
  observeEvent(input$save, {
    req(updated_wb())
    output$save_status <- renderText("✅ Excel updated! Please use the 'Download Appended Excel' button to save the file locally.")
  })
  
}

shinyApp(ui = ui, server = server)