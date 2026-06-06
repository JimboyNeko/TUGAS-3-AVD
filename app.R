library(shiny)
library(ggplot2)
library(plotly)
library(DT)
library(dplyr)
library(readxl)

df <- read_excel("weather.xlsx", sheet = "weather")
df$Index <- seq_len(nrow(df))

numeric_vars <- names(df)[sapply(df, is.numeric)]
numeric_vars <- setdiff(numeric_vars, "Index")  # keluarkan Index dari pilihan
categoric_vars <- names(df)[sapply(df, function(x) is.character(x) | is.factor(x))]


ui <- fluidPage(
  titlePanel(
    div(
      h2("TUGAS TUTORIAL 3 (visualisasi data)", style = "color:#2c3e50; margin-bottom:4px;"),
      p("Dataset: weather.xlsx",
        style = "color:#7f8c8d; font-size:14px; margin-top:0;")
    )
  ),
  
  # Layout utama
  sidebarLayout(
    
    # ---- PANEL KIRI ----
    sidebarPanel(
      width = 3,
      
      h4("⚙️ Pengaturan Visualisasi", style = "color:#2980b9;"),
      hr(),
      
      # Input 1: Pilih Jenis Plot
      radioButtons(
        inputId  = "plot_type",
        label    = "1️⃣  Pilih Jenis Tampilan:",
        choices  = c(
          "Scatter Plot" = "scatter",
          "Line Plot"    = "line",
          "Bar Plot"     = "bar",
          "Tabel Data"   = "table"
        ),
        selected = "scatter"
      ),
      
      hr(),
      
      # Input 2: Pilih Variabel Y (Numerik)
      selectInput(
        inputId  = "var_y",
        label    = "2️⃣  Pilih Variabel (Sumbu Y / Nilai):",
        choices  = numeric_vars,
        selected = "MaxTemp"
      ),
      
      # Input 3: Pilih Variabel X 
      conditionalPanel(
        condition = "input.plot_type == 'scatter' || input.plot_type == 'line'",
        selectInput(
          inputId  = "var_x",
          label    = "3️⃣  Pilih Variabel Sumbu X:",
          choices  = numeric_vars,
          selected = "MinTemp"
        )
      ),
      
      # Input 4: Pilih Variabel Kategorik untuk Bar Plot
      conditionalPanel(
        condition = "input.plot_type == 'bar'",
        selectInput(
          inputId  = "var_cat",
          label    = "3️⃣  Pilih Variabel Kategorik (Sumbu X):",
          choices  = categoric_vars,
          selected = "RainToday"
        )
      ),
      
      hr(),
      
      # Input 5: Warna titik/garis
      conditionalPanel(
        condition = "input.plot_type != 'table'",
        selectInput(
          inputId  = "plot_color",
          label    = "🎨 Warna Plot:",
          choices  = c("Biru (#2980b9)"  = "#2980b9",
                       "Merah (#e74c3c)"  = "#e74c3c",
                       "Hijau (#27ae60)"  = "#27ae60",
                       "Oranye (#e67e22)" = "#e67e22",
                       "Ungu (#8e44ad)"   = "#8e44ad"),
          selected = "#2980b9"
        )
      ),
      
      # Input 6: Jumlah baris tabel (kondisional)
      conditionalPanel(
        condition = "input.plot_type == 'table'",
        sliderInput(
          inputId = "n_rows",
          label   = "Tampilkan N Baris Pertama:",
          min     = 10, max = 366, value = 50, step = 10
        )
      ),
      
      hr(),
      
      # Info dataset
      wellPanel(
        h5("📌 Info Dataset"),
        p("Nama: Weather Dataset"),
        p("Baris: 366 | Kolom: 22"),
        p("Variabel Numerik: 19"),
        p("Variabel Kategorik: 3"),
        style = "background-color:#ecf0f1; font-size:12px; padding:10px;"
      )
    ),
    
    # ---- PANEL KANAN (Output) ----
    mainPanel(
      width = 9,
      
      # Tab panel untuk output
      tabsetPanel(
        id = "main_tabs",
        
        # Visualisasi Utama
        tabPanel(
          "📈 Visualisasi",
          br(),
          # Judul dinamis
          uiOutput("plot_title"),
          br(),
          # Output: plot atau tabel
          uiOutput("main_output"),
          br(),
          # Ringkasan statistik
          conditionalPanel(
            condition = "input.plot_type != 'table'",
            hr(),
            h5("📊 Statistik Deskriptif Variabel Terpilih"),
            verbatimTextOutput("summary_stats")
          )
        ),
        
        # Tentang Data
        tabPanel(
          "ℹ️ Tentang Dataset",
          br(),
          h4("Deskripsi Variabel Dataset Cuaca"),
          DT::dataTableOutput("var_description")
        )
      )
    )
  )
)


server <- function(input, output, session) {
  
  output$plot_title <- renderUI({
    req(input$plot_type, input$var_y)
    judul <- switch(input$plot_type,
                    scatter = paste("Scatter Plot:", input$var_x, "vs", input$var_y),
                    line    = paste("Line Plot:", input$var_y, "berdasarkan", input$var_x),
                    bar     = paste("Bar Plot: Rata-rata", input$var_y, "per", input$var_cat),
                    table   = paste("Tabel Data (", input$n_rows, "baris pertama )")
    )
    h4(judul, style = "color:#2c3e50; border-left: 4px solid #2980b9; padding-left:10px;")
  })
  
  output$main_output <- renderUI({
    if (input$plot_type == "table") {
      DT::dataTableOutput("data_table")
    } else {
      plotlyOutput("interactive_plot", height = "500px")
    }
  })
  
  # ---- SCATTER PLOT ----
  scatter_plot <- reactive({
    req(input$var_x, input$var_y)
    p <- ggplot(df, aes_string(x = input$var_x, y = input$var_y)) +
      geom_point(color = input$plot_color, alpha = 0.6, size = 2) +
      geom_smooth(method = "lm", color = "#e74c3c", se = TRUE, linetype = "dashed") +
      labs(
        x     = input$var_x,
        y     = input$var_y,
        title = paste("Scatter Plot:", input$var_x, "vs", input$var_y),
        caption = "Garis merah = regresi linear"
      ) +
      theme_minimal(base_size = 13) +
      theme(plot.title = element_text(face = "bold", color = "#2c3e50"))
    ggplotly(p, tooltip = c("x", "y")) %>%
      layout(hovermode = "closest")
  })
  
  # ---- LINE PLOT ----
  line_plot <- reactive({
    req(input$var_x, input$var_y)
    df_sorted <- df[order(df[[input$var_x]]), ]
    df_sorted$row_id <- seq_len(nrow(df_sorted))
    
    p <- ggplot(df_sorted, aes_string(x = input$var_x, y = input$var_y)) +
      geom_line(color = input$plot_color, size = 0.8, alpha = 0.8) +
      geom_point(color = input$plot_color, size = 1.2, alpha = 0.5) +
      labs(
        x     = input$var_x,
        y     = input$var_y,
        title = paste("Line Plot:", input$var_y, "vs", input$var_x)
      ) +
      theme_minimal(base_size = 13) +
      theme(plot.title = element_text(face = "bold", color = "#2c3e50"))
    ggplotly(p, tooltip = c("x", "y")) %>%
      layout(hovermode = "x unified")
  })
  
  # ---- BAR PLOT ----
  bar_plot <- reactive({
    req(input$var_cat, input$var_y)
    df_bar <- df %>%
      group_by(.data[[input$var_cat]]) %>%
      summarise(
        mean_val = mean(.data[[input$var_y]], na.rm = TRUE),
        sd_val   = sd(.data[[input$var_y]], na.rm = TRUE),
        n        = n(),
        .groups  = "drop"
      ) %>%
      mutate(se = sd_val / sqrt(n))
    
    colnames(df_bar)[1] <- "kategori"
    
    p <- ggplot(df_bar, aes(x = kategori, y = mean_val,
                            fill = kategori,
                            text = paste0(input$var_cat, ": ", kategori,
                                          "<br>Rata-rata ", input$var_y, ": ",
                                          round(mean_val, 2),
                                          "<br>N: ", n))) +
      geom_bar(stat = "identity", alpha = 0.85, color = "white") +
      geom_errorbar(aes(ymin = mean_val - se, ymax = mean_val + se),
                    width = 0.2, color = "#2c3e50") +
      scale_fill_manual(values = c("#2980b9","#e74c3c","#27ae60",
                                   "#e67e22","#8e44ad","#16a085")) +
      labs(
        x     = input$var_cat,
        y     = paste("Rata-rata", input$var_y),
        title = paste("Bar Plot: Rata-rata", input$var_y, "per", input$var_cat),
        caption = "Error bar = ±1 SE"
      ) +
      theme_minimal(base_size = 13) +
      theme(
        plot.title  = element_text(face = "bold", color = "#2c3e50"),
        legend.position = "none"
      )
    ggplotly(p, tooltip = "text") %>%
      layout(hovermode = "closest")
  })
  
  # ---- Render Plot Interaktif ----
  output$interactive_plot <- renderPlotly({
    switch(input$plot_type,
           scatter = scatter_plot(),
           line    = line_plot(),
           bar     = bar_plot()
    )
  })
  
  # ---- Tabel Data ----
  output$data_table <- DT::renderDataTable({
    n <- min(input$n_rows, nrow(df))
    DT::datatable(
      df[1:n, setdiff(names(df), "Index")],
      options = list(
        pageLength  = 15,
        scrollX     = TRUE,
        dom         = "Bfrtip",
        buttons     = c("copy", "csv", "excel"),
        autoWidth   = TRUE
      ),
      extensions = "Buttons",
      filter      = "top",
      rownames    = FALSE,
      class       = "cell-border stripe hover"
    ) %>%
      formatRound(columns = numeric_vars, digits = 2)
  })
  
  # ---- Statistik Deskriptif ----
  output$summary_stats <- renderPrint({
    req(input$var_y)
    cat("Variabel:", input$var_y, "\n")
    cat("----------------------------\n")
    x <- df[[input$var_y]]
    cat(sprintf("  N          : %d\n",   sum(!is.na(x))))
    cat(sprintf("  Mean       : %.3f\n", mean(x, na.rm = TRUE)))
    cat(sprintf("  Median     : %.3f\n", median(x, na.rm = TRUE)))
    cat(sprintf("  Std Dev    : %.3f\n", sd(x, na.rm = TRUE)))
    cat(sprintf("  Min        : %.3f\n", min(x, na.rm = TRUE)))
    cat(sprintf("  Max        : %.3f\n", max(x, na.rm = TRUE)))
    cat(sprintf("  Q1 (25%%)   : %.3f\n", quantile(x, 0.25, na.rm = TRUE)))
    cat(sprintf("  Q3 (75%%)   : %.3f\n", quantile(x, 0.75, na.rm = TRUE)))
  })
  
  # ---- Tabel Deskripsi Variabel ----
  output$var_description <- DT::renderDataTable({
    deskripsi <- data.frame(
      Variabel = c("MinTemp","MaxTemp","Rainfall","Evaporation","Sunshine",
                   "WindGustDir","WindGustSpeed","WindDir9am","WindDir3pm",
                   "WindSpeed9am","WindSpeed3pm","Humidity9am","Humidity3pm",
                   "Pressure9am","Pressure3pm","Cloud9am","Cloud3pm",
                   "Temp9am","Temp3pm","RainToday","RISK_MM","RainTomorrow"),
      Tipe     = c("Numerik","Numerik","Numerik","Numerik","Numerik",
                   "Kategorik","Numerik","Kategorik","Kategorik",
                   "Numerik","Numerik","Numerik","Numerik",
                   "Numerik","Numerik","Numerik","Numerik",
                   "Numerik","Numerik","Kategorik","Numerik","Kategorik"),
      Deskripsi = c(
        "Suhu minimum hari ini (°C)",
        "Suhu maksimum hari ini (°C)",
        "Curah hujan hari ini (mm)",
        "Evaporasi (mm)",
        "Durasi sinar matahari (jam)",
        "Arah angin terkencang",
        "Kecepatan angin terkencang (km/h)",
        "Arah angin pukul 09.00",
        "Arah angin pukul 15.00",
        "Kecepatan angin pukul 09.00 (km/h)",
        "Kecepatan angin pukul 15.00 (km/h)",
        "Kelembaban pukul 09.00 (%)",
        "Kelembaban pukul 15.00 (%)",
        "Tekanan udara pukul 09.00 (hPa)",
        "Tekanan udara pukul 15.00 (hPa)",
        "Tutupan awan pukul 09.00 (oktas)",
        "Tutupan awan pukul 15.00 (oktas)",
        "Suhu pukul 09.00 (°C)",
        "Suhu pukul 15.00 (°C)",
        "Apakah hujan hari ini? (Yes/No)",
        "Jumlah curah hujan berikutnya (mm)",
        "Apakah hujan besok? (Yes/No)"
      )
    )
    DT::datatable(deskripsi, options = list(pageLength = 25, dom = "t"),
                  rownames = FALSE, class = "cell-border stripe")
  })
}

shinyApp(ui = ui, server = server)