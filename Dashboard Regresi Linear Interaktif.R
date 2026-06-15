# =========================================================
# APLIKASI REGRESI LINEAR (SEDERHANA, BERGANDA, DAN DUMMY)
# =========================================================

options(warn = -1)

# =========================
# LIBRARY
# =========================
library(shiny)
library(shinydashboard)
library(ggplot2)
library(DT)
library(readxl)
library(writexl)
library(lmtest)
library(car)
library(shinycssloaders)

# =========================================================
# USER INTERFACE
# =========================================================
ui <- dashboardPage(
  skin = "blue",
  
  dashboardHeader(
    titleWidth = 320,
    title = "Dashboard Regresi Linear"
  ),
  
  dashboardSidebar(
    width = 330,
    
    sidebarMenu(
      menuItem("Home", tabName = "tab_home", icon = icon("home")),
      menuItem("Deskripsi & Explorasi Data", tabName = "tab_desc", icon = icon("table")),
      menuItem("Estimasi Parameter Model", tabName = "tab_est", icon = icon("calculator")),
      menuItem("Pengujian Hipotesis", tabName = "tab_test", icon = icon("flask")),
      menuItem("Pengujian Asumsi", tabName = "tab_assump", icon = icon("check-circle"))
    ),
    
    tags$hr(),
    
    radioButtons(
      "data_source",
      "Sumber Data:",
      choices = c("Data Contoh" = "sample",
                  "Upload Data Sendiri" = "upload"),
      selected = "sample"
    ),
    
    conditionalPanel(
      condition = "input.data_source == 'sample'",
      selectInput(
        "sample_data",
        "Pilih Data Contoh:",
        choices = c("mtcars" = "mtcars")
      ),
      helpText("Data mtcars sudah disiapkan agar bisa dipakai untuk regresi sederhana, berganda, dan dummy.")
    ),
    
    conditionalPanel(
      condition = "input.data_source == 'upload'",
      fileInput(
        "file1",
        "Upload File Data",
        accept = c(".csv", ".xlsx")
      ),
      helpText("Format file: CSV atau Excel (.xlsx). Pastikan baris pertama adalah nama variabel.")
    ),
    
    tags$hr(),
    
    selectInput(
      "model_type",
      "Pilih Jenis Model:",
      choices = c("Regresi Sederhana" = "simple",
                  "Regresi Berganda" = "multiple",
                  "Regresi Dummy" = "dummy"),
      selected = "simple"
    ),
    
    uiOutput("y_ui"),
    uiOutput("x_ui"),
    
    conditionalPanel(
      condition = "input.model_type == 'dummy'",
      uiOutput("dummy_var_ui"),
      uiOutput("dummy_ref_ui")
    ),
    
    checkboxInput("intercept", "Gunakan Intersep", value = TRUE),
    
    numericInput(
      "alpha",
      "Level Signifikansi (alpha):",
      value = 0.05,
      min = 0.001,
      max = 0.999,
      step = 0.001
    ),
    helpText("Gunakan titik desimal, misalnya 0.05"),
    
    br(),
    downloadButton("downloadResult", "Download Hasil Analisis")
  ),
  
  dashboardBody(
    tags$head(
      tags$style(HTML("
        .small-box h3 {
          font-size: 24px !important;
        }
        .content-wrapper, .right-side {
          background-color: #f5f7fa;
        }
      "))
    ),
    
    tabItems(
      
      # =====================================================
      # HOME
      # =====================================================
      tabItem(
        tabName = "tab_home",
        
        fluidRow(
          box(
            width = 12,
            status = "primary",
            solidHeader = FALSE,
            br(),
            h1("Dashboard Regresi Linear",
               align = "center",
               style = "font-size: 36px; font-weight: 700;"),
            h3("Aplikasi Komputasi Statistika untuk Regresi Sederhana, Berganda, dan Dummy",
               align = "center",
               style = "font-size: 18px; color: #666;"),
            br()
          )
        ),
        
        fluidRow(
          box(
            title = "Informasi Aplikasi",
            status = "info",
            solidHeader = TRUE,
            width = 6,
            p("Nama Aplikasi : Dashboard Regresi Linear", style = "font-size: 16px;"),
            p("Penyusun :", style = "font-size: 16px; font-weight: bold;"),
            tags$ul(
              tags$li("Najwa Rizky Anggita         (24050123120013)"),
            ),
            p("Program Studi : Statistika", style = "font-size: 16px;"),
            p("Mata Kuliah : Komputasi Statistika Lanjut", style = "font-size: 16px;"),
            p("Tahun : 2026", style = "font-size: 16px;")
          ),
          
          box(
            title = "Manfaat Aplikasi",
            status = "success",
            solidHeader = TRUE,
            width = 6,
            tags$ul(
              tags$li("Melakukan analisis regresi linear sederhana, berganda, dan dummy."),
              tags$li("Menampilkan eksplorasi data secara interaktif."),
              tags$li("Menghitung estimasi parameter model regresi."),
              tags$li("Melakukan pengujian hipotesis parameter dan pengujian serentak."),
              tags$li("Mengevaluasi asumsi klasik model regresi."),
              tags$li("Memberikan fleksibilitas level signifikansi (alpha) sesuai kebutuhan analisis.")
            )
          )
        ),
        
        fluidRow(
          box(
            title = "Panduan Singkat",
            status = "warning",
            solidHeader = TRUE,
            width = 12,
            p("1. Pilih sumber data pada sidebar."),
            p("2. Tentukan jenis model regresi yang akan digunakan."),
            p("3. Pilih variabel respon (Y) dan variabel prediktor (X)."),
            p("4. Isi level signifikansi (alpha), misalnya 0.05 atau 0.10."),
            p("5. Untuk regresi dummy, pilih variabel numerik pada X dan pilih variabel dummy secara terpisah."),
            p("6. Lihat hasil pada menu Estimasi, Pengujian Hipotesis, dan Pengujian Asumsi.")
          )
        )
      ),
      
      # =====================================================
      # DESKRIPSI & EXPLORASI DATA
      # =====================================================
      tabItem(
        tabName = "tab_desc",
        
        fluidRow(
          valueBoxOutput("nobs_box", width = 4),
          valueBoxOutput("nvar_box", width = 4),
          valueBoxOutput("miss_box", width = 4)
        ),
        
        fluidRow(
          box(
            title = "Preview Data",
            status = "primary",
            solidHeader = TRUE,
            width = 12,
            withSpinner(DTOutput("data_table"))
          )
        ),
        
        fluidRow(
          box(
            title = "Ringkasan Data",
            status = "info",
            solidHeader = TRUE,
            width = 6,
            verbatimTextOutput("summary_data")
          ),
          box(
            title = "Tipe Variabel",
            status = "info",
            solidHeader = TRUE,
            width = 6,
            tableOutput("var_type_table")
          )
        ),
        
        fluidRow(
          box(
            title = "Visualisasi Explorasi Data",
            status = "success",
            solidHeader = TRUE,
            width = 12,
            withSpinner(plotOutput("explore_plot", height = 420))
          )
        ),
        
        fluidRow(
          box(
            title = "Matriks Korelasi Variabel Numerik",
            status = "warning",
            solidHeader = TRUE,
            width = 12,
            tableOutput("corr_table")
          )
        )
      ),
      
      # =====================================================
      # ESTIMASI PARAMETER MODEL
      # =====================================================
      tabItem(
        tabName = "tab_est",
        
        fluidRow(
          valueBoxOutput("r2_box", width = 4),
          valueBoxOutput("adjr2_box", width = 4),
          valueBoxOutput("rmse_box", width = 4)
        ),
        
        fluidRow(
          box(
            title = "Formula Model",
            status = "primary",
            solidHeader = TRUE,
            width = 12,
            verbatimTextOutput("formula_text")
          )
        ),
        
        fluidRow(
          box(
            title = "Ringkasan Estimasi Model",
            status = "info",
            solidHeader = TRUE,
            width = 12,
            verbatimTextOutput("model_summary")
          )
        ),
        
        fluidRow(
          box(
            title = "Tabel Koefisien Regresi",
            status = "success",
            solidHeader = TRUE,
            width = 12,
            tableOutput("coef_table")
          )
        ),
        
        fluidRow(
          box(
            title = "Plot Nilai Aktual vs Prediksi",
            status = "warning",
            solidHeader = TRUE,
            width = 12,
            withSpinner(plotOutput("fit_plot", height = 420))
          )
        )
      ),
      
      # =====================================================
      # PENGUJIAN HIPOTESIS
      # =====================================================
      tabItem(
        tabName = "tab_test",
        
        fluidRow(
          box(
            title = "Informasi Alpha",
            status = "warning",
            solidHeader = TRUE,
            width = 12,
            verbatimTextOutput("alpha_text")
          )
        ),
        
        fluidRow(
          box(
            title = "Pengujian Parsial (Uji t)",
            status = "primary",
            solidHeader = TRUE,
            width = 12,
            tableOutput("ttest_table")
          )
        ),
        
        fluidRow(
          box(
            title = "Pengujian Simultan (Uji F / ANOVA)",
            status = "info",
            solidHeader = TRUE,
            width = 12,
            tableOutput("anova_table")
          )
        ),
        
        fluidRow(
          box(
            title = "Interpretasi Singkat",
            status = "success",
            solidHeader = TRUE,
            width = 12,
            verbatimTextOutput("interpret_test")
          )
        )
      ),
      
      # =====================================================
      # PENGUJIAN ASUMSI
      # =====================================================
      tabItem(
        tabName = "tab_assump",
        
        fluidRow(
          valueBoxOutput("norm_box", width = 3),
          valueBoxOutput("bp_box", width = 3),
          valueBoxOutput("dw_box", width = 3),
          valueBoxOutput("vif_box", width = 3)
        ),
        
        fluidRow(
          valueBoxOutput("reset_box", width = 3)
        ),
        
        fluidRow(
          box(
            title = "Hasil Uji Asumsi",
            status = "primary",
            solidHeader = TRUE,
            width = 12,
            tableOutput("assumption_table")
          )
        ),
        
        fluidRow(
          box(
            title = "Diagnostik Residual",
            status = "warning",
            solidHeader = TRUE,
            width = 12,
            withSpinner(plotOutput("diag_plot", height = 600))
          )
        )
      )
    )
  )
)

# =========================================================
# SERVER
# =========================================================
server <- function(input, output, session) {
  
  # -----------------------------
  # VALIDASI ALPHA
  # -----------------------------
  alpha_used <- reactive({
    validate(
      need(!is.null(input$alpha), "Alpha harus diisi."),
      need(is.numeric(input$alpha), "Alpha harus numerik."),
      need(input$alpha > 0 && input$alpha < 1, "Alpha harus di antara 0 dan 1.")
    )
    input$alpha
  })
  
  # -----------------------------
  # HELPER FUNCTION UNTUK REGRESI DUMMY
  # -----------------------------
  is_binary_numeric <- function(x) {
    is.numeric(x) && length(unique(na.omit(x))) == 2
  }
  
  is_dummy_candidate <- function(x) {
    nlev <- length(unique(na.omit(x)))
    
    if (nlev < 2) return(FALSE)
    
    if (is_binary_numeric(x)) return(TRUE)
    
    if (is.factor(x) || is.character(x) || is.logical(x)) {
      return(nlev <= 10)
    }
    
    FALSE
  }
  
  # -----------------------------
  # DATA RAW
  # -----------------------------
  data_raw <- reactive({
    
    if (input$data_source == "sample") {
      df <- mtcars
      df$am   <- factor(df$am, levels = c(0, 1), labels = c("Automatic", "Manual"))
      df$vs   <- factor(df$vs, levels = c(0, 1), labels = c("V-Shaped", "Straight"))
      df$cyl  <- factor(df$cyl)
      df$gear <- factor(df$gear)
      df$carb <- factor(df$carb)
      return(df)
    }
    
    req(input$file1)
    
    ext <- tools::file_ext(input$file1$name)
    
    if (ext == "csv") {
      df <- read.csv(input$file1$datapath, stringsAsFactors = FALSE)
    } else if (ext == "xlsx") {
      df <- read_xlsx(input$file1$datapath)
      df <- as.data.frame(df)
    } else {
      validate("Format file harus CSV atau XLSX.")
    }
    
    for (i in seq_along(df)) {
      if (is.character(df[[i]]) || is.logical(df[[i]])) {
        df[[i]] <- as.factor(df[[i]])
      }
    }
    
    df
  })
  
  # -----------------------------
  # UPDATE INPUT VARIABEL Y
  # -----------------------------
  observe({
    df <- data_raw()
    nm <- names(df)
    
    output$y_ui <- renderUI({
      selectInput("y_var", "Pilih Variabel Respon (Y):", choices = nm)
    })
  })
  
  # -----------------------------
  # UPDATE INPUT VARIABEL X
  # -----------------------------
  observe({
    req(data_raw(), input$y_var)
    df <- data_raw()
    nm <- setdiff(names(df), input$y_var)
    
    output$x_ui <- renderUI({
      
      if (input$model_type == "simple") {
        num_vars <- nm[sapply(df[nm], is.numeric)]
        selectInput(
          "x_vars",
          "Pilih Variabel Prediktor (X):",
          choices = num_vars,
          multiple = FALSE
        )
        
      } else if (input$model_type == "multiple") {
        selectizeInput(
          "x_vars",
          "Pilih Variabel Prediktor (X):",
          choices = nm,
          multiple = TRUE
        )
        
      } else if (input$model_type == "dummy") {
        num_vars <- nm[sapply(df[nm], function(x) is.numeric(x) && !is_binary_numeric(x))]
        selectizeInput(
          "x_vars",
          "Pilih Variabel Prediktor Numerik (X):",
          choices = num_vars,
          multiple = TRUE
        )
      }
    })
  })
  
  # -----------------------------
  # UPDATE PILIHAN VARIABEL DUMMY
  # -----------------------------
  observe({
    req(data_raw(), input$y_var)
    df <- data_raw()
    
    nm <- setdiff(names(df), c(input$y_var, input$x_vars))
    kandidat_dummy <- nm[sapply(df[nm], is_dummy_candidate)]
    
    output$dummy_var_ui <- renderUI({
      if (input$model_type != "dummy") return(NULL)
      
      if (length(kandidat_dummy) == 0) {
        return(helpText("Tidak ada variabel dummy/kategorik yang memenuhi syarat."))
      }
      
      selectInput(
        "dummy_var",
        "Pilih Variabel Dummy:",
        choices = kandidat_dummy
      )
    })
  })
  
  # -----------------------------
  # UPDATE KATEGORI REFERENSI DUMMY
  # -----------------------------
  observe({
    req(data_raw(), input$dummy_var)
    df <- data_raw()
    
    output$dummy_ref_ui <- renderUI({
      x <- df[[input$dummy_var]]
      
      if (is_binary_numeric(x)) {
        lv <- as.character(sort(unique(na.omit(x))))
      } else {
        lv <- levels(as.factor(x))
      }
      
      selectInput(
        "dummy_ref",
        "Pilih Kategori Referensi:",
        choices = lv
      )
    })
  })
  
  # -----------------------------
  # DATA ANALISIS
  # -----------------------------
  analysis_data <- reactive({
    req(data_raw(), input$y_var)
    
    df <- data_raw()
    
    validate(
      need(is.numeric(df[[input$y_var]]), "Variabel respon (Y) harus numerik.")
    )
    
    if (input$model_type == "simple") {
      validate(
        need(length(input$x_vars) == 1, "Regresi sederhana harus menggunakan satu prediktor."),
        need(is.numeric(df[[input$x_vars]]), "Pada regresi sederhana, prediktor harus numerik.")
      )
    }
    
    if (input$model_type == "multiple") {
      validate(
        need(length(input$x_vars) >= 2, "Regresi berganda minimal menggunakan dua prediktor.")
      )
    }
    
    if (input$model_type == "dummy") {
      validate(
        need(!is.null(input$dummy_var) && input$dummy_var != "", "Pilih satu variabel dummy.")
      )
    }
    
    if (input$model_type == "dummy") {
      vars_use <- unique(c(input$y_var, input$x_vars, input$dummy_var))
    } else {
      vars_use <- unique(c(input$y_var, input$x_vars))
    }
    
    validate(
      need(length(vars_use) >= 2, "Pilih variabel model terlebih dahulu.")
    )
    
    dat <- df[, vars_use, drop = FALSE]
    
    for (i in seq_along(dat)) {
      if (is.character(dat[[i]]) || is.logical(dat[[i]])) {
        dat[[i]] <- as.factor(dat[[i]])
      }
    }
    
    if (input$model_type == "dummy" &&
        !is.null(input$dummy_var) &&
        !is.null(input$dummy_ref) &&
        input$dummy_var %in% names(dat)) {
      
      if (is_binary_numeric(dat[[input$dummy_var]])) {
        lv_num <- sort(unique(na.omit(dat[[input$dummy_var]])))
        dat[[input$dummy_var]] <- factor(dat[[input$dummy_var]], levels = lv_num)
      } else {
        dat[[input$dummy_var]] <- as.factor(dat[[input$dummy_var]])
      }
      
      dat[[input$dummy_var]] <- relevel(dat[[input$dummy_var]], ref = input$dummy_ref)
    }
    
    dat <- na.omit(dat)
    
    validate(
      need(nrow(dat) > 2, "Jumlah observasi setelah menghapus missing value terlalu sedikit.")
    )
    
    dat
  })
  
  # -----------------------------
  # FORMULA MODEL
  # -----------------------------
  model_formula <- reactive({
    req(input$y_var)
    
    if (input$model_type == "dummy") {
      predictors <- unique(c(input$x_vars, input$dummy_var))
    } else {
      predictors <- input$x_vars
    }
    
    validate(
      need(length(predictors) >= 1, "Pilih minimal satu variabel prediktor.")
    )
    
    y_name <- paste0("`", input$y_var, "`")
    x_name <- paste0("`", predictors, "`")
    rhs <- paste(x_name, collapse = " + ")
    
    if (input$intercept) {
      as.formula(paste(y_name, "~", rhs))
    } else {
      as.formula(paste(y_name, "~ 0 +", rhs))
    }
  })
  
  # -----------------------------
  # FIT MODEL
  # -----------------------------
  fit_model <- reactive({
    req(analysis_data(), model_formula())
    lm(model_formula(), data = analysis_data())
  })
  
  # -----------------------------
  # NILAI TAMBAHAN
  # -----------------------------
  model_info <- reactive({
    fit <- fit_model()
    sm <- summary(fit)
    
    rmse <- sqrt(mean(residuals(fit)^2))
    
    list(
      summary = sm,
      r2 = sm$r.squared,
      adjr2 = sm$adj.r.squared,
      rmse = rmse
    )
  })
  
  # =====================================================
  # OUTPUT DESKRIPSI DATA
  # =====================================================
  output$nobs_box <- renderValueBox({
    df <- data_raw()
    valueBox(
      value = nrow(df),
      subtitle = "Jumlah Observasi",
      icon = icon("database"),
      color = "aqua"
    )
  })
  
  output$nvar_box <- renderValueBox({
    df <- data_raw()
    valueBox(
      value = ncol(df),
      subtitle = "Jumlah Variabel",
      icon = icon("columns"),
      color = "green"
    )
  })
  
  output$miss_box <- renderValueBox({
    df <- data_raw()
    valueBox(
      value = sum(is.na(df)),
      subtitle = "Total Missing Value",
      icon = icon("exclamation-triangle"),
      color = "yellow"
    )
  })
  
  output$data_table <- renderDT({
    datatable(data_raw(),
              options = list(scrollX = TRUE, pageLength = 10))
  })
  
  output$summary_data <- renderPrint({
    summary(data_raw())
  })
  
  output$var_type_table <- renderTable({
    df <- data_raw()
    data.frame(
      Variabel = names(df),
      Tipe = sapply(df, function(x) class(x)[1]),
      row.names = NULL
    )
  })
  
  output$explore_plot <- renderPlot({
    req(analysis_data(), input$y_var)
    
    dat <- analysis_data()
    y <- input$y_var
    
    x <- NULL
    if (length(input$x_vars) >= 1) {
      x <- input$x_vars[1]
    } else if (input$model_type == "dummy" && !is.null(input$dummy_var)) {
      x <- input$dummy_var
    }
    
    validate(
      need(!is.null(x), "Belum ada variabel yang dapat divisualisasikan.")
    )
    
    if (is.numeric(dat[[x]])) {
      ggplot(dat, aes_string(x = x, y = y)) +
        geom_point(size = 3, alpha = 0.8) +
        geom_smooth(method = "lm", se = TRUE) +
        theme_minimal() +
        labs(title = "Scatter Plot antara Y dan X",
             x = x, y = y)
    } else {
      ggplot(dat, aes_string(x = x, y = y, fill = x)) +
        geom_boxplot(alpha = 0.7) +
        theme_minimal() +
        theme(legend.position = "none") +
        labs(title = "Boxplot Y berdasarkan Kategori X",
             x = x, y = y)
    }
  })
  
  output$corr_table <- renderTable({
    df <- data_raw()
    num_df <- df[sapply(df, is.numeric)]
    
    if (ncol(num_df) < 2) return(NULL)
    
    round(cor(num_df, use = "complete.obs"), 4)
  }, rownames = TRUE)
  
  # =====================================================
  # OUTPUT ESTIMASI PARAMETER
  # =====================================================
  output$r2_box <- renderValueBox({
    info <- model_info()
    valueBox(
      value = round(info$r2, 4),
      subtitle = "R-Squared",
      icon = icon("line-chart"),
      color = "purple"
    )
  })
  
  output$adjr2_box <- renderValueBox({
    info <- model_info()
    valueBox(
      value = round(info$adjr2, 4),
      subtitle = "Adjusted R-Squared",
      icon = icon("area-chart"),
      color = "teal"
    )
  })
  
  output$rmse_box <- renderValueBox({
    info <- model_info()
    valueBox(
      value = round(info$rmse, 4),
      subtitle = "RMSE",
      icon = icon("calculator"),
      color = "red"
    )
  })
  
  output$formula_text <- renderPrint({
    cat("Model yang digunakan:\n")
    cat(deparse(model_formula()), "\n")
  })
  
  output$model_summary <- renderPrint({
    summary(fit_model())
  })
  
  output$coef_table <- renderTable({
    cf <- summary(fit_model())$coefficients
    alpha <- alpha_used()
    
    data.frame(
      Variabel = rownames(cf),
      Estimate = round(cf[, 1], 4),
      Std_Error = round(cf[, 2], 4),
      t_value = round(cf[, 3], 4),
      p_value = round(cf[, 4], 4),
      Keputusan = ifelse(cf[, 4] < alpha, "Signifikan", "Tidak Signifikan"),
      row.names = NULL
    )
  })
  
  output$fit_plot <- renderPlot({
    fit <- fit_model()
    dat <- analysis_data()
    
    dat$Prediksi <- fitted(fit)
    dat$Aktual <- dat[[input$y_var]]
    
    ggplot(dat, aes(x = Aktual, y = Prediksi)) +
      geom_point(size = 3, alpha = 0.8) +
      geom_abline(slope = 1, intercept = 0, linetype = "dashed") +
      theme_minimal() +
      labs(title = "Plot Nilai Aktual vs Prediksi",
           x = "Nilai Aktual",
           y = "Nilai Prediksi")
  })
  
  # =====================================================
  # OUTPUT PENGUJIAN HIPOTESIS
  # =====================================================
  output$alpha_text <- renderPrint({
    cat("Level signifikansi (alpha) yang digunakan:", alpha_used(), "\n")
  })
  
  output$ttest_table <- renderTable({
    cf <- summary(fit_model())$coefficients
    alpha <- alpha_used()
    
    data.frame(
      Parameter = rownames(cf),
      Estimate = round(cf[, 1], 4),
      t_hitung = round(cf[, 3], 4),
      p_value = round(cf[, 4], 4),
      Keputusan = ifelse(cf[, 4] < alpha, "Tolak H0", "Gagal Tolak H0"),
      row.names = NULL
    )
  })
  
  output$anova_table <- renderTable({
    an <- anova(fit_model())
    data.frame(
      Sumber = rownames(an),
      Df = an$Df,
      Sum_Sq = round(an$`Sum Sq`, 4),
      Mean_Sq = round(an$`Mean Sq`, 4),
      F_value = round(an$`F value`, 4),
      p_value = round(an$`Pr(>F)`, 4),
      row.names = NULL
    )
  })
  
  output$interpret_test <- renderPrint({
    fit <- fit_model()
    sm <- summary(fit)
    alpha <- alpha_used()
    fp <- sm$fstatistic
    p_f <- pf(fp[1], fp[2], fp[3], lower.tail = FALSE)
    
    cat("Interpretasi pengujian:\n\n")
    cat("Level signifikansi (alpha) =", alpha, "\n\n")
    
    cat("1. Uji Parsial (t):\n")
    cat("- Jika p-value < alpha, maka parameter signifikan.\n\n")
    
    cat("2. Uji Simultan (F):\n")
    cat("- p-value uji F =", round(p_f, 4), "\n")
    if (p_f < alpha) {
      cat("- Kesimpulan: Secara simultan variabel prediktor berpengaruh signifikan terhadap variabel respon.\n")
    } else {
      cat("- Kesimpulan: Secara simultan variabel prediktor tidak berpengaruh signifikan terhadap variabel respon.\n")
    }
  })
  
  # =====================================================
  # OUTPUT PENGUJIAN ASUMSI
  # =====================================================
  assumption_res <- reactive({
    fit <- fit_model()
    res <- residuals(fit)
    
    shapiro_p <- NA
    if (length(res) >= 3 && length(res) <= 5000) {
      shapiro_p <- tryCatch(shapiro.test(res)$p.value, error = function(e) NA)
    }
    
    bp_p <- tryCatch(bptest(fit)$p.value, error = function(e) NA)
    dw_p <- tryCatch(dwtest(fit)$p.value, error = function(e) NA)
    reset_p <- tryCatch(resettest(fit)$p.value, error = function(e) NA)
    vif_val <- tryCatch(vif(fit), error = function(e) NA)
    
    if (length(vif_val) > 1) {
      max_vif <- max(vif_val, na.rm = TRUE)
    } else if (length(vif_val) == 1) {
      max_vif <- as.numeric(vif_val)
    } else {
      max_vif <- NA
    }
    
    list(
      shapiro_p = shapiro_p,
      bp_p = bp_p,
      dw_p = dw_p,
      reset_p = reset_p,
      max_vif = max_vif,
      vif_detail = vif_val
    )
  })
  
  output$norm_box <- renderValueBox({
    a <- assumption_res()
    val <- ifelse(is.na(a$shapiro_p), "NA", round(a$shapiro_p, 4))
    valueBox(
      value = val,
      subtitle = "p Normalitas",
      icon = icon("bell"),
      color = "aqua"
    )
  })
  
  output$bp_box <- renderValueBox({
    a <- assumption_res()
    val <- ifelse(is.na(a$bp_p), "NA", round(a$bp_p, 4))
    valueBox(
      value = val,
      subtitle = "p Breusch-Pagan",
      icon = icon("balance-scale"),
      color = "green"
    )
  })
  
  output$dw_box <- renderValueBox({
    a <- assumption_res()
    val <- ifelse(is.na(a$dw_p), "NA", round(a$dw_p, 4))
    valueBox(
      value = val,
      subtitle = "p Durbin-Watson",
      icon = icon("exchange"),
      color = "yellow"
    )
  })
  
  output$vif_box <- renderValueBox({
    a <- assumption_res()
    val <- ifelse(is.na(a$max_vif), "NA", round(a$max_vif, 4))
    valueBox(
      value = val,
      subtitle = "Max VIF",
      icon = icon("warning"),
      color = "red"
    )
  })
  
  output$reset_box <- renderValueBox({
    a <- assumption_res()
    val <- ifelse(is.na(a$reset_p), "NA", round(a$reset_p, 4))
    valueBox(
      value = val,
      subtitle = "p RESET Test",
      icon = icon("random"),
      color = "purple"
    )
  })
  
  output$assumption_table <- renderTable({
    a <- assumption_res()
    alpha <- alpha_used()
    
    data.frame(
      Asumsi = c("Normalitas Residual (Shapiro-Wilk)",
                 "Homoskedastisitas (Breusch-Pagan)",
                 "Tidak Ada Autokorelasi (Durbin-Watson)",
                 "Linearitas Model (RESET Test)",
                 "Tidak Ada Multikolinearitas (Max VIF)"),
      Nilai = c(
        round(a$shapiro_p, 4),
        round(a$bp_p, 4),
        round(a$dw_p, 4),
        round(a$reset_p, 4),
        round(a$max_vif, 4)
      ),
      Keputusan = c(
        ifelse(is.na(a$shapiro_p), "Tidak tersedia",
               ifelse(a$shapiro_p > alpha, "Terpenuhi", "Tidak terpenuhi")),
        ifelse(is.na(a$bp_p), "Tidak tersedia",
               ifelse(a$bp_p > alpha, "Terpenuhi", "Tidak terpenuhi")),
        ifelse(is.na(a$dw_p), "Tidak tersedia",
               ifelse(a$dw_p > alpha, "Terpenuhi", "Tidak terpenuhi")),
        ifelse(is.na(a$reset_p), "Tidak tersedia",
               ifelse(a$reset_p > alpha, "Terpenuhi", "Tidak terpenuhi")),
        ifelse(is.na(a$max_vif), "Tidak tersedia",
               ifelse(a$max_vif < 10, "Terpenuhi", "Tidak terpenuhi"))
      )
    )
  })
  
  output$diag_plot <- renderPlot({
    fit <- fit_model()
    par(mfrow = c(2, 2))
    plot(fit)
  })
  
  # =====================================================
  # DOWNLOAD HASIL
  # =====================================================
  output$downloadResult <- downloadHandler(
    filename = function() {
      paste0("hasil_analisis_regresi_", Sys.Date(), ".xlsx")
    },
    content = function(file) {
      
      fit <- fit_model()
      sm <- summary(fit)
      
      coef_df <- data.frame(
        Variabel = rownames(sm$coefficients),
        Estimate = sm$coefficients[, 1],
        Std_Error = sm$coefficients[, 2],
        t_value = sm$coefficients[, 3],
        p_value = sm$coefficients[, 4],
        Keputusan = ifelse(sm$coefficients[, 4] < alpha_used(), "Signifikan", "Tidak Signifikan"),
        row.names = NULL
      )
      
      an <- anova(fit)
      anova_df <- data.frame(
        Sumber = rownames(an),
        Df = an$Df,
        Sum_Sq = an$`Sum Sq`,
        Mean_Sq = an$`Mean Sq`,
        F_value = an$`F value`,
        p_value = an$`Pr(>F)`,
        row.names = NULL
      )
      
      assump <- assumption_res()
      assumption_df <- data.frame(
        Asumsi = c("Shapiro-Wilk", "Breusch-Pagan", "Durbin-Watson", "RESET Test", "Max VIF"),
        Nilai = c(assump$shapiro_p, assump$bp_p, assump$dw_p, assump$reset_p, assump$max_vif)
      )
      
      info_df <- data.frame(
        Indikator = c("Alpha", "R-squared", "Adjusted R-squared", "RMSE"),
        Nilai = c(alpha_used(), sm$r.squared, sm$adj.r.squared, sqrt(mean(residuals(fit)^2)))
      )
      
      write_xlsx(
        list(
          "Data_Analisis" = analysis_data(),
          "Koefisien_Model" = coef_df,
          "ANOVA" = anova_df,
          "Asumsi" = assumption_df,
          "Indikator_Model" = info_df
        ),
        path = file
      )
    }
  )
}

# =========================================================
# RUN APP
# =========================================================
shinyApp(ui, server)
