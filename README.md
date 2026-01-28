# test-estadistica
# =========================================
# APP SHINY — ESTADÍSTICA II
# Autor: Alejandro Galvis — PUCE
# =========================================

library(shiny)
library(ggplot2)
library(readxl)

# =========================================
# UI
# =========================================

ui <- fluidPage(
  
  titlePanel("Aplicación básica de estadística inferencial"),
  
  sidebarLayout(
    
    sidebarPanel(
      fileInput(
        "file",
        "Cargar archivo Excel",
        accept = c(".xlsx")
      ),
      
      sliderInput(
        "alpha",
        "Nivel de significancia (α)",
        min = 0.001,
        max = 0.20,
        value = 0.05,
        step = 0.001
      )
    ),
    
    mainPanel(
      tabsetPanel(
        
        tabPanel(
          "Carga de datos",
          verbatimTextOutput("info"),
          tableOutput("preview")
        ),
        
        tabPanel(
          "Media (1 muestra)",
          selectInput("m1_y", "Variable numérica", NULL),
          numericInput("m1_mu0", "Media hipotética (μ₀)", 0),
          selectInput("m1_alt", "Alternativa",
                      c("two.sided", "less", "greater")),
          tableOutput("m1_table"),
          plotOutput("m1_plot"),
          textOutput("m1_text")
        ),
        
        tabPanel(
          "Media (2 muestras)",
          selectInput("m2_y", "Variable numérica", NULL),
          selectInput("m2_g", "Variable de grupo", NULL),
          checkboxInput("m2_var", "Varianzas iguales", FALSE),
          selectInput("m2_alt", "Alternativa",
                      c("two.sided", "less", "greater")),
          tableOutput("m2_table"),
          plotOutput("m2_plot"),
          textOutput("m2_text")
        ),
        
        tabPanel(
          "Proporción (1 muestra)",
          selectInput("p1_z", "Variable binaria (0/1 o factor)", NULL),
          numericInput("p1_p0", "Proporción hipotética (p₀)", 0.5),
          selectInput("p1_alt", "Alternativa",
                      c("two.sided", "less", "greater")),
          tableOutput("p1_table"),
          plotOutput("p1_plot"),
          textOutput("p1_text")
        ),
        
        tabPanel(
          "ANOVA",
          selectInput("aov_y", "Variable numérica", NULL),
          selectInput("aov_g", "Factor", NULL),
          tableOutput("aov_table"),
          plotOutput("aov_box"),
          plotOutput("aov_qq"),
          tableOutput("aov_post"),
          textOutput("aov_text")
        )
      )
    )
  )
)

# =========================================
# SERVER
# =========================================

server <- function(input, output, session) {
  
  data <- reactiveVal(NULL)
  
  # ---------- Carga de datos ----------
  observeEvent(input$file, {
    req(input$file)
    
    df <- read_excel(input$file$datapath)
    df <- as.data.frame(df)
    df[sapply(df, is.character)] <- lapply(
      df[sapply(df, is.character)], factor
    )
    
    data(df)
    
    num_vars <- names(df)[sapply(df, is.numeric)]
    fac_vars <- names(df)[sapply(df, is.factor)]
    
    updateSelectInput(session, "m1_y", choices = num_vars)
    updateSelectInput(session, "m2_y", choices = num_vars)
    updateSelectInput(session, "m2_g", choices = fac_vars)
    updateSelectInput(session, "p1_z", choices = names(df))
    updateSelectInput(session, "aov_y", choices = num_vars)
    updateSelectInput(session, "aov_g", choices = fac_vars)
  })
  
  conf_level <- reactive({ 1 - input$alpha })
  
  output$info <- renderPrint({
    req(data())
    str(data())
  })
  
  output$preview <- renderTable({
    req(data())
    head(data(), 10)
  })
  
  # =====================================
  # MEDIA (1 MUESTRA)
  # =====================================
  
  output$m1_table <- renderTable({
    validate(
      need(data(), "Cargue datos"),
      need(input$m1_y != "", "Seleccione variable")
    )
    
    y <- na.omit(data()[[input$m1_y]])
    validate(need(length(y) >= 3, "n ≥ 3 requerido"))
    
    test <- t.test(
      y,
      mu = input$m1_mu0,
      alternative = input$m1_alt,
      conf.level = conf_level()
    )
    
    data.frame(
      n = length(y),
      media = mean(y),
      sd = sd(y),
      IC_inf = test$conf.int[1],
      IC_sup = test$conf.int[2],
      t = unname(test$statistic),
      gl = unname(test$parameter),
      p_valor = test$p.value
    )
  })
  
  output$m1_plot <- renderPlot({
    y <- na.omit(data()[[input$m1_y]])
    
    ggplot(data.frame(y), aes(x = y)) +
      geom_histogram(bins = 15, fill = "gray", color = "black") +
      geom_vline(xintercept = mean(y), linetype = "dashed") +
      geom_vline(xintercept = input$m1_mu0, color = "red")
  })
  
  output$m1_text <- renderText({
    y <- na.omit(data()[[input$m1_y]])
    test <- t.test(y, mu = input$m1_mu0)
    
    paste(
      "α =", input$alpha,
      ifelse(test$p.value < input$alpha,
             "→ Se rechaza H₀",
             "→ No se rechaza H₀"),
      "\nLa conclusión depende de los supuestos del modelo",
      "y de la calidad de los datos."
    )
  })
  
  # =====================================
  # MEDIA (2 MUESTRAS)
  # =====================================
  
  output$m2_table <- renderTable({
    df <- na.omit(data()[, c(input$m2_y, input$m2_g)])
    validate(need(nlevels(df[[input$m2_g]]) == 2,
                  "Se requieren exactamente 2 grupos"))
    
    test <- t.test(
      df[[input$m2_y]] ~ df[[input$m2_g]],
      var.equal = input$m2_var,
      alternative = input$m2_alt,
      conf.level = conf_level()
    )
    
    data.frame(
      IC_inf = test$conf.int[1],
      IC_sup = test$conf.int[2],
      t = unname(test$statistic),
      gl = unname(test$parameter),
      p_valor = test$p.value
    )
  })
  
  output$m2_plot <- renderPlot({
    df <- na.omit(data()[, c(input$m2_y, input$m2_g)])
    
    ggplot(df, aes(x = .data[[input$m2_g]],
                   y = .data[[input$m2_y]])) +
      geom_boxplot(fill = "lightgray")
  })
  
  output$m2_text <- renderText({
    df <- na.omit(data()[, c(input$m2_y, input$m2_g)])
    test <- t.test(df[[input$m2_y]] ~ df[[input$m2_g]])
    
    paste(
      "α =", input$alpha,
      ifelse(test$p.value < input$alpha,
             "→ Se rechaza H₀",
             "→ No se rechaza H₀"),
      "\nLa conclusión depende de los supuestos del modelo",
      "y de la calidad de los datos."
    )
  })
  
  # =====================================
  # PROPORCIÓN (1 MUESTRA) — CORREGIDO
  # =====================================
  
  z_bin <- reactive({
    validate(
      need(data(), "Cargue datos"),
      need(input$p1_z != "", "Seleccione variable")
    )
    
    z <- na.omit(data()[[input$p1_z]])
    
    if (is.factor(z)) {
      validate(need(nlevels(z) == 2, "Debe tener 2 niveles"))
      z <- as.numeric(z == levels(z)[2])
    }
    
    validate(need(all(z %in% c(0, 1)),
                  "Debe ser variable binaria (0/1)"))
    validate(need(length(z) >= 3, "n ≥ 3 requerido"))
    
    z
  })
  
  output$p1_table <- renderTable({
    z <- z_bin()
    x <- sum(z)
    n <- length(z)
    
    test <- binom.test(
      x, n,
      p = input$p1_p0,
      alternative = input$p1_alt,
      conf.level = conf_level()
    )
    
    data.frame(
      x = x,
      n = n,
      p_hat = x / n,
      IC_inf = test$conf.int[1],
      IC_sup = test$conf.int[2],
      p_valor = test$p.value
    )
  })
  
  output$p1_plot <- renderPlot({
    z <- z_bin()
    
    ggplot(data.frame(p = mean(z)), aes(x = "", y = p)) +
      geom_bar(stat = "identity", fill = "gray") +
      ylim(0, 1)
  })
  
  output$p1_text <- renderText({
    z <- z_bin()
    test <- binom.test(sum(z), length(z), p = input$p1_p0)
    
    paste(
      "α =", input$alpha,
      ifelse(test$p.value < input$alpha,
             "→ Se rechaza H₀",
             "→ No se rechaza H₀"),
      "\nLa conclusión depende de los supuestos del modelo",
      "y de la calidad de los datos."
    )
  })
  
  # =====================================
  # ANOVA
  # =====================================
  
  output$aov_table <- renderTable({
    df <- na.omit(data()[, c(input$aov_y, input$aov_g)])
    validate(need(nlevels(df[[input$aov_g]]) >= 3,
                  "Se requieren ≥ 3 grupos"))
    
    summary(aov(df[[input$aov_y]] ~ df[[input$aov_g]]))[[1]]
  }, rownames = TRUE)
  
  output$aov_box <- renderPlot({
    df <- na.omit(data()[, c(input$aov_y, input$aov_g)])
    
    ggplot(df, aes(x = .data[[input$aov_g]],
                   y = .data[[input$aov_y]])) +
      geom_boxplot(fill = "lightgray")
  })
  
  output$aov_qq <- renderPlot({
    df <- na.omit(data()[, c(input$aov_y, input$aov_g)])
    fit <- aov(df[[input$aov_y]] ~ df[[input$aov_g]])
    qqnorm(residuals(fit)); qqline(residuals(fit))
  })
  
  output$aov_post <- renderTable({
    df <- na.omit(data()[, c(input$aov_y, input$aov_g)])
    fit <- aov(df[[input$aov_y]] ~ df[[input$aov_g]])
    
    p <- summary(fit)[[1]][["Pr(>F)"]][1]
    if (p < input$alpha)
      TukeyHSD(fit, conf.level = conf_level())[[1]]
  })
  
  output$aov_text <- renderText({
    df <- na.omit(data()[, c(input$aov_y, input$aov_g)])
    fit <- aov(df[[input$aov_y]] ~ df[[input$aov_g]])
    p <- summary(fit)[[1]][["Pr(>F)"]][1]
    
    paste(
      "α =", input$alpha,
      ifelse(p < input$alpha,
             "→ Se rechaza H₀: hay diferencias",
             "→ No se rechaza H₀"),
      "\nLa conclusión depende de los supuestos del modelo",
      "y de la calidad de los datos."
    )
  })
}

shinyApp(ui, server)
