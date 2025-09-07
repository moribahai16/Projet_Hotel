install.packages("rsconnect")
library(rsconnect)
rsconnect::setAccountInfo(name='TON_NOM_UTILISATEUR',
                          token='TON_TOKEN',
                          secret='TON_SECRET')
rsconnect::deployApp('chemin/vers/prediction-boursiere')
https://ton_nom_utilisateur.shinyapps.io/prediction-boursiere



library(shiny)
library(quantmod)
library(TTR)
library(forecast)

# Interface utilisateur
ui <- fluidPage(
  titlePanel("Notre Prediction Boursiere"),
  
  sidebarLayout(
    sidebarPanel(
      textInput("ticker", "Symbole boursier (ex: RNO.PA, AAPL)", "RNO.PA"),
      dateRangeInput("dates", "Période", start = "2020-01-01", end = Sys.Date()),
      actionButton("go", "Analyser")
    ),
    
    mainPanel(
      plotOutput("pricePlot"),
      plotOutput("rsiPlot"),
      plotOutput("forecastPlot"),
      verbatimTextOutput("forecastText"),
      verbatimTextOutput("rsiAdvice")
    )
  )
)

# Serveur
server <- function(input, output) {
  
  # Données réactives chargées après clic sur le bouton
  data <- reactive({
    req(input$go)  # attend que le bouton soit cliqué
    symbol <- isolate(input$ticker)
    from <- isolate(input$dates[1])
    to <- isolate(input$dates[2])
    
    tryCatch({
      getSymbols(symbol, src = "yahoo", from = from, to = to, auto.assign = FALSE)
    }, error = function(e) {
      return(NULL)
    })
  })
  
  # Graphique des cours
  output$pricePlot <- renderPlot({
    req(data())
    chartSeries(data(), name = paste("Cours de", input$ticker), theme = chartTheme("white"))
  })
  
  # RSI
  output$rsiPlot <- renderPlot({
    req(data())
    rsi <- RSI(Cl(data()), n = 14)
    plot(rsi, main = "RSI (Relative Strength Index)", col = "blue", ylim = c(0, 100))
    abline(h = c(30, 70), col = "red", lty = 2)
  })
  
  # Prévision ARIMA
  output$forecastPlot <- renderPlot({
    req(data())
    x <- as.numeric(na.omit(Cl(data())))
    model <- auto.arima(x)
    forecasted <- forecast(model, h = 5)
    plot(forecasted, main = "Prévision ARIMA des cours", col.main = "darkgreen")
  })
  
  # Affichage des valeurs prédites
  output$forecastText <- renderPrint({
    req(data())
    x <- as.numeric(na.omit(Cl(data())))
    model <- auto.arima(x)
    forecast(model, h = 5)
  })
  
  # Conseils RSI
  output$rsiAdvice <- renderPrint({
    req(data())
    rsi <- RSI(Cl(data()), n = 14)
    last_rsi <- tail(na.omit(rsi), 1)
    cat("Dernier RSI :", round(last_rsi, 2), "\n")
    
    if (last_rsi < 30) {
      cat("📉 RSI < 30 : Situation de SURVENTE → possible rebond.\n")
    } else if (last_rsi > 70) {
      cat("📈 RSI > 70 : Situation de SURACHAT → prudence, possible baisse.\n")
    } else {
      cat("⏸️ RSI neutre : pas de signal fort.\n")
    }
  })
}

# Lancement de l'application
shinyApp(ui = ui, server = server)
########################## Prediction des fours futurs 
