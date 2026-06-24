library(shiny)
library(ggplot2)
library(plotly)
library(DT)
library(caret)
library(dplyr)

# ==========================================
# 1. PREPARAÇÃO DOS DADOS E TREINAMENTO
# ==========================================
# O parâmetro check.names = FALSE impede que o R mude os espaços por pontos
dados <- read.csv("orientdb-Class.csv", stringsAsFactors = FALSE, check.names = FALSE)

# Agora a renomeação da coluna com espaço funcionará corretamente
colnames(dados)[colnames(dados) == "Number of bugs"] <- "Number_of_bugs"

# Selecionando colunas pertinentes para manter o app leve
colunas_uteis <- c("Name", "Component", "LOC", "CC", "Number_of_bugs", "WarningMajor")
dados <- dados[, colunas_uteis]

# Convertendo colunas para numérico (evita erros caso alguma venha como texto)
dados$LOC <- as.numeric(dados$LOC)
dados$CC <- as.numeric(dados$CC)
dados$Number_of_bugs <- as.numeric(dados$Number_of_bugs)

# Removendo valores nulos
dados <- na.omit(dados)

# Treinando um modelo de regressão linear simples: 
# Prever o Número de Bugs com base nas Linhas de Código (LOC)
modelo_bugs <- lm(Number_of_bugs ~ LOC, data = dados)

# Pegando os 10 componentes mais frequentes para não sobrecarregar os menus
top_components <- dados %>%
  group_by(Component) %>%
  summarise(count = n()) %>%
  arrange(desc(count)) %>%
  head(10) %>%
  pull(Component)

dados_filtrados_ui <- dados %>% filter(Component %in% top_components)


# ==========================================
# 2. INTERFACE DO USUÁRIO (UI)
# ==========================================
ui <- fluidPage(
  titlePanel("Dashboard de Qualidade de Código (OrientDB)"),
  
  sidebarLayout(
    sidebarPanel(
      # Filtro de Componente (Módulo do sistema)
      selectInput("component", "Selecione o Componente (Top 10):", 
                  choices = unique(dados_filtrados_ui$Component),
                  selected = unique(dados_filtrados_ui$Component)[1]),
      
      hr(),
      h4("Previsão de Bugs"),
      # Input para previsão
      numericInput("inputLOC", "Linhas de Código (LOC):", value = 150, step = 10),
      actionButton("preverBugs", "Prever Quantidade de Bugs", class = "btn-primary")
    ),
    
    mainPanel(
      tabsetPanel(
        tabPanel("Dispersão (Plotly)", plotlyOutput("scatterPlot")),
        tabPanel("Barras (ggplotly)", plotlyOutput("barPlot")),
        tabPanel("Boxplot Interativo", plotlyOutput("boxPlot")),
        tabPanel("Previsão (Regressão)", verbatimTextOutput("respostaAPI")),
        tabPanel("Tabela Interativa", DTOutput("dataTable"))
      )
    )
  )
)


# ==========================================
# 3. LÓGICA DO SERVIDOR (SERVER)
# ==========================================
server <- function(input, output, session) {
  
  # Dados reativos baseados no componente selecionado
  filtered_data <- reactive({
    subset(dados_filtrados_ui, Component == input$component)
  })
  
  # Gráfico 1: Dispersão (LOC vs Complexidade)
  output$scatterPlot <- renderPlotly({
    p <- ggplot(filtered_data(), aes(x = LOC, y = CC, text = Name)) +
      geom_point(aes(color = as.factor(Number_of_bugs)), size = 3, alpha = 0.7) +
      labs(title = paste("Tamanho (LOC) vs Complexidade (CC)"),
           x = "Linhas de Código (LOC)",
           y = "Complexidade Ciclomática (CC)",
           color = "Qtd. Bugs") +
      theme_minimal()
    
    ggplotly(p, tooltip = c("text", "x", "y", "color"))
  })
  
  # Gráfico 2: Barras (Total de classes por componente)
  output$barPlot <- renderPlotly({
    # Usaremos os dados gerais de top componentes para o gráfico de barras
    counts <- as.data.frame(table(dados_filtrados_ui$Component))
    colnames(counts) <- c("Component", "Count")
    
    p <- ggplot(counts, aes(x = reorder(Component, -Count), y = Count, fill = Component)) +
      geom_bar(stat = "identity") +
      theme_minimal() +
      theme(axis.text.x = element_blank()) + # Oculta os nomes longos no eixo X
      labs(title = "Quantidade de Classes nos Top 10 Componentes",
           x = "Componente",
           y = "Número de Classes")
    
    ggplotly(p)
  })
  
  # Gráfico 3: Boxplot (Distribuição de LOC por Qtd de Bugs)
  output$boxPlot <- renderPlotly({
    plot_ly(filtered_data(), y = ~LOC, color = ~as.factor(Number_of_bugs), type = "box") %>%
      layout(title = "Distribuição do Tamanho (LOC) por Quantidade de Bugs",
             yaxis = list(title = "Linhas de Código (LOC)"),
             xaxis = list(title = "Quantidade de Bugs Registrados"))
  })
  
  # Gráfico 4: Tabela de Dados
  output$dataTable <- renderDT({
    datatable(filtered_data(), options = list(pageLength = 10, scrollX = TRUE))
  })
  
  # Ação 5: Previsão do Modelo
  output$respostaAPI <- renderPrint({
    req(input$preverBugs) # Só executa quando o botão for clicado
    
    isolate({
      loc_val <- as.numeric(input$inputLOC)
      
      if (is.na(loc_val) || loc_val < 0) {
        return("Parâmetro inválido. Insira um número de linhas de código maior que zero.")
      }
      
      # Fazendo a previsão
      pred <- predict(modelo_bugs, newdata = data.frame(LOC = loc_val))
      
      # Como não existem "meios bugs", arredondamos o valor
      bugs_previstos <- round(pred[[1]], 2)
      
      list(
        mensagem = "Análise Concluída",
        linhas_de_codigo_informadas = loc_val,
        bugs_estimados_pelo_modelo = max(0, bugs_previstos) # Evita previsão negativa
      )
    })
  })
}

# Executa o App
shinyApp(ui = ui, server = server)