# ==========================================
# SETUP INICIAL: Treinando o modelo
# ==========================================
library(plumber)
library(randomForest)

# 1. Carregar os dados
# Certifique-se de que o arquivo 'dados_jurimetria.csv' está na mesma pasta
dados_jurimetria <- read.csv("dados_jurimetria.csv", stringsAsFactors = TRUE)

# 2. Treinar o modelo de Random Forest
# Usamos o 'resultado' como alvo e as demais colunas como preditoras
set.seed(123)
modelo_rf_juri <- randomForest(
  resultado ~ area + valor_acao + tipo_parte_autora + ente_publico_reu + advogado_especializado + foro,
  data = dados_jurimetria,
  ntree = 200,
  importance = TRUE
)

# ==========================================
# CÓDIGO DA API PLUMBER
# ==========================================

#* @apiTitle API de Previsão Jurimétrica

#* Prever o resultado de um processo judicial e mostrar as probabilidades
#* @param area Área do direito (ex: Cível, Trabalhista, Consumidor)
#* @param valor_acao Valor da causa em reais (numérico, ex: 50000)
#* @param tipo_parte_autora Tipo da parte (Pessoa Física ou Pessoa Jurídica)
#* @param ente_publico_reu Se o réu é ente público (Sim ou Não)
#* @param advogado_especializado Se o advogado é especializado (Sim ou Não)
#* @param foro Foro do processo (Capital ou Interior)
#* @get /prever_resultado
function(area, valor_acao, tipo_parte_autora, ente_publico_reu, advogado_especializado, foro) {
  
  # 1. Validação e conversão do valor numérico
  valor_acao_num <- as.numeric(valor_acao)
  if(is.na(valor_acao_num)) {
    return(list(error = "O 'valor_acao' deve ser um número válido."))
  }
  
  # 2. Montar o dataframe com o novo caso recebido
  novo_caso <- data.frame(
    area = area,
    valor_acao = valor_acao_num,
    tipo_parte_autora = tipo_parte_autora,
    ente_publico_reu = ente_publico_reu,
    advogado_especializado = advogado_especializado,
    foro = foro
  )
  
  # 3. Tratamento crítico: 
  # O modelo R precisa saber que as variáveis novas pertencem às mesmas 
  # categorias (levels) usadas no momento do treinamento.
  novo_caso$area <- factor(novo_caso$area, levels = levels(dados_jurimetria$area))
  novo_caso$tipo_parte_autora <- factor(novo_caso$tipo_parte_autora, levels = levels(dados_jurimetria$tipo_parte_autora))
  novo_caso$ente_publico_reu <- factor(novo_caso$ente_publico_reu, levels = levels(dados_jurimetria$ente_publico_reu))
  novo_caso$advogado_especializado <- factor(novo_caso$advogado_especializado, levels = levels(dados_jurimetria$advogado_especializado))
  novo_caso$foro <- factor(novo_caso$foro, levels = levels(dados_jurimetria$foro))
  
  # 4. Fazer as previsões
  # type = "prob" retorna as probabilidades de cada classe
  # type = "response" retorna a classe ganhadora
  probabilidades <- predict(modelo_rf_juri, newdata = novo_caso, type = "prob")
  classe_prevista <- predict(modelo_rf_juri, newdata = novo_caso, type = "response")
  
  # 5. Organizar e retornar os dados na resposta da API
  # Converter matriz de probabilidades em lista nomeada
  probs_list <- as.list(probabilidades[1, ])
  
  return(list(
    parametros_informados = list(
      area = area,
      valor_acao = valor_acao_num,
      tipo_parte_autora = tipo_parte_autora,
      ente_publico_reu = ente_publico_reu,
      advogado_especializado = advogado_especializado,
      foro = foro
    ),
    probabilidades = probs_list,
    resultado_mais_provavel = as.character(classe_prevista)
  ))
}