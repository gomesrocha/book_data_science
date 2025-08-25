# Etapa 1: Seleção de Dados
library(dplyr)
library(ggplot2)
library(randomForest)
library(caret)

# Gerar dataset simulado de telecomunicações
set.seed(123)
n_clientes <- 5000

dados_telecom <- data.frame(
  cliente_id = 1:n_clientes,
  idade = sample(18:80, n_clientes, replace = TRUE),
  tempo_cliente = sample(1:120, n_clientes, replace = TRUE), # meses
  valor_mensal = round(runif(n_clientes, 20, 200), 2),
  minutos_uso = round(rnorm(n_clientes, 500, 200)),
  chamadas_suporte = rpois(n_clientes, 2),
  servicos_adicionais = sample(0:5, n_clientes, replace = TRUE),
  satisfacao = sample(1:5, n_clientes, replace = TRUE, prob = c(0.1, 0.15, 0.3, 0.3, 0.15)),
  regiao = sample(c("Norte", "Sul", "Leste", "Oeste"), n_clientes, replace = TRUE)
)

# Criar variável target (churn) baseada em lógica de negócio
dados_telecom$churn <- with(dados_telecom, {
  prob_churn <- 0.1 + 
    (satisfacao <= 2) * 0.4 +
    (chamadas_suporte >= 4) * 0.3 +
    (tempo_cliente <= 6) * 0.2 +
    (valor_mensal >= 150) * 0.15
  
  rbinom(n_clientes, 1, pmin(prob_churn, 0.9))
})

# Etapa 2: Pré-processamento
# Verificar dados ausentes
sapply(dados_telecom, function(x) sum(is.na(x)))

# Estatísticas descritivas
summary(dados_telecom)

# Etapa 3: Transformação
# Criar features derivadas
dados_telecom <- dados_telecom %>%
  mutate(
    valor_por_minuto = valor_mensal / pmax(minutos_uso, 1),
    receita_total = valor_mensal * tempo_cliente,
    intensidade_suporte = chamadas_suporte / tempo_cliente,
    categoria_idade = cut(idade, breaks = c(0, 30, 50, 70, 100), 
                          labels = c("Jovem", "Adulto", "Maduro", "Senior"))
  )

# Etapa 4: Mineração de Dados
# Preparar dados para modelagem
dados_modelo <- dados_telecom %>%
  select(-cliente_id, -categoria_idade) %>%
  mutate(
    regiao = as.factor(regiao),
    churn = as.factor(churn)
  )

# Dividir em treino e teste
set.seed(123)
indices_treino <- createDataPartition(dados_modelo$churn, p = 0.7, list = FALSE)
treino <- dados_modelo[indices_treino, ]
teste <- dados_modelo[-indices_treino, ]

# Modelo 1: Random Forest
modelo_rf <- randomForest(churn ~ ., data = treino, importance = TRUE)

# Modelo 2: Regressão Logística
modelo_glm <- glm(churn ~ ., data = treino, family = binomial)

# Etapa 5: Interpretação e Avaliação
# Predições
pred_rf <- predict(modelo_rf, teste)
pred_glm <- predict(modelo_glm, teste, type = "response")
pred_glm_class <- ifelse(pred_glm > 0.5, 1, 0)

# Matriz de confusão
confusionMatrix(pred_rf, teste$churn)

# Importância das variáveis
importance(modelo_rf)
varImpPlot(modelo_rf)

# Análise exploratória dos padrões descobertos
# Churn por satisfação
ggplot(dados_telecom, aes(x = factor(satisfacao), fill = factor(churn))) +
  geom_bar(position = "fill") +
  labs(title = "Taxa de Churn por Nível de Satisfação",
       x = "Satisfação", y = "Proporção", fill = "Churn") +
  theme_minimal()

# Churn por chamadas de suporte
ggplot(dados_telecom, aes(x = chamadas_suporte, fill = factor(churn))) +
  geom_histogram(position = "fill", bins = 10) +
  labs(title = "Taxa de Churn por Chamadas de Suporte",
       x = "Chamadas de Suporte", y = "Proporção", fill = "Churn") +
  theme_minimal()