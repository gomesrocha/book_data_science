# Simular diferentes tipos de dados hospitalares
library(dplyr)
library(ggplot2)

# Dados estruturados - Registros de pacientes
dados_estruturados <- data.frame(
  paciente_id = 1:1000,
  idade = sample(18:90, 1000, replace = TRUE),
  genero = sample(c("M", "F"), 1000, replace = TRUE),
  pressao_sistolica = round(rnorm(1000, 120, 20)),
  pressao_diastolica = round(rnorm(1000, 80, 15)),
  temperatura = round(rnorm(1000, 36.5, 1), 1),
  satisfacao = sample(1:5, 1000, replace = TRUE),
  tipo_plano = sample(c("Básico", "Intermediário", "Premium"), 1000, replace = TRUE)
)

# Classificação por escala de Stevens
classificacao_dados <- data.frame(
  variavel = c("paciente_id", "idade", "genero", "pressao_sistolica", 
               "pressao_diastolica", "temperatura", "satisfacao", "tipo_plano"),
  escala_stevens = c("Nominal", "Razão", "Nominal", "Razão", 
                     "Razão", "Intervalar", "Ordinal", "Ordinal"),
  tipo_estrutura = c("Estruturado", "Estruturado", "Estruturado", "Estruturado",
                     "Estruturado", "Estruturado", "Estruturado", "Estruturado"),
  operacoes_validas = c("Igualdade", "Todas", "Igualdade", "Todas",
                        "Todas", "Soma/Subtração", "Ordem", "Ordem")
)

print("Classificação dos Dados:")
print(classificacao_dados)

# Análise estatística apropriada por tipo
# Nominal - Frequências
table(dados_estruturados$genero)
table(dados_estruturados$tipo_plano)

# Ordinal - Mediana e percentis
summary(dados_estruturados$satisfacao)
quantile(dados_estruturados$satisfacao, c(0.25, 0.5, 0.75))

# Intervalar/Razão - Todas as estatísticas
summary(dados_estruturados$idade)
summary(dados_estruturados$temperatura)

# Visualizações apropriadas
par(mfrow = c(2, 2))

# Nominal - Gráfico de barras
barplot(table(dados_estruturados$genero), 
        main = "Distribuição por Gênero (Nominal)")

# Ordinal - Gráfico de barras ordenado
barplot(table(dados_estruturados$satisfacao), 
        main = "Satisfação (Ordinal)")

# Razão - Histograma
hist(dados_estruturados$idade, 
     main = "Distribuição de Idade (Razão)")

# Intervalar - Boxplot
boxplot(dados_estruturados$temperatura, 
        main = "Temperatura Corporal (Intervalar)")