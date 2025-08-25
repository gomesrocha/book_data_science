# Gerar dados simulados
set.seed(123)
n_transacoes <- 10000

dados_brutos <- data.frame(
  timestamp = seq(as.POSIXct("2024-01-01"), 
                  as.POSIXct("2024-12-31"), 
                  length.out = n_transacoes),
  user_id = sample(1:1000, n_transacoes, replace = TRUE),
  product_id = sample(1:500, n_transacoes, replace = TRUE),
  category = sample(c("Eletrônicos", "Roupas", "Casa", "Livros"), 
                    n_transacoes, replace = TRUE, 
                    prob = c(0.3, 0.25, 0.25, 0.2)),
  price = round(runif(n_transacoes, 10, 500), 2),
  quantity = sample(1:5, n_transacoes, replace = TRUE)
)

# Nível 1: Dados brutos
head(dados_brutos)

# Nível 2: Informação (agregações)
library(dplyr)
library(lubridate)

# Vendas por categoria
vendas_categoria <- dados_brutos %>%
  group_by(category) %>%
  summarise(
    total_vendas = sum(price * quantity),
    num_transacoes = n(),
    ticket_medio = mean(price * quantity)
  ) %>%
  arrange(desc(total_vendas))

# Tendência temporal
dados_brutos$mes <- floor_date(dados_brutos$timestamp, "month")
tendencia_mensal <- dados_brutos %>%
  group_by(mes, category) %>%
  summarise(vendas = sum(price * quantity)) %>%
  ungroup()

# Nível 3: Conhecimento (padrões e insights)
# Sazonalidade por categoria
library(ggplot2)

ggplot(tendencia_mensal, aes(x = mes, y = vendas, color = category)) +
  geom_line() +
  labs(title = "Tendência de Vendas por Categoria",
       x = "Mês", y = "Vendas (R$)") +
  theme_minimal()

# Análise de clientes
comportamento_clientes <- dados_brutos %>%
  group_by(user_id) %>%
  summarise(
    total_gasto = sum(price * quantity),
    num_compras = n(),
    categorias_distintas = n_distinct(category),
    ticket_medio = mean(price * quantity)
  ) %>%
  mutate(
    segmento = case_when(
      total_gasto > quantile(total_gasto, 0.8) ~ "VIP",
      total_gasto > quantile(total_gasto, 0.5) ~ "Regular",
      TRUE ~ "Ocasional"
    )
  )

# Distribuição de segmentos
table(comportamento_clientes$segmento)