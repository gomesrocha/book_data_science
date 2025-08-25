# Criar matriz de competências por profissão
profissoes <- c("Cientista de Dados", "Analista de Dados", "Engenheiro de Dados")
competencias <- c("Python/R", "SQL", "Machine Learning", "Visualização", 
                  "Big Data", "Estatística", "Comunicação", "Domínio de Negócio")

# Matriz de importância (1-5)
matriz_competencias <- matrix(c(
  5, 5, 5, 4, 3, 5, 4, 4,  # Cientista de Dados
  3, 5, 2, 5, 2, 4, 5, 5,  # Analista de Dados
  4, 5, 2, 2, 5, 2, 3, 3   # Engenheiro de Dados
), nrow = 3, byrow = TRUE)

rownames(matriz_competencias) <- profissoes
colnames(matriz_competencias) <- competencias

# Visualizar matriz
library(ggplot2)
library(reshape2)

df_competencias <- melt(matriz_competencias)
colnames(df_competencias) <- c("Profissao", "Competencia", "Importancia")

ggplot(df_competencias, aes(x = Competencia, y = Profissao, fill = Importancia)) +
  geom_tile() +
  scale_fill_gradient(low = "white", high = "darkblue") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(title = "Matriz de Competências por Profissão",
       x = "Competências", y = "Profissões")