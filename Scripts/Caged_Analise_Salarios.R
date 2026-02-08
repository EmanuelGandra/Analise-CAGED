library(ggplot2)
library(dplyr)
library(readr)
library(lubridate)
library(readxl)

# Função para carregar os dados
ler_dados_caged <- function(caminho, setor) {
  read_csv(caminho, col_types = cols()) %>%
    mutate(setor = setor)
}

caminho_base <- "Z:/Asset Management/Equipe/Emanuel/15.0-CAGED/Caged-Fev.xlsx"

# Carregar os dados do Excel
dados <- read_excel(caminho_base, sheet = "Tabela 9", skip = 4)

# Dropar as últimas 7 linhas
dados <- head(dados, -7)

# Transformar a coluna 'Mês' em data
dados$Mês <- trimws(dados$Mês)  # Remove espaços extras
dados$Mês <- gsub("[^[:alnum:] /]", "", dados$Mês)  # Remove caracteres especiais
dados$Mês <- as.Date(paste0("01/", dados$Mês), format = "%d/%B/%Y", locale = "pt_BR.UTF-8")

dados$Mês <- floor_date(dados$Mês, "month")

#Gráfico
ggplot(dados, aes(x = Mês)) +
  geom_line(aes(y = `Salário Médio Real de Admissão`, color = "Admissão")) +
  geom_line(aes(y = `Salário Médio Real de Desligamento`, color = "Desligamento")) +
  scale_color_manual(values = c("Admissão" = "blue", "Desligamento" = "red")) +
  labs(title = "Evolução do Salário Médio Real", y = "Salário Médio (R$)", color = "Legenda") +
  scale_x_date(date_labels = "%b-%y", date_breaks = "3 months") +
  theme_classic() +
  theme(axis.text.x = element_text(angle = 90, hjust = 1),
        axis.title.x = element_text(face = "bold"),
        axis.title.y = element_text(face = "bold"))

#Salvar o gráfico
#Pasta Z:\Asset Management\Equipe\Emanuel\15.0-CAGED\Grafico
caminho_grafico <- "Z:/Asset Management/Equipe/Emanuel/15.0-CAGED/Gráficos/grafico_salario_medio.png"
ggsave(caminho_grafico, width = 10, height = 6, dpi = 300)

ggplot(dados, aes(x = Mês)) +
  geom_line(aes(y = `Salário Médio Real de Admissão`, color = "Admissão")) +
  geom_line(aes(y = `Salário Médio Real de Desligamento`, color = "Desligamento")) +
  scale_color_manual(values = c("Admissão" = "blue", "Desligamento" = "red")) +
  labs(title = "Evolução do Salário Médio Real", y = "Salário Médio (R$)",x ='', color = "Legenda") +
  scale_x_date(date_labels = "%b-%y", date_breaks = "3 months") +
  theme_minimal() +
  theme(plot.background = element_rect(fill = "white", colour = NA),
        panel.background = element_rect(fill = "white", colour = "black"),
        panel.grid.major = element_line(color = "grey80"),
        panel.grid.minor = element_line(color = "grey90", linetype = "dotted"),
        axis.text.x = element_text(angle = 90, hjust = 1),
        axis.title.x = element_text(face = "bold"),
        axis.title.y = element_text(face = "bold"))

caminho_grafico <- "Z:/Asset Management/Equipe/Emanuel/15.0-CAGED/Gráficos/grafico_salario_medio_v2.png"
ggsave(caminho_grafico, width = 10, height = 6, dpi = 300)


