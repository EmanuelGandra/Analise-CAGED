library(readr)
library(seasonal)
library(ggplot2)
library(scales)
library(lubridate)
library(dplyr)
library(tidyr)


ajusta_sazonalidade_caged <- function(caminho_csv) {
  # Ler CSV
  df <- read_csv(caminho_csv, show_col_types = FALSE)
  #Renomear as colunas
  colnames(df) <- c("Mes","Estoque","Admissoes","Desligamentos","Saldos")
  
  df$Mes <- as.Date(paste0(df$Mes, "-01"))
  # Transformar colunas em numeric (caso venham como char):
  numeric_cols <- c("Estoque","Admissoes","Desligamentos","Saldos")
  df[numeric_cols] <- lapply(df[numeric_cols], as.numeric)
  
  # Definir 'start' com o ano e mês do primeiro registro
  ano_ini <- year(min(df$Mes))
  mes_ini <- month(min(df$Mes))
  serie_saldos <- ts(df$Saldos, start=c(ano_ini, mes_ini), frequency=12)
  serie_admissoes <- ts(df$Admissoes, start=c(ano_ini, mes_ini), frequency=12)
  serie_desligamentos <- ts(df$Desligamentos, start=c(ano_ini, mes_ini), frequency=12)
  # 3) Ajuste sazonal (X-13)
  ajust_saldos       <- seas(serie_saldos)
  ajust_admissoes    <- seas(serie_admissoes)
  ajust_desligamentos<- seas(serie_desligamentos)
  
  # 4) Gravar colunas ajustadas no data frame
  df$Saldos_Ajustado        <- final(ajust_saldos)
  df$Admissoes_Ajustado     <- final(ajust_admissoes)
  df$Desligamentos_Ajustado <- final(ajust_desligamentos)
  # 5) Criar variáveis extras, ex. Saldo_Empregos
  df$Saldo_Empregos  <- df$Admissoes_Ajustado - df$Desligamentos_Ajustado
  df$Saldo_Empregos2 <- df$Saldos_Ajustado   # caso queira comparar
  df$Saldo_Empregos3 <- df$Admissoes - df$Desligamentos  # sem ajuste
  return(df)
}


##############################################################################
## 2) Aplicar a função acima para cada CSV

caminho_arquivo <- "Z:/Asset Management/Equipe/Emanuel/15.0-CAGED/Caged-Fev.xlsx"
caminho_industria <- "Z:/Asset Management/Equipe/Emanuel/15.0-CAGED/indust.csv"
caminho_agricultura <- "Z:/Asset Management/Equipe/Emanuel/15.0-CAGED/agric.csv"
caminho_construcao <- "Z:/Asset Management/Equipe/Emanuel/15.0-CAGED/constr.csv"
caminho_comercio <- "Z:/Asset Management/Equipe/Emanuel/15.0-CAGED/comerc.csv"
caminho_servicos <- "Z:/Asset Management/Equipe/Emanuel/15.0-CAGED/servicos.csv"

df_industria    <- ajusta_sazonalidade_caged(caminho_industria)
df_agricultura  <- ajusta_sazonalidade_caged(caminho_agricultura)
df_construcao   <- ajusta_sazonalidade_caged(caminho_construcao)
df_comercio     <- ajusta_sazonalidade_caged(caminho_comercio)
df_servicos     <- ajusta_sazonalidade_caged(caminho_servicos)

##############################################################################


ggplot(df_industria, aes(x = Mes, y = Saldo_Empregos)) +
  geom_bar(stat = "identity", fill = "navyblue") +
  labs(title = "Saldo de Empregos (Ajustado) - Indústria Geral",
       x = "Data", 
       y = "Saldo de Empregos (milhares)",
       subtitle = "Fonte: CAGED") +
  scale_x_date(date_labels = "%b-%y", date_breaks = "1 month") +
  scale_y_continuous(labels = label_number(scale = 1e-3, suffix = "K")) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

ggplot(df_industria, aes(x = Mes)) +
  geom_line(aes(y = Admissoes_Ajustado, color = "Admissões")) +
  geom_line(aes(y = Desligamentos_Ajustado, color = "Desligamentos")) +
  labs(title = "Admissões e Desligamentos (Ajustados) - Indústria Geral",
       x = "Data", 
       y = "Quantidade",
       subtitle = "Fonte: CAGED") +
  scale_x_date(date_labels = "%b-%y", date_breaks = "2 month") +
  scale_y_continuous(labels = label_number(scale = 1e-3, suffix = "K")) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

##############################################################################

df_industria2    <- df_industria   %>% select(Mes, Saldo_Empregos) %>% mutate(Categoria = "Indústria")
df_agricultura2  <- df_agricultura %>% select(Mes, Saldo_Empregos) %>% mutate(Categoria = "Agricultura")
df_construcao2   <- df_construcao  %>% select(Mes, Saldo_Empregos) %>% mutate(Categoria = "Construção")
df_comercio2     <- df_comercio    %>% select(Mes, Saldo_Empregos) %>% mutate(Categoria = "Comércio")
df_servicos2     <- df_servicos    %>% select(Mes, Saldo_Empregos) %>% mutate(Categoria = "Serviços")

# Combinar tudo empilhando as linhas (bind_rows):
df_saldos_todas2 <- bind_rows(
  df_industria2,
  df_agricultura2,
  df_construcao2,
  df_comercio2,
  df_servicos2
)

df_industria3   <- df_industria   %>% select(Mes, Saldo_Empregos3) %>% mutate(Categoria = "Indústria")
df_agricultura3  <- df_agricultura %>% select(Mes, Saldo_Empregos3) %>% mutate(Categoria = "Agricultura")
df_construcao3   <- df_construcao  %>% select(Mes, Saldo_Empregos3) %>% mutate(Categoria = "Construção")
df_comercio3     <- df_comercio    %>% select(Mes, Saldo_Empregos3) %>% mutate(Categoria = "Comércio")
df_servicos3     <- df_servicos    %>% select(Mes, Saldo_Empregos3) %>% mutate(Categoria = "Serviços")

# Combinar tudo empilhando as linhas (bind_rows):
df_saldos_todas3 <- bind_rows(
  df_industria3,
  df_agricultura3,
  df_construcao3,
  df_comercio3,
  df_servicos3
)

df_industria4   <- df_industria   %>% select(Mes, Saldo_Empregos2) %>% mutate(Categoria = "Indústria")
df_agricultura4  <- df_agricultura %>% select(Mes, Saldo_Empregos2) %>% mutate(Categoria = "Agricultura")
df_construcao4   <- df_construcao  %>% select(Mes, Saldo_Empregos2) %>% mutate(Categoria = "Construção")
df_comercio4     <- df_comercio    %>% select(Mes, Saldo_Empregos2) %>% mutate(Categoria = "Comércio")
df_servicos4     <- df_servicos    %>% select(Mes, Saldo_Empregos2) %>% mutate(Categoria = "Serviços")

# Combinar tudo empilhando as linhas (bind_rows):
df_saldos_todas4 <- bind_rows(
  df_industria4,
  df_agricultura4,
  df_construcao4,
  df_comercio4,
  df_servicos4
)

#Filtrar so 2024 
#df_saldos_todas2 <- df_saldos_todas2 %>% filter(year(Mes) >= 2024)
#df_saldos_todas3 <- df_saldos_todas3 %>% filter(year(Mes) >= 2024)
#df_saldos_todas4 <- df_saldos_todas4 %>% filter(year(Mes) >= 2024)


ggplot(df_saldos_todas2, aes(x = Mes, y = Saldo_Empregos, fill = Categoria)) +
  #geom_col(position = "dodge") +  # barras lado a lado
  geom_col(position = "stack") +  # barras lado a lado
  labs(
    title = "Saldo de Empregos (Ajustado) por Categoria",
    subtitle = "Fonte: CAGED",
    x = "Mês",
    y = "Saldo"
  ) +
  scale_x_date(date_labels = "%b-%y", date_breaks = "1 month") +
  scale_y_continuous(labels = label_number(scale = 1e-3, suffix = "K")) +
  scale_fill_brewer(palette = "Blues") +  # Tons de azul
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 90, hjust = 1),
    legend.position = "bottom"
  )

ggplot(df_saldos_todas3, aes(x = Mes, y = Saldo_Empregos3, fill = Categoria)) +
  #geom_col(position = "dodge") +  # barras lado a lado
  geom_col(position = "stack") +  # barras lado a lado
  labs(
    title = "Saldo de Empregos (SemAjuste) por Categoria",
    subtitle = "Fonte: CAGED",
    x = "Mês",
    y = "Saldo"
  ) +
  scale_x_date(date_labels = "%b-%y", date_breaks = "1 month") +
  scale_y_continuous(labels = label_number(scale = 1e-3, suffix = "K")) +
  scale_fill_brewer(palette = "Blues") +  # Tons de azul
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 90, hjust = 1),
    legend.position = "bottom"
  )

ggplot(df_saldos_todas4, aes(x = Mes, y = Saldo_Empregos2, fill = Categoria)) +
  #geom_col(position = "dodge") +  # barras lado a lado
  geom_col(position = "stack") +  # barras lado a lado
  labs(
    title = "Saldo de Empregos (Ajustado) por Saldo",
    subtitle = "Fonte: CAGED",
    x = "Mês",
    y = "Saldo"
  ) +
  scale_x_date(date_labels = "%b-%y", date_breaks = "1 month") +
  scale_y_continuous(labels = label_number(scale = 1e-3, suffix = "K")) +
  scale_fill_brewer(palette = "Blues") +  # Tons de azul
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 90, hjust = 1),
    legend.position = "bottom"
  )

# Exemplo: Admissões Ajustadas
df_industria_adm    <- df_industria   %>% select(Mes, Admissoes_Ajustado) %>% mutate(Categoria = "Indústria")
df_agricultura_adm  <- df_agricultura %>% select(Mes, Admissoes_Ajustado) %>% mutate(Categoria = "Agricultura")
df_construcao_adm   <- df_construcao  %>% select(Mes, Admissoes_Ajustado) %>% mutate(Categoria = "Construção")
df_comercio_adm     <- df_comercio    %>% select(Mes, Admissoes_Ajustado) %>% mutate(Categoria = "Comércio")
df_servicos_adm     <- df_servicos    %>% select(Mes, Admissoes_Ajustado) %>% mutate(Categoria = "Serviços")

df_admissoes_todas <- bind_rows(
  df_industria_adm,
  df_agricultura_adm,
  df_construcao_adm,
  df_comercio_adm,
  df_servicos_adm
)
# colunas: Mes, Admissoes_Ajustado, Categoria

ggplot(df_admissoes_todas, aes(x = Mes, y = Admissoes_Ajustado, color = Categoria)) +
  geom_line() +
  labs(
    title = "Admissões Ajustadas - Todas as Categorias",
    subtitle = "Fonte: CAGED",
    x = "Mês",
    y = "Admissões Ajustadas"
  ) +
  scale_x_date(date_labels = "%b-%y", date_breaks = "2 month") +
  scale_y_continuous(labels = label_number(scale = 1e-3, suffix = "K")) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "bottom")

