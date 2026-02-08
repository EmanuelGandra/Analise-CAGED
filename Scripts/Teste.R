############################################################
# 1) Pacotes necessários
############################################################
library(dplyr)
library(lubridate)
library(readr)
library(purrr)
library(rbcb)
library(seasonal)
library(ggplot2)

############################################################
# 2) Função para ler CSV do CAGED "complementar"
#    Agora, já recebendo o nome do setor e criando a coluna 'sector'
############################################################
ler_dados_caged <- function(caminho_csv, nome_setor) {
  df <- read_csv(caminho_csv, show_col_types = FALSE)
  
  # Renomear as colunas (ajuste se no CSV a 1ª col. não for "date")
  colnames(df) <- c("date","value","Admissoes","Desligamentos","Saldos")
  
  df$date <- as.Date(paste0(df$date, "-01"))
  
  # Transformar colunas em numeric (caso venham como char):
  numeric_cols <- c("value","Admissoes","Desligamentos","Saldos")
  df[numeric_cols] <- lapply(df[numeric_cols], as.numeric)
  
  #Selecionar somente colunas de interesse
  df <- df %>% 
    select(date, value) %>%
    mutate(sector = nome_setor)
  
  return(df)
}

############################################################
# 3) Ler séries do BCB (estoque de empregos) 
#    Ajuste os códigos SGS se forem outros
############################################################
bcb <- rbcb::get_series(
  code = c(
    "Total" = 28763, 
    "Agro" = 28764, 
    "Extrativa" = 28765, 
    "Transformacao" = 28766, 
    "SIUP" = 28767, 
    "Eletricidade e gas" = 28768,
    "Água, esgoto e residuos" = 28769,
    "Construcao" = 28770,
    "Comercio" = 28771,
    "Servicos" = 28772,
    "Transporte, armazenamento e correio" = 28773,
    "Alojamento e alimentacao" = 28774,
    "Informação e comunicacao" = 28775,
    "Atividades financeiras e seguros" = 28776,
    "Atividades imobiliarias" = 28777,
    "Atividades profissionais, cientificas e tecnicas" = 28778,
    "Atividades administrativas e servicos complementares" = 28779,
    "Administracao publica, defesa e seguridade social" = 28780,
    "Educacao" = 28781,
    "Saúde e servicos sociais" = 28782,
    "Outros atividades e serviços" = 28783
  )
)

############################################################
# 4) "Calendarizar" para ter todos os meses no período
############################################################
bcb <- purrr::map(bcb, ~ dplyr::mutate(.x, date = as.Date(date)))

min_date <- min(map(bcb, ~ min(.x$date, na.rm = TRUE)) %>% flatten_dbl()) %>%
  as.Date(origin = "1970-01-01")
max_date <- max(map(bcb, ~ max(.x$date, na.rm = TRUE)) %>% flatten_dbl()) %>%
  as.Date(origin = "1970-01-01")

date_seq <- tibble(
  date = seq.Date(from = floor_date(min_date, "month"), 
                  to   = floor_date(max_date, "month"), 
                  by   = "month")
)

bcb_merged <- reduce(bcb, full_join, by = "date") %>%
  full_join(date_seq, by = "date") %>%
  arrange(date)

bcb <- as.data.frame(bcb_merged)

#Deixar somente as datas depois de 2008
bcb <- bcb %>% filter(date >= "2009-01-01")

############################################################
# 5) Montar cada setor (estoque) a partir do BCB
############################################################
df_bcb_agro <- bcb %>% 
  select(date, Agro) %>% 
  rename(value = Agro) %>% 
  mutate(sector = "Agro")

df_bcb_industria <- bcb %>%
  select(date, Extrativa, Transformacao, SIUP, `Eletricidade e gas`, `Água, esgoto e residuos`) %>%
  mutate(across(Extrativa:`Água, esgoto e residuos`, as.numeric)) %>%
  rowwise() %>%
  mutate(value = sum(c_across(Extrativa:`Água, esgoto e residuos`), na.rm = TRUE)) %>%
  ungroup() %>%
  mutate(sector = "Industria") %>%
  select(date, value, sector)

df_bcb_construcao <- bcb %>% 
  select(date, Construcao) %>% 
  rename(value = Construcao) %>% 
  mutate(sector = "Construcao")

df_bcb_comercio <- bcb %>% 
  select(date, Comercio) %>% 
  rename(value = Comercio) %>% 
  mutate(sector = "Comercio")

df_bcb_servicos <- bcb %>%
  select(
    date, Servicos, 
    `Transporte, armazenamento e correio`, `Alojamento e alimentacao`,
    `Informação e comunicacao`, `Atividades financeiras e seguros`, 
    `Atividades imobiliarias`, `Atividades profissionais, cientificas e tecnicas`,
    `Atividades administrativas e servicos complementares`,
    `Administracao publica, defesa e seguridade social`, 
    Educacao, `Saúde e servicos sociais`, 
    `Outros atividades e serviços`
  ) %>%
  mutate(across(Servicos:`Outros atividades e serviços`, as.numeric)) %>%
  rowwise() %>%
  mutate(value = sum(c_across(Servicos:`Outros atividades e serviços`), na.rm = TRUE)) %>%
  ungroup() %>%
  mutate(sector = "Servicos") %>%
  select(date, value, sector)

############################################################
# 6) Ler os CSV complementares do CAGED (nova metodologia)
############################################################
caminho_agro       <- "Z:/Asset Management/Equipe/Emanuel/15.0-CAGED/agric.csv"
caminho_industria  <- "Z:/Asset Management/Equipe/Emanuel/15.0-CAGED/indust.csv"
caminho_construcao <- "Z:/Asset Management/Equipe/Emanuel/15.0-CAGED/constr.csv"
caminho_comercio   <- "Z:/Asset Management/Equipe/Emanuel/15.0-CAGED/comerc.csv"
caminho_servicos   <- "Z:/Asset Management/Equipe/Emanuel/15.0-CAGED/servicos.csv"

df_caged_agro       <- ler_dados_caged(caminho_agro,       "Agro")
df_caged_industria  <- ler_dados_caged(caminho_industria,  "Industria")
df_caged_construcao <- ler_dados_caged(caminho_construcao, "Construcao")
df_caged_comercio   <- ler_dados_caged(caminho_comercio,   "Comercio")
df_caged_servicos   <- ler_dados_caged(caminho_servicos,   "Servicos")

############################################################
# 7) Função para calcular e aplicar o fator de splicing
############################################################
ajustar_por_fator <- function(df_bcb_setor, df_caged_setor, start_olap, end_olap) {
  
  # Filtrar período de sobreposição (ex: 2020-01 a 2021-10)
  # Para BCB e para CAGED
  df_bcb_olap <- df_bcb_setor %>% 
    filter(date >= start_olap, date <= end_olap)
  
  df_caged_olap <- df_caged_setor %>% 
    filter(date >= start_olap, date <= end_olap)
  
  # Fazer inner_join: só as datas que existem nas duas séries
  df_join <- inner_join(df_bcb_olap, df_caged_olap, 
                        by = c("date", "sector"), 
                        suffix = c(".bcb", ".caged"))
  
  # Calcular fator = média(CAGED/BCB) no período de sobreposição
  # (pode trocar por mediana, se preferir)
  # evitar divisão por zero
  df_join <- df_join %>% 
    filter(value.bcb > 0, !is.na(value.caged))
  
  fator <- mean(df_join$value.caged / df_join$value.bcb, na.rm = TRUE)
  
  # "Corrigir" toda a série BCB anterior a start_olap
  # multiplicando pelo fator
  df_bcb_ajustado <- df_bcb_setor %>%
    mutate(
      value = if_else(date < start_olap, value * fator, value)
    )
  
  # Retornar a base BCB já ajustada
  return(df_bcb_ajustado)
}

############################################################
# 8) Aplicar o fator de splicing ANTES de mesclar
#    Exemplo: Overlap = 2020-01 até 2021-10
############################################################
start_olap <- as.Date("2020-01-01")
end_olap   <- as.Date("2021-10-01")

df_bcb_agro_adj       <- ajustar_por_fator(df_bcb_agro,       df_caged_agro,       start_olap, end_olap)
df_bcb_industria_adj  <- ajustar_por_fator(df_bcb_industria,  df_caged_industria,  start_olap, end_olap)
df_bcb_construcao_adj <- ajustar_por_fator(df_bcb_construcao, df_caged_construcao, start_olap, end_olap)
df_bcb_comercio_adj   <- ajustar_por_fator(df_bcb_comercio,   df_caged_comercio,   start_olap, end_olap)
df_bcb_servicos_adj   <- ajustar_por_fator(df_bcb_servicos,   df_caged_servicos,   start_olap, end_olap)

############################################################
# 9) Agora sim: unificar (full_join) e coalesce
#    Em seguida calcular diff e ajustar sazonalmente
############################################################
ajustar_diferenca <- function(df_bcb_setor, df_caged_setor) {
  
  df_merged <- full_join(
    df_bcb_setor, df_caged_setor, 
    by = c("date", "sector"), 
    suffix = c(".bcb", ".caged")
  ) %>%
    mutate(
      value = coalesce(value.caged, value.bcb)
    ) %>%
    select(date, sector, value) %>%
    arrange(date)
  
  # Criar diff mensal
  df_merged <- df_merged %>%
    group_by(sector) %>%
    mutate(diff_value = value - lag(value, 1)) %>%
    ungroup()
  
  # Ajuste sazonal da diferença (ignorando a 1a obs. que não tem lag)
  df_ajuste <- df_merged %>% filter(!is.na(diff_value))
  
  ano_ini <- year(min(df_ajuste$date))
  mes_ini <- month(min(df_ajuste$date))
  
  serie_ts <- ts(df_ajuste$diff_value, start = c(ano_ini, mes_ini), frequency = 12)
  saz <- seas(serie_ts)
  
  df_ajuste$diff_value_saj <- final(saz)
  
  return(df_ajuste)
}

# Aplicar para cada setor (BCB já ajustado)
df_agro_diff <- ajustar_diferenca(df_bcb_agro_adj, df_caged_agro)
df_ind_diff  <- ajustar_diferenca(df_bcb_industria_adj, df_caged_industria)
df_con_diff  <- ajustar_diferenca(df_bcb_construcao_adj, df_caged_construcao)
df_com_diff  <- ajustar_diferenca(df_bcb_comercio_adj, df_caged_comercio)
df_serv_diff <- ajustar_diferenca(df_bcb_servicos_adj, df_caged_servicos)

############################################################
# 10) Unir e plotar
############################################################
df_final <- bind_rows(
  df_agro_diff,
  df_ind_diff,
  df_con_diff,
  df_com_diff,
  df_serv_diff
)

# Exemplo: filtrar a partir de 2019
df_plot <- df_final %>% filter(date >= "2024-01-01")

ggplot(df_plot, aes(x = date, y = diff_value_saj, fill = sector)) +
  geom_col(position = "stack") +
  labs(
    title = "Variação Mensal do Estoque de Empregos (Ajustada Sazonalmente)",
    subtitle = "Série antiga reescalonada p/ nova metodologia (fator) e dif. mensal ajustada sazonalmente",
    x = "Mês",
    y = "Variação (Sazonalmente Ajustada)"
  ) +
  scale_x_date(date_labels = "%b-%y", date_breaks = "1 month") +
  scale_y_continuous(labels = label_number(scale = 1e-3, suffix = "K")) +
  theme_minimal() +
  scale_fill_brewer(palette = "Blues") +  # Tons de azul
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "bottom"
  )



############################################################
# 11) Exemplo: somar por data
############################################################
df_teste <- df_final %>% 
  group_by(date) %>% 
  summarise(
    value          = sum(value, na.rm = TRUE), 
    diff_value     = sum(diff_value, na.rm = TRUE), 
    diff_value_saj = sum(diff_value_saj, na.rm = TRUE)
  ) %>% 
  ungroup()

View(df_teste)
