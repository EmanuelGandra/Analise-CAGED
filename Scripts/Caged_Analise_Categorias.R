######################## 15.0 - CAGED - Estoque de Empregos ########################


############################################################
# 1) Pacotes necessários
library(dplyr)
library(lubridate)
library(readr)
library(purrr)
library(rbcb)
library(seasonal)
library(ggplot2)
library(scales)


############################################################
# 2) Função para ler CSV do CAGED "complementar"

ler_dados_caged <- function(caminho_csv, nome_setor) {
  df <- read_csv(caminho_csv, show_col_types = FALSE)
  
  # Renomear as colunas (caso a primeira seja 'date')
  colnames(df) <- c("date","value","Admissoes","Desligamentos","Saldos")
  
  df$date <- as.Date(paste0(df$date, "-01"))
  
  # Transformar colunas em numeric (caso venham como char):
  numeric_cols <- c("value","Admissoes","Desligamentos","Saldos")
  df[numeric_cols] <- lapply(df[numeric_cols], as.numeric)
  
  # Mantemos todas as colunas que interessam
  # 'value' = estoque, 'Admissoes', 'Desligamentos', 'Saldos'
  df <- df %>% 
    select(date, value, Admissoes, Desligamentos, Saldos) %>%
    mutate(sector = nome_setor)
  
  return(df)
}

############################################################
# 3) Ler séries do BCB (estoque de empregos) 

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

# Converter date para "Date"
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

#Deixar somente as datas depois de 2009 - Teste para ver similaridade com da XP
bcb <- bcb %>% filter(date >= "2009-02-01")

############################################################
# 4) Extrair cada setor (estoque) do BCB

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
# 5) Ler CSVs do CAGED (2020+), contendo value(Estoque) + Admissoes + Desligamentos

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
# 6) Calcular e aplicar fator de splicing no ESTOQUE (value)


ajustar_por_fator <- function(df_bcb_setor, df_caged_setor, start_olap, end_olap) {
  
  df_bcb_olap <- df_bcb_setor %>% 
    filter(date >= start_olap, date <= end_olap)
  
  df_caged_olap <- df_caged_setor %>%
    filter(date >= start_olap, date <= end_olap)
  
  df_join <- inner_join(df_bcb_olap, df_caged_olap, 
                        by = c("date", "sector"),
                        suffix = c(".bcb", ".caged"))
  # Calcular fator
  df_join <- df_join %>%
    filter(value.bcb > 0, !is.na(value.caged))
  
  fator <- mean(df_join$value.caged / df_join$value.bcb, na.rm = TRUE)
  
  df_bcb_ajustado <- df_bcb_setor %>%
    mutate(
      value = if_else(date < start_olap, value * fator, value)
    )
  
  return(df_bcb_ajustado)
}

#Datas que temos o uso da nova metodologia e da "metodologia antiga"

start_olap <- as.Date("2020-01-01")
end_olap   <- as.Date("2024-12-01")

df_bcb_agro_adj       <- ajustar_por_fator(df_bcb_agro,       df_caged_agro,       start_olap, end_olap)
df_bcb_industria_adj  <- ajustar_por_fator(df_bcb_industria,  df_caged_industria,  start_olap, end_olap)
df_bcb_construcao_adj <- ajustar_por_fator(df_bcb_construcao, df_caged_construcao, start_olap, end_olap)
df_bcb_comercio_adj   <- ajustar_por_fator(df_bcb_comercio,   df_caged_comercio,   start_olap, end_olap)
df_bcb_servicos_adj   <- ajustar_por_fator(df_bcb_servicos,   df_caged_servicos,   start_olap, end_olap)


############################################################
# 7) Unir e coalesce para o ESTOQUE (value),


ajustar_diferenca <- function(df_bcb_setor, df_caged_setor) {
  
  df_merged <- full_join(
    df_bcb_setor, df_caged_setor,
    by = c("date", "sector"),
    suffix = c(".bcb", ".caged")
  ) %>%
    mutate(
      # Estoque unificado
      value = coalesce(value.caged, value.bcb)
    ) %>%
    select(date, sector, value, Admissoes, Desligamentos, Saldos) %>%
    arrange(date)
  
  # Criar diff mensal do ESTOQUE
  df_merged <- df_merged %>%
    group_by(sector) %>%
    mutate(diff_value = value - lag(value, 1)) %>%
    ungroup()
  
  # Ajuste sazonal da diferença do ESTOQUE
  df_ajuste <- df_merged %>% filter(!is.na(diff_value))
  
  ano_ini <- year(min(df_ajuste$date))
  mes_ini <- month(min(df_ajuste$date))
  
  serie_ts <- ts(df_ajuste$diff_value, start = c(ano_ini, mes_ini), frequency = 12)
  saz <- seas(serie_ts)
  
  df_ajuste$diff_value_saj <- final(saz)
  
  return(df_ajuste)
}

df_agro_diff       <- ajustar_diferenca(df_bcb_agro_adj,       df_caged_agro)
df_ind_diff        <- ajustar_diferenca(df_bcb_industria_adj,  df_caged_industria)
df_con_diff        <- ajustar_diferenca(df_bcb_construcao_adj, df_caged_construcao)
df_com_diff        <- ajustar_diferenca(df_bcb_comercio_adj,   df_caged_comercio)
df_serv_diff       <- ajustar_diferenca(df_bcb_servicos_adj,   df_caged_servicos)

df_final <- bind_rows(df_agro_diff, df_ind_diff, df_con_diff, df_com_diff, df_serv_diff)

#Salvar como csv em "Z:/Asset Management/Equipe/Emanuel/15.0-CAGED/agric.csv"
#write_csv(df_final, "Z:/Asset Management/Equipe/Emanuel/teste/tabela_historico_caged.csv")


################################################
# Dados filtrados e agregados corretamente
df_plot <- df_final %>% 
  filter(date >= as.Date("2020-01-01")) %>%
  group_by(date, sector) %>%
  summarise(diff_value_saj = sum(diff_value_saj), .groups = "drop")

# Soma total para posicionar os labels
df_totals <- df_plot %>%
  group_by(date) %>%
  summarise(total_value = sum(diff_value_saj), .groups = "drop")
#write_csv(df_totals, "Z:/Asset Management/Equipe/Emanuel/teste/tabela_historico_caged_compilado.csv")

############Repeti somente para filtrar os dados

# Dados filtrados e agregados corretamente
df_plot <- df_final %>% 
  filter(date >= as.Date("2024-01-01")) %>%
  group_by(date, sector) %>%
  summarise(diff_value_saj = sum(diff_value_saj), .groups = "drop")

# Soma total para posicionar os labels
df_totals <- df_plot %>%
  group_by(date) %>%
  summarise(total_value = sum(diff_value_saj), .groups = "drop")

################################################



# Determinar limite superior para o gráfico
limite_superior <- max(df_totals$total_value) * 1.1  # 10% extra para folga

#Pegar o menor valor para limite
limite_inf = min(df_plot$diff_value_saj)

# Plot melhorado
ggplot(df_plot, aes(x = date, y = diff_value_saj, fill = sector)) +
  geom_col(position = "stack", width = 20) + # Barras um pouco mais largas
  geom_text(data = df_totals,
            aes(x = date, y = total_value, label = scales::number(round(total_value / 1000), suffix = "K")),
            vjust = -0.3, size = 3, fontface = "bold", inherit.aes = FALSE) + 
  labs(
    title = "Variação Mensal do Estoque de Empregos (Ajustada Sazonalmente)",
    subtitle = "Série antiga reescalonada (nova metodologia) | Diferença mensal ajustada sazonalmente",
    x = "",
    y = "Variação (em milhares, ajustada sazonalmente)",
    fill = "Setor"
  ) +
  scale_x_date(date_labels = "%b-%y", date_breaks = "1 month", expand = c(0.01, 0)) +
  scale_y_continuous(labels = label_number(scale = 1e-3, suffix = "K"),
                     limits = c(limite_inf, limite_superior),
                     expand = expansion(mult = c(0, 0.05))) + # Espaço superior extra
  scale_fill_brewer(palette = "Blues", direction = 1) + # Tons claros embaixo, escuros em cima
  theme_minimal(base_size = 12) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "bottom",
    plot.title = element_text(face = "bold"),
    plot.subtitle = element_text(size = 10),
    plot.background = element_rect(fill = "white", colour = NA),
    panel.background = element_rect(fill = "white", colour = NA),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
  )

caminho_grafico <- "Z:/Asset Management/Equipe/Emanuel/15.0-CAGED/Gráficos/variacao_mensal_estoque_ajustada.png"
ggsave(caminho_grafico, width = 10, height = 6, dpi = 300)




############################################################
# 8) AGORA: Desazonalizar Admissoes e Desligamentos - usei apenas a parte vinda do CAGED (2020+).

# 8.1) Primeiro, construir um DF unificado só do CAGED 

df_caged_all <- bind_rows(
  df_caged_agro,
  df_caged_industria,
  df_caged_construcao,
  df_caged_comercio,
  df_caged_servicos
) %>%
  arrange(sector, date)

# 8.2) Função para rodar X-13 em Admissões e Desligamentos
ajustar_sazonal_adm_desl <- function(df) {
  # Precisamos agrupar por sector para criar a TS de cada um
  df <- df %>% group_by(sector) %>%
    arrange(date) %>%
    mutate(
      # Montar TS para Admissoes
      Admissoes_sa = {
        # pegar as datas e a 1ª data
        ano_ini <- year(min(date))
        mes_ini <- month(min(date))
        # criar ts
        ts_adm <- ts(Admissoes, start=c(ano_ini, mes_ini), frequency=12)
        # rodar seas
        saz_adm <- seas(ts_adm)
        as.numeric(final(saz_adm))  # converte mts para numeric
      },
      # Mesmo para Desligamentos
      Desligamentos_sa = {
        ano_ini <- year(min(date))
        mes_ini <- month(min(date))
        ts_desl <- ts(Desligamentos, start=c(ano_ini, mes_ini), frequency=12)
        saz_desl <- seas(ts_desl)
        as.numeric(final(saz_desl))
      }
    ) %>%
    ungroup()
  
  return(df)
}

df_caged_all_sa <- ajustar_sazonal_adm_desl(df_caged_all)

############################################################
# 9) Criar os gráficos de Admissões e Desligamentos (dessazonalizados)

df_caged_plot <- df_caged_all_sa %>% filter(date >= "2020-01-01")

### Gráfico de Admissões (dessazonalizadas) por setor
ggplot(df_caged_plot, aes(x = date, y = Admissoes_sa, color = sector, group = sector)) +
  geom_line(size = 1) +
  labs(
    title = "Admissões (Dessazonalizadas) - CAGED",
    subtitle = "Linhas por setor",
    x = "",
    y = "Admissões"
  ) +
  scale_x_date(date_labels = "%b-%y", date_breaks = "3 months") +
  scale_y_continuous(labels = label_number(scale = 1e-3, suffix = "K")) +
  scale_color_manual(values = c(
    "Industria" = "#1E88E5",   # Azul vibrante
    "Comercio" = "#D81B60",    # Rosa intenso
    "Servicos" = "#FFC107",    # Amarelo vibrante
    "Agro" = "#43A047",        # Verde forte
    "Construcao" = "#8E24AA"   # Roxo intenso
  )) +
  theme_minimal() +
  theme(
    plot.background = element_rect(fill = "white", colour = NA),
    panel.background = element_rect(fill = "white", colour = "black"),
    panel.grid.major = element_line(color = "grey80"),
    panel.grid.minor = element_line(color = "grey90", linetype = "dotted"),
    axis.text.x = element_text(angle = 45, hjust = 1),
    axis.title.x = element_text(face = "bold"),
    axis.title.y = element_text(face = "bold"),
    legend.position = "bottom"
  )

caminho_grafico <- "Z:/Asset Management/Equipe/Emanuel/15.0-CAGED/Gráficos/admissoes_mensal_categoria_ajustados.png"
ggsave(caminho_grafico, width = 10, height = 6, dpi = 300)


ggplot(df_caged_plot, aes(x = date, y = Desligamentos_sa, color = sector, group = sector)) +
  geom_line(size = 1) +
  labs(
    title = "Desligamentos (Dessazonalizados) - CAGED",
    subtitle = "Linhas por setor",
    x = "",
    y = "Desligamentos"
  ) +
  scale_x_date(date_labels = "%b-%y", date_breaks = "3 months") +
  scale_y_continuous(labels = label_number(scale = 1e-3, suffix = "K")) +
  scale_color_manual(values = c(
    "Industria" = "#1E88E5",   # Azul vibrante
    "Comercio" = "#D81B60",    # Rosa intenso
    "Servicos" = "#FFC107",    # Amarelo vibrante
    "Agro" = "#43A047",        # Verde forte
    "Construcao" = "#8E24AA"   # Roxo intenso
  )) +
  theme_minimal() +
  theme(
    plot.background = element_rect(fill = "white", colour = NA),
    panel.background = element_rect(fill = "white", colour = "black"),
    panel.grid.major = element_line(color = "grey80"),
    panel.grid.minor = element_line(color = "grey90", linetype = "dotted"),
    axis.text.x = element_text(angle = 45, hjust = 1),
    axis.title.x = element_text(face = "bold"),
    axis.title.y = element_text(face = "bold"),
    legend.position = "bottom"
  )

caminho_grafico <- "Z:/Asset Management/Equipe/Emanuel/15.0-CAGED/Gráficos/desligamentos_mensal_categoria_ajustados.png"
ggsave(caminho_grafico, width = 10, height = 6, dpi = 300)


############################################################

df_totais <- df_caged_all_sa %>%
  group_by(date) %>%
  summarise(
    Admissoes_sa_total = sum(Admissoes_sa, na.rm=TRUE),
    Desligamentos_sa_total = sum(Desligamentos_sa, na.rm=TRUE)
  ) %>%
  ungroup()

ggplot(df_totais, aes(x = date)) +
  geom_line(aes(y = Admissoes_sa_total, color = "Admissões"), size = 1) +
  geom_line(aes(y = Desligamentos_sa_total, color = "Desligamentos"), size = 1) +
  labs(
    title = "Admissões e Desligamentos (Dessazonalizados) - CAGED",
    subtitle = "Total de todos os setores",
    x = "",
    y = "Quantidade"
  ) +
  scale_x_date(date_labels = "%b-%y", date_breaks = "3 months") +
  scale_y_continuous(labels = label_number(scale = 1e-3, suffix = "K")) +
  scale_color_manual(values = c("Admissões" = "darkblue", "Desligamentos" = "#ADD8E6")) +
  theme_minimal() +
  theme(
    plot.background = element_rect(fill = "white", colour = NA),
    panel.background = element_rect(fill = "white", colour = "black"),
    panel.grid.major = element_line(color = "grey80"),
    panel.grid.minor = element_line(color = "grey90", linetype = "dotted"),
    axis.text.x = element_text(angle = 45, hjust = 1),
    axis.title.x = element_text(face = "bold"),
    axis.title.y = element_text(face = "bold"),
    legend.position = "bottom"
  )
caminho_grafico <- "Z:/Asset Management/Equipe/Emanuel/15.0-CAGED/Gráficos/admissoes_desligamentos_mensal_ajustados.png"
ggsave(caminho_grafico, width = 10, height = 6, dpi = 300)

