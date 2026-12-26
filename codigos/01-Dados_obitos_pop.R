#########################################
# Prepara os dados do Brasil e Regiões #
#########################################

library(tidyverse)
library(readxl)

options(scipen = 999)

#---------------------------------------------------------------------
# Baixa e carrega as bases de população da Revisão 2024 do IBGE
#---------------------------------------------------------------------

# Definir o caminho do arquivo
arquivo <- "G:/Meu Drive/Projeto_Indicadores_Saude_Populacao_Negra/DADOS/Outras/projecoes_2024_tab2_grupo_quinquenal.xlsx"

# Ler a planilha somente com as informações necessárias
dados <- read_excel(arquivo, skip = 5)

# Manter apenas as colunas necessárias
dados <- dados %>%
  select(`GRUPO ETÁRIO`, SEXO, LOCAL, `2010`:`2024`) %>%
  as.data.frame()

# Renomeando colulas, transfromando variáveis e filtrando apenas as 
# informações necessárias
locais <- c("Brasil", "Norte", "Nordeste", "Sudeste", "Sul", "Centro-Oeste")
anos <- c('2010', '2019', '2020', '2021', '2022', '2023', '2024')
pop_ibge_2024 <- dados %>%
  rename(idade = `GRUPO ETÁRIO`,
         sexo = SEXO,
         regiao = LOCAL) %>%
  mutate(idade=as.integer(str_extract(idade, "\\d+"))) %>%
  filter(sexo != 'Ambos') %>%
  filter(regiao %in% locais) %>%
  select(idade, sexo, regiao, all_of(anos))


#---------------------------------------------------------------------
# Baixa e carrega as bases RData de população por raça/cor do GitHub
#---------------------------------------------------------------------

# População Censo 2010:
url_raw <- "https://github.com/mrogon/Projeto-raca-cor/raw/refs/heads/master/data/Pop_BR_Muni10_Cor_Raca.RDATA"
temp <- tempfile(fileext = ".RData")
download.file(url_raw, destfile = temp, mode = "wb")
load(temp); unlink(temp)
pop_2010 <- dados_final; rm(dados_final)

# População Censo 2022:
url_raw <- "https://github.com/mrogon/Projeto-raca-cor/raw/refs/heads/master/data/Pop_BR_Muni22_Cor_Raca.RDATA"
temp <- tempfile(fileext = ".RData")
download.file(url_raw, destfile = temp, mode = "wb")
load(temp); unlink(temp)
pop_2022 <- dados_final; rm(dados_final)

# Agrega as populações dos censos ao nível de Brasil e Regiões

# 2010
# --- Para o Censo 2010 ---
pop_regiao_10 <- pop_2010 %>%
  mutate(
    uf = str_extract(municipio, "(?<=\\()[A-Z]{2}(?=\\))"),
    regiao = case_match(
      uf,
      c("AC", "AP", "AM", "PA", "RO", "RR", "TO") ~ "Norte",
      c("AL", "BA", "CE", "MA", "PB", "PE", "PI", "RN", "SE") ~ "Nordeste",
      c("ES", "MG", "RJ", "SP") ~ "Sudeste",
      c("PR", "RS", "SC") ~ "Sul",
      c("DF", "GO", "MT", "MS") ~ "Centro-Oeste",
      .default = NA_character_
    )
  ) %>%
  group_by(ano, sexo, cor_raca, idade, regiao) %>%
  summarise(populacao = sum(populacao), .groups = "drop") %>%
  arrange(ano, sexo, regiao, cor_raca, idade)

pop_regiao_10 <- pop_regiao_10 %>%
  mutate(idade = as.numeric(str_remove(as.character(idade), "\\+"))) %>%
  mutate(idade = ifelse(idade >= 90, 90, idade)) %>%
  group_by(ano, sexo, cor_raca, idade, regiao) %>%
  summarise(populacao=sum(populacao)) %>%
  arrange(ano, sexo, regiao, cor_raca, idade)

pop_BR_10 <- pop_regiao_10 %>%
  group_by(ano, sexo, cor_raca, idade) %>%
  summarise(populacao=sum(populacao)) %>%
  mutate(regiao="Brasil") %>%
  select(ano, sexo, cor_raca, idade, regiao, populacao) %>%
  arrange(ano, sexo, regiao, cor_raca, idade)

pop_2010_df <- rbind(pop_BR_10, pop_regiao_10)

rm(pop_BR_10, pop_regiao_10, pop_2010)

# 2022
pop_regiao_22 <- pop_2022 %>%
  mutate(
    uf = str_extract(municipio, "(?<=\\()[A-Z]{2}(?=\\))"),
    regiao = case_match(
      uf,
      c("AC", "AP", "AM", "PA", "RO", "RR", "TO") ~ "Norte",
      c("AL", "BA", "CE", "MA", "PB", "PE", "PI", "RN", "SE") ~ "Nordeste",
      c("ES", "MG", "RJ", "SP") ~ "Sudeste",
      c("PR", "RS", "SC") ~ "Sul",
      c("DF", "GO", "MT", "MS") ~ "Centro-Oeste",
      .default = NA_character_
    )
  ) %>%
  rename(idade = faixa_idade) %>%
  group_by(ano, sexo, cor_raca, idade, regiao) %>%
  summarise(populacao = sum(populacao), .groups = "drop") %>%
  arrange(ano, sexo, regiao, cor_raca, idade)

pop_regiao_22 <- pop_regiao_22 %>%
  mutate(idade = as.numeric(str_remove(as.character(idade), "\\+"))) %>%
  mutate(idade = ifelse(idade >= 90, 90, idade)) %>%
  group_by(ano, sexo, cor_raca, idade, regiao) %>%
  summarise(populacao=sum(populacao)) %>%
  arrange(ano, sexo, regiao, cor_raca, idade)

pop_BR_22 <- pop_regiao_22 %>%
  group_by(ano, sexo, cor_raca, idade) %>%
  summarise(populacao=sum(populacao)) %>%
  mutate(regiao="Brasil") %>%
  select(ano, sexo, cor_raca, idade, regiao, populacao) %>%
  arrange(ano, sexo, regiao, cor_raca, idade)

pop_2022_df <- rbind(pop_BR_22, pop_regiao_22)

rm(pop_BR_22, pop_regiao_22, pop_2022)

# Calcula a proporção da população por raça/cor em cada censo

pop_2010_df <- pop_2010_df %>%
  group_by(regiao, sexo, idade) %>%
  mutate(prop_raca = populacao / sum(populacao, na.rm = TRUE)) %>%
  ungroup()

pop_2022_df <- pop_2022_df %>%
  group_by(regiao, sexo, idade) %>%
  mutate(prop_raca = populacao / sum(populacao, na.rm = TRUE)) %>%
  ungroup()

# unindo as base dos censos de2010 e 2022

chaves <- c("regiao", "sexo", "cor_raca", "idade")
pop_censos <- full_join(
  pop_2010_df %>% select(-ano),
  pop_2022_df %>% select(-ano),
  by = chaves,
  suffix = c("_2010", "_2022"))

# Fazendo a interpolação/extrapolação linear das proporções nos 
# anos de interesse

estrato <- c("regiao", "sexo", "idade")

pop_censos_prop <- pop_censos %>%
  mutate(
    # Variação anual constante (inclinação da reta entre 2010 e 2022):
    delta_ano = (prop_raca_2022 - prop_raca_2010) / (2022 - 2010),
    # Interpolação linear (2019 a 2021):
    prop_raca_2019 = prop_raca_2010 + delta_ano * (2019 - 2010),
    prop_raca_2020 = prop_raca_2010 + delta_ano * (2020 - 2010),
    prop_raca_2021 = prop_raca_2010 + delta_ano * (2021 - 2010),
    # Extrapolação linear (2023 e 2024):
    prop_raca_2023 = prop_raca_2022 + delta_ano * (2023 - 2022),
    prop_raca_2024 = prop_raca_2022 + delta_ano * (2024 - 2022)) %>%
  # Truncamento de segurança: impede proporções negativas na extrapolação
  mutate(
    across(
      starts_with("prop_raca_20"),
      ~ pmax(.x, 0))) %>%
  # Normalização: divide cada proporção pela soma do estrato (regiao, sexo, idade)
  group_by(across(all_of(estrato))) %>%
  mutate(
    across(
      starts_with("prop_raca_20"),
      ~ .x / sum(.x, na.rm = TRUE)
    )
  ) %>%
  ungroup() %>%
  select(-delta_ano) %>%
  arrange(regiao, sexo, cor_raca, idade)

# Unindo a base de população do IBGE (revisão 2024) com a base que contém
# as proporções de população por raça/cor interpoladas/extrapoladas

base_cheia <- left_join(pop_censos_prop, pop_ibge_2024, by=c('regiao', 'sexo', 'idade'))

anos <- as.character(c(2010, 2019:2024)) #Vetor com os anos alvo em formato texto

novas_colunas <- map(anos, ~ {
  col_prop <- paste0("prop_raca_", .x)
  col_ano  <- .x # Cria as novas colunas de população iterando pelos anos
  # Multiplica a proporção pelo total populacional do respectivo ano
  base_cheia[[col_prop]] * base_cheia[[col_ano]]
}) %>%
  set_names(paste0("pop_", anos))
# Adicionar as novas variáveis ao dataframe usando o operador de splice
base_cheia <- base_cheia %>%
  mutate(!!!novas_colunas)

base_final <- base_cheia %>%
  select(regiao, sexo, cor_raca, idade, populacao_2010, populacao_2022, pop_2010,
         pop_2019, pop_2020, pop_2021, pop_2022, pop_2023, pop_2024)


# Verificando....

tmp = base_final %>% filter(regiao=='Centro-Oeste') # mude a região
tmp.ibge = pop_ibge_2024 %>% filter(regiao=='Centro-Oeste') # mude a região
sum(tmp$pop_2010)
sum(tmp.ibge$`2010`)


#---------------------------------------------------------------------
# Agregando a pop para 80 anos e mais
#---------------------------------------------------------------------

base_pop <- base_final %>%
  mutate(idade = pmin(as.numeric(idade), 80)) %>%
  group_by(regiao, sexo, cor_raca, idade) %>%
  summarise(
    populacao_2010 = sum(populacao_2010, na.rm = TRUE),
    populacao_2022 = sum(populacao_2022, na.rm = TRUE),
    pop_2010 = sum(pop_2010, na.rm = TRUE),
    pop_2019 = sum(pop_2019, na.rm = TRUE),
    pop_2020 = sum(pop_2020, na.rm = TRUE),
    pop_2021 = sum(pop_2021, na.rm = TRUE),
    pop_2022 = sum(pop_2022, na.rm = TRUE),
    pop_2023 = sum(pop_2023, na.rm = TRUE),
    pop_2024 = sum(pop_2024, na.rm = TRUE),
        .groups = "drop") %>%
  rename(raca_cor = cor_raca)


#---------------------------------------------------------------------
# Baixa e carrega as bases RData de óbitos por raça/cor do GitHub
#---------------------------------------------------------------------

# Definir o caminho do arquivo
arquivo <- "G:/Meu Drive/Projeto_Indicadores_Saude_Populacao_Negra/DADOS/Óbitos/obitos_D_2010_2020_sem_ignorados.csv"

# Ler a planilha somente com as informações necessárias
media_obitos <- read.csv(arquivo, sep=";", dec=",")

media_obitos <- media_obitos %>%
  rename(idade = age_x) %>%
  mutate(raca_cor = case_when(
    raca_cor == 'Indigena' ~ 'Indígena', 
    TRUE ~ raca_cor))

write.csv(base_pop, "C:/Users/Marcos/OneDrive/PROJETOS/CEBRAP-RAÇA-COR/Dados/Populacao/base_pop.csv", row.names = F)
write.csv(media_obitos, "C:/Users/Marcos/OneDrive/PROJETOS/CEBRAP-RAÇA-COR/Dados/Obitos/base_obitos.csv", row.names = F)

rm(list = ls())
