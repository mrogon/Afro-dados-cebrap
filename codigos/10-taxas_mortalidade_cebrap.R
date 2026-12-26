# ============================================================
# ANÁLISE DE MORTALIDADE POR RAÇA/COR
# Período: 2019-2024
#
# Objetivo:
# Preparar dados populacionais e de mortalidade do SIM para
# cálculo de taxas de mortalidade segundo região, sexo,
# raça/cor, faixa etária e grupos de causas de óbito.
#
# Etapas:
# 1. Preparação da população
# 2. Preparação dos dados do SIM
# 3. Classificação das causas de óbito
# 4. Harmonização das variáveis sociodemográficas
# 5. Construção dos totais necessários para análise
# 6. Junção entre óbitos e população
# 7. Cálculo das taxas específicas/brutas
# 8. Padronização das taxas por idade
# ============================================================


library(tidyverse)
library(readxl)

# Evita notação científica na apresentação de números grandes
options(scipen = 999)


# ============================================================
# 1. POPULAÇÃO
# ============================================================

# Carrega a base populacional.
# A base contém estimativas populacionais por região, sexo,
# raça/cor e idade, incluindo estimativas anuais de 2019 a 2024.
pop <- read.csv("G:/Meu Drive/Projeto_Indicadores_Saude_Populacao_Negra/DADOS/População/base_pop.csv")


# ------------------------------------------------------------
# 1.1. Transformação da população para formato longo
# ------------------------------------------------------------

# Transforma as colunas pop_2019 ... pop_2024 em duas variáveis:
# - ano: ano de referência
# - pop: população estimada
#
# Também agrega as idades nas quatro faixas utilizadas na análise:
# 0-19, 20-29, 30-59 e 60 anos ou mais.

# ============================================================
# FUNÇÃO AUXILIAR
# ============================================================

# Cria todas as combinações possíveis entre:
# sexo detalhado/Total
# raça/cor detalhada/Total
# faixa etária detalhada/Total
#
# A função deve receber uma base SEM linhas "Total".
# Isso evita duplicação dos valores durante as agregações.

criar_totais_demograficos <- function(df, valor) {
  
  valor <- enquo(valor)
  
  # 1. Sexo + raça + idade
  completo <- df
  
  # 2. Sexo TOTAL, mantendo raça + idade
  total_sexo <- df %>%
    group_by(
      regiao,
      ano,
      raca_cor,
      faixa_idade,
      across(any_of("causa_obito"))
    ) %>%
    summarise(
      !!quo_name(valor) := sum(!!valor, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(sexo = "Total")
  
  
  # 3. Raça TOTAL, mantendo sexo + idade
  total_raca <- df %>%
    group_by(
      regiao,
      ano,
      sexo,
      faixa_idade,
      across(any_of("causa_obito"))
    ) %>%
    summarise(
      !!quo_name(valor) := sum(!!valor, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(raca_cor = "Total")
  
  
  # 4. Idade TOTAL, mantendo sexo + raça
  total_idade <- df %>%
    group_by(
      regiao,
      ano,
      sexo,
      raca_cor,
      across(any_of("causa_obito"))
    ) %>%
    summarise(
      !!quo_name(valor) := sum(!!valor, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(faixa_idade = "Total")
  
  
  # 5. Sexo + raça TOTAL, mantendo idade
  total_sexo_raca <- df %>%
    group_by(
      regiao,
      ano,
      faixa_idade,
      across(any_of("causa_obito"))
    ) %>%
    summarise(
      !!quo_name(valor) := sum(!!valor, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(
      sexo = "Total",
      raca_cor = "Total"
    )
  
  
  # 6. Sexo + idade TOTAL, mantendo raça
  total_sexo_idade <- df %>%
    group_by(
      regiao,
      ano,
      raca_cor,
      across(any_of("causa_obito"))
    ) %>%
    summarise(
      !!quo_name(valor) := sum(!!valor, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(
      sexo = "Total",
      faixa_idade = "Total"
    )
  
  
  # 7. Raça + idade TOTAL, mantendo sexo
  total_raca_idade <- df %>%
    group_by(
      regiao,
      ano,
      sexo,
      across(any_of("causa_obito"))
    ) %>%
    summarise(
      !!quo_name(valor) := sum(!!valor, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(
      raca_cor = "Total",
      faixa_idade = "Total"
    )
  
  
  # 8. Sexo + raça + idade TOTAL
  total_geral <- df %>%
    group_by(
      regiao,
      ano,
      across(any_of("causa_obito"))
    ) %>%
    summarise(
      !!quo_name(valor) := sum(!!valor, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(
      sexo = "Total",
      raca_cor = "Total",
      faixa_idade = "Total"
    )
  
  
  bind_rows(
    completo,
    total_sexo,
    total_raca,
    total_idade,
    total_sexo_raca,
    total_sexo_idade,
    total_raca_idade,
    total_geral
  )
}

# ============================================================
# 1. POPULAÇÃO
# ============================================================

pop_long <- pop %>%
  select(
    regiao,
    sexo,
    raca_cor,
    idade,
    pop_2019:pop_2024
  ) %>%
  pivot_longer(
    cols = pop_2019:pop_2024,
    names_to = "ano",
    values_to = "pop"
  ) %>%
  mutate(
    ano = as.integer(sub("pop_", "", ano)),
    
    faixa_idade = case_when(
      idade < 20 ~ "0–19 anos",
      idade < 30 ~ "Jovens (20–29)",
      idade < 60 ~ "Adultos (30–59)",
      idade >= 60 ~ "Idosos (60 anos e mais)",
      TRUE ~ NA_character_
    )
  )


pop_base <- pop_long %>%
  filter(
    ano %in% 2019:2024,
    !is.na(faixa_idade)
  ) %>%
  group_by(
    regiao,
    ano,
    sexo,
    raca_cor,
    faixa_idade
  ) %>%
  summarise(
    pop = sum(pop, na.rm = TRUE),
    .groups = "drop"
  )


pop_final <- criar_totais_demograficos(
  pop_base,
  pop
)

# ============================================================
# 2. ÓBITOS - SISTEMA DE INFORMAÇÕES SOBRE MORTALIDADE (SIM)
# ============================================================

# Para cada ano:
# 1. Carrega a base individual do SIM;
# 2. Seleciona somente as variáveis necessárias;
# 3. Reduz CAUSABAS aos três primeiros caracteres da CID-10;
# 4. Obtém a macrorregião pelo primeiro dígito de CODMUNRES;
# 5. Extrai o ano da data do óbito;
# 6. Agrega os registros, armazenando o número de óbitos em "ob".
#
# A agregação nesta etapa reduz consideravelmente o tamanho da base
# e torna as etapas seguintes mais rápidas.

load('/Users/renatoteixeira/Library/CloudStorage/OneDrive-Personal/SIM/Base 2000 a 2024 Rdata/sim_2019.rda')

df_sim_2019 <- sim_ano |> 
  select(CAUSABAS,SEXO,IDADE,RACACOR,CODMUNRES,DTOBITO) |> 
  # filter(SEXO%in%c(1,2),
  #        RACACOR%in%c(1,2,4)) |> 
  mutate(CAUSABAS=substr(CAUSABAS,1,3),
         CODMUNRES=substr(CODMUNRES,1,1),
         ANO=substr(as.character(DTOBITO),5,8)) |> 
  group_by(CAUSABAS,SEXO,IDADE,RACACOR,CODMUNRES,ANO) |> 
  summarise(ob=n())

rm(sim_ano)

load('/Users/renatoteixeira/Library/CloudStorage/OneDrive-Personal/SIM/Base 2000 a 2024 Rdata/sim_2020.rda')

df_sim_2020 <- sim_ano |> 
  select(CAUSABAS,SEXO,IDADE,RACACOR,CODMUNRES,DTOBITO) |> 
  # filter(SEXO%in%c(1,2),
  #        RACACOR%in%c(1,2,4)) |> 
  mutate(CAUSABAS=substr(CAUSABAS,1,3),
         CODMUNRES=substr(CODMUNRES,1,1),
         ANO=substr(as.character(DTOBITO),5,8)) |> 
  group_by(CAUSABAS,SEXO,IDADE,RACACOR,CODMUNRES,ANO) |> 
  summarise(ob=n())

rm(sim_ano)

load('/Users/renatoteixeira/Library/CloudStorage/OneDrive-Personal/SIM/Base 2000 a 2024 Rdata/sim_2021.rda')

df_sim_2021 <- sim_ano |> 
  select(CAUSABAS,SEXO,IDADE,RACACOR,CODMUNRES,DTOBITO) |> 
  # filter(SEXO%in%c(1,2),
  #        RACACOR%in%c(1,2,4)) |> 
  mutate(CAUSABAS=substr(CAUSABAS,1,3),
         CODMUNRES=substr(CODMUNRES,1,1),
         ANO=substr(as.character(DTOBITO),5,8)) |> 
  group_by(CAUSABAS,SEXO,IDADE,RACACOR,CODMUNRES,ANO) |> 
  summarise(ob=n())

rm(sim_ano)

load('/Users/renatoteixeira/Library/CloudStorage/OneDrive-Personal/SIM/Base 2000 a 2024 Rdata/sim_2022.rda')

df_sim_2022 <- sim_ano |> 
  select(CAUSABAS,SEXO,IDADE,RACACOR,CODMUNRES,DTOBITO) |> 
  # filter(SEXO%in%c(1,2),
  #        RACACOR%in%c(1,2,4)) |> 
  mutate(CAUSABAS=substr(CAUSABAS,1,3),
         CODMUNRES=substr(CODMUNRES,1,1),
         ANO=substr(as.character(DTOBITO),5,8)) |> 
  group_by(CAUSABAS,SEXO,IDADE,RACACOR,CODMUNRES,ANO) |> 
  summarise(ob=n())

rm(sim_ano)

load('/Users/renatoteixeira/Library/CloudStorage/OneDrive-Personal/SIM/Base 2000 a 2024 Rdata/sim_2023.rda')

df_sim_2023 <- sim_ano |> 
  select(CAUSABAS,SEXO,IDADE,RACACOR,CODMUNRES,DTOBITO) |> 
  # filter(SEXO%in%c(1,2),
  #        RACACOR%in%c(1,2,4)) |> 
  mutate(CAUSABAS=substr(CAUSABAS,1,3),
         CODMUNRES=substr(CODMUNRES,1,1),
         ANO=substr(as.character(DTOBITO),5,8)) |> 
  group_by(CAUSABAS,SEXO,IDADE,RACACOR,CODMUNRES,ANO) |> 
  summarise(ob=n())

rm(sim_ano)

load('/Users/renatoteixeira/Library/CloudStorage/OneDrive-Personal/SIM/Base 2000 a 2024 Rdata/sim_2024.rda')

df_sim_2024 <- sim_ano |> 
  select(CAUSABAS,SEXO,IDADE,RACACOR,CODMUNRES,DTOBITO) |> 
  # filter(SEXO%in%c(1,2),
  #        RACACOR%in%c(1,2,4)) |> 
  mutate(CAUSABAS=substr(CAUSABAS,1,3),
         CODMUNRES=substr(CODMUNRES,1,1),
         ANO=substr(as.character(DTOBITO),5,8)) |> 
  group_by(CAUSABAS,SEXO,IDADE,RACACOR,CODMUNRES,ANO) |> 
  summarise(ob=n())

rm(sim_ano)

# Consolida as bases anuais do SIM em uma única base.
df_sim_19_24 <- bind_rows(
  df_sim_2019,
  df_sim_2020,
  df_sim_2021,
  df_sim_2022,
  df_sim_2023,
  df_sim_2024
  )


# Realiza nova agregação após a união dos anos.
df_sim <- df_sim_19_24 %>%
  group_by(
    CAUSABAS,
    SEXO,
    IDADE,
    RACACOR,
    CODMUNRES,
    ANO
  ) %>%
  summarise(
    ob = sum(ob),
    .groups = "drop"
  )


#Validação
sum(df_sim$ob)


# ------------------------------------------------------------
# 2.1. Classificação da idade
# ------------------------------------------------------------

# A variável IDADE do SIM utiliza uma codificação própria:
#
# códigos < 400: idades inferiores a 1 ano
# 400: 0 ano
# 401: 1 ano
# ...
# 499: 99 anos
# 500 ou mais: 100 anos ou mais
# 999: idade ignorada
#
# A função abaixo transforma a idade em faixas quinquenais:
# 0, 5, 10, 15, ..., 75 e 80+.
#
# O valor 999 é preservado para permitir a identificação
# dos registros com idade ignorada.

categorizar_idade_sim_fast2 <- function(idade) {
  
  # Converte para inteiro. A conversão via character evita problemas
  # caso a variável original esteja armazenada como factor.
  x <- suppressWarnings(
    as.integer(as.character(idade))
  )
  
  # Inicializa o vetor de saída
  faixa <- rep(NA_integer_, length(x))
  
  # Idade ignorada
  faixa[x == 999L] <- 999L
  
  # Todos os códigos inferiores a 400 representam
  # indivíduos com menos de 1 ano.
  faixa[x < 400L & x != 999L] <- 0L
  
  # Códigos entre 400 e 499 representam idade em anos completos.
  idx_anos <- x >= 400L & x <= 499L
  
  idade_anos <- x[idx_anos] - 400L
  
  # Agrupamento em intervalos quinquenais:
  # 0-4 -> 0; 5-9 -> 5; 10-14 -> 10; etc.
  faixa[idx_anos] <- (idade_anos %/% 5L) * 5L
  
  # Códigos a partir de 500 representam pessoas
  # com 100 anos ou mais e são incluídos em 80+.
  idx_100 <- x >= 500L & x < 999L
  faixa[idx_100] <- 80L
  
  # Agrupa todas as idades de 80 anos ou mais.
  faixa[faixa >= 80L & faixa != 999L] <- 80L
  
  return(faixa)
}


# Aplica a função à variável IDADE do SIM.
df_sim$faixa_etaria <- categorizar_idade_sim_fast2(df_sim$IDADE)


# Após criar a faixa etária, IDADE deixa de ser necessária
# para as análises e os óbitos são novamente agregados.
df_sim <- df_sim %>%
  group_by(
    CAUSABAS,
    SEXO,
    RACACOR,
    CODMUNRES,
    ANO,
    faixa_etaria
  ) %>%
  summarise(
    ob = sum(ob),
    .groups = "drop"
  )


# ============================================================
# 3. CLASSIFICAÇÃO DAS CAUSAS DE ÓBITO
# ============================================================

# A planilha de classificação contém intervalos da CID-10:
#
# CATINIC = início do intervalo
# CATFIM  = fim do intervalo
# selecao = grupo de causa utilizado na análise
#
# Exemplo:
# CATINIC = A00
# CATFIM  = A09
#
# Nesse caso, qualquer CAUSABAS entre A00 e A09 será associada
# ao respectivo grupo de causas.

map_cod <- readxl::read_xlsx("/Users/renatoteixeira/Library/CloudStorage/GoogleDrive-renato.statistic@gmail.com/.shortcut-targets-by-id/1WCQITS-hfODjBCGOQWEmPdtvBkZ2ABOQ/PROJETO-CEBRAP-RAÇA-COR/SUPLEMENTOS/cid_10_causas.xlsx")

map_cod_sel <- map_cod %>%
  select(
    CATINIC,
    CATFIM,
    selecao
  )


# Associa cada causa básica do SIM ao intervalo correspondente
# da tabela de classificação.
df_sim_causas <- df_sim %>%
  left_join(
    map_cod_sel,
    by = join_by(
      between(CAUSABAS, CATINIC, CATFIM)
    )
  )


# Agrega os óbitos segundo os grupos de causas definidos.
df_sim_causas <- df_sim_causas %>%
  group_by(
    selecao,
    SEXO,
    RACACOR,
    CODMUNRES,
    ANO,
    faixa_etaria
  ) %>%
  summarise(
    ob = sum(ob),
    .groups = "drop"
  )


# ============================================================
# 4. HARMONIZAÇÃO DO SIM
# ============================================================

df_sim_base <- df_sim_causas %>%
  mutate(
    
    ano = as.integer(ANO),
    
    sexo = case_when(
      SEXO == 1 ~ "Homens",
      SEXO == 2 ~ "Mulheres",
      TRUE ~ "Ign"
    ),
    
    raca_cor = case_when(
      RACACOR == 1 ~ "Branca",
      RACACOR == 2 ~ "Preta",
      RACACOR == 3 ~ "Amarela",
      RACACOR == 4 ~ "Parda",
      RACACOR == 5 ~ "Indígena",
      TRUE ~ "Ign"
    ),
    
    regiao = case_when(
      CODMUNRES == 1 ~ "Norte",
      CODMUNRES == 2 ~ "Nordeste",
      CODMUNRES == 3 ~ "Sudeste",
      CODMUNRES == 4 ~ "Sul",
      CODMUNRES == 5 ~ "Centro-Oeste",
      TRUE ~ "Ign"
    ),
    
    faixa_idade = case_when(
      faixa_etaria == 999 ~ "Ign",
      faixa_etaria < 20 ~ "0–19 anos",
      faixa_etaria < 30 ~ "Jovens (20–29)",
      faixa_etaria < 60 ~ "Adultos (30–59)",
      faixa_etaria >= 60 ~ "Idosos (60 anos e mais)",
      TRUE ~ "Ign"
    ),
    
    causa_obito = selecao
  ) %>%
  
  filter(
    ano %in% 2019:2024
  )

# Registros ignorados são mantidos para controle de qualidade
sim_ignorados <- df_sim_base %>%
  filter(
    sexo == "Ign" |
      raca_cor == "Ign" |
      faixa_idade == "Ign" |
      regiao == "Ign"
  )


df_sim_base <- df_sim_base %>%
  filter(
    sexo != "Ign",
    raca_cor != "Ign",
    faixa_idade != "Ign",
    regiao != "Ign"
  )

# ============================================================
# 5. CONSTRUÇÃO DOS TOTAIS PARA ANÁLISE
# ============================================================

# Nesta etapa são criadas linhas adicionais para permitir análises
# em diferentes níveis de agregação:
#
# - Brasil, além das cinco macrorregiões;
# - todas as causas de óbito;
# - total por sexo;
# - total por raça/cor;
# - total por faixa etária;
# - total geral.
#
# A estrutura final é construída para ser compatível com pop_final,
# permitindo posteriormente o pareamento entre numeradores
# (óbitos) e denominadores (população).

# Total BR

df_sim_final_br <- df_sim_final |> 
  group_by(
    ano,
    sexo,
    raca_cor,
    faixa_idade,
    causa_obito
  ) %>%
  summarise(
    obitos = sum(obitos, na.rm = TRUE),
    .groups = "drop"
  ) |> 
  mutate(regiao="Brasil")

df_sim_final <- rbind(df_sim_final,
                      df_sim_final_br)

#TOdas as causas
df_sim_final_cod <- df_sim_final |> 
  group_by(
    ano,
    sexo,
    raca_cor,
    faixa_idade,
    regiao
  ) %>%
  summarise(
    obitos = sum(obitos, na.rm = TRUE),
    .groups = "drop"
  ) |> 
  mutate(causa_obito="Total")

df_sim_final <- rbind(df_sim_final,
                      df_sim_final_cod)

# Total por sexo
# Soma todas as raças e idades
sim_total_sexo <- df_sim_final %>%
  group_by(
    regiao,
    ano,
    sexo,
    causa_obito
  ) %>%
  summarise(
    obitos = sum(obitos, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    raca_cor = "Total",
    faixa_idade = "Total"
  )


# Total por raça/cor
# Soma sexos e idades
sim_total_raca <- df_sim_final %>%
  group_by(
    regiao,
    ano,
    raca_cor,
    causa_obito
  ) %>%
  summarise(
    obitos = sum(obitos, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    sexo = "Total",
    faixa_idade = "Total"
  )


# Total por faixa etária
# Soma sexos e raças
sim_total_idade <- df_sim_final %>%
  group_by(
    regiao,
    ano,
    faixa_idade,
    causa_obito
  ) %>%
  summarise(
    obitos = sum(obitos, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    sexo = "Total",
    raca_cor = "Total"
  )


# Total geral da região/ano
sim_total_geral <- df_sim_final %>%
  group_by(
    regiao,
    ano,
    causa_obito
  ) %>%
  summarise(
    obitos = sum(obitos, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    sexo = "Total",
    raca_cor = "Total",
    faixa_idade = "Total"
  )

# Total geral da região/ano
sim_todas_cos <- df_sim_final %>%
  group_by(
    regiao,
    ano,
    causa_obito
  ) %>%
  summarise(
    obitos = sum(obitos, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    sexo = "Total",
    raca_cor = "Total",
    faixa_idade = "Total"
  )

df_sim_completa <- rbind(
  df_sim_final,
  sim_total_sexo,
  sim_total_raca,
  sim_total_idade,
  sim_total_geral
) %>%
  select(
    regiao,
    ano,
    sexo,
    raca_cor,
    faixa_idade,
    causa_obito,
    obitos
  ) %>%
  arrange(
    regiao,
    ano,
    sexo,
    raca_cor,
    faixa_idade,
    causa_obito
  )


# ============================================================
# 6. JUNÇÃO ENTRE POPULAÇÃO E ÓBITOS
# ============================================================

# Une os óbitos à população utilizando as dimensões comuns.
# A população constitui o denominador das taxas de mortalidade.

df_pop_obitos <- merge(
  pop_final,
  df_sim_completa,
  by = c(
    "regiao",
    "ano",
    "sexo",
    "raca_cor",
    "faixa_idade"
  ),
  all.x = TRUE
)


# ============================================================
# 7. TAXAS DE MORTALIDADE
# ============================================================

# Calcula taxas de mortalidade por 100 mil habitantes.
df_tx_mortalidade <- df_pop_obitos %>%
  mutate(
    taxa = obitos / pop * 100000
  )


# ============================================================
# 8. PADRONIZAÇÃO POR IDADE
# ============================================================

# Utiliza como população padrão a população brasileira
# do Censo Demográfico de 2022.
#
# Para cada faixa etária é calculado o peso relativo na população
# padrão. Posteriormente, as taxas específicas por idade são
# multiplicadas por esses pesos e somadas, produzindo a taxa
# diretamente padronizada por idade.



# Populacao padrao censo 2022
pop_padrao <- pop |> 
  filter(regiao=="Brasil") |> 
  group_by(idade) |> 
  summarise(pop_pad=sum(populacao_2022),.groups="drop")


pop_padrao <- pop_padrao |> 
  mutate(faixa_idade = case_when(
    idade < 20 ~ "0–19 anos",
    idade < 30 ~ "Jovens (20–29)",
    idade < 60 ~ "Adultos (30–59)",
    idade >= 60 ~ "Idosos (60 anos e mais)",
    idade==999 ~ "Ign",
    T~"999"
  ),
  faixa_idade = factor(
    faixa_idade,
    levels = c(
      "0–19 anos",
      "Jovens (20–29)",
      "Adultos (30–59)",
      "Idosos (60 anos e mais)"
    )
  )
  )


pop_padrao_final <- pop_padrao |> 
  group_by(faixa_idade) |> 
  summarise(pop_pad=sum(pop_pad),.groups="drop") |> 
  mutate(coef=pop_pad/sum(pop_pad)) |> 
  select(-pop_pad)



# Calculando taxa padronizada

df_taxa_pad <- merge(df_tx_mortalidade,
                     pop_padrao_final,
                     by="faixa_idade")

df_taxa_pad_temp <- df_taxa_pad |> 
  mutate(tx_coef=taxa*coef)


df_taxa_pad_temp <- df_taxa_pad_temp |> 
  group_by(regiao,
           ano,
           sexo,
           raca_cor,
           causa_obito) |> 
  summarise(taxa=sum(tx_coef,na.rm=T),.groups="drop") |> 
  mutate(faixa_idade="Taxa ajustada por idade")


df_taxa_final <- bind_rows(df_tx_mortalidade,
                           df_taxa_pad_temp)

df_mortalidade_90_24 <- df_taxa_final |> 
  filter(is.na(causa_obito)==F,
         !raca_cor%in%c("Amarela",
                        "Indígena"))

table(df_mortalidade_90_24$faixa_idade)
## Validação visual
unique(df_taxa_final$faixa_idade)

df_mortalidade_90_24 %>%
  filter(
    regiao == "Brasil",
    faixa_idade == "Taxa ajustada por idade",
    raca_cor %in% c("Branca", "Preta", "Parda")
  ) %>%
  count(
    sexo,
    causa_obito,
    raca_cor,
    sort = TRUE
  )

df_grafico <- df_mortalidade_90_24 %>%
  filter(
    regiao == "Brasil",
    sexo == "Total",
    causa_obito == "Total",
    raca_cor %in% c("Branca", "Preta", "Parda"),
    faixa_idade %in% c("Total", "Taxa ajustada por idade")
  )


df_grafico <- df_taxa_final %>%
  filter(
    regiao == "Brasil",
    sexo == "Total",
    causa_obito == "Total",
    raca_cor %in% c("Branca", "Preta", "Parda"),
    faixa_idade %in% c("Total", "	Taxa ajustada por idade")
  ) %>%
  mutate(
    tipo_taxa = case_when(
      faixa_idade == "Total" ~ "Taxa bruta",
      faixa_idade == "Taxa ajustada por idade" ~ "Taxa ajustada por idade"
    ),
    
    tipo_taxa = factor(
      tipo_taxa,
      levels = c(
        "Taxa bruta",
        "Taxa ajustada por idade"
      )
    )
  )

fig_taxa_raca <- ggplot(
  df_grafico,
  aes(
    x = ano,
    y = taxa,
    color = raca_cor,
    group = raca_cor
  )
) +
  geom_line(
    linewidth = 1
  ) +
  geom_point(
    size = 2
  ) +
  
  facet_wrap(
    ~ tipo_taxa,
    ncol = 2,
    scales = "free_y"
  ) +
  
  scale_x_continuous(
    breaks = 2019:2024
  ) +
  
  scale_color_manual(
    values = c(
      "Branca" = "#46ac9b",
      "Preta"  = "#8B50A0",
      "Parda"  = "#E69F00"
    )
  ) +
  
  labs(
    x = "Ano",
    y = "Taxa de mortalidade por 100 mil habitantes",
    color = "Raça/cor",
    title = "Taxas de mortalidade segundo raça/cor",
    subtitle = "Brasil, 2019–2024"
  ) +
  
  theme_minimal(base_size = 12) +
  
  theme(
    panel.grid.minor = element_blank(),
    legend.position = "bottom",
    strip.text = element_text(face = "bold"),
    plot.title = element_text(face = "bold")
  )

fig_taxa_raca
