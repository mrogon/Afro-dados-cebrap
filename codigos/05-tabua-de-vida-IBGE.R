#####################################################
# Tábuas de vida IBGE Revisão 2024                  #
#####################################################

library(tidyverse)

options(scipen = 999)

rm(list = ls())

#-------------------------------------------------------------
# Carrega e organiza as tábuas de vida do IBGE
#-------------------------------------------------------------

# Caminho do arquivo das tábuas do IBGE:
caminho_arquivo <- "C:/Users/Marcos/OneDrive/PROJETOS/CEBRAP-RAÇA-COR/Dados/Outras/Projecoes_tabuas_mortalidadade_ibge_2024.xlsx"
# Leitura, ajuste do cabeçalho e conversão de tipos
ibge_lt <- read_excel(
  path = caminho_arquivo,
  sheet = "5) TÁBUAS DE MORTALIDADE",
  skip = 4
) %>%
  row_to_names(row_number = 1) %>%
  clean_names() %>%
  mutate(
    idade = as.numeric(idade),
    ano = as.integer(ano),
    cod = as.character(cod),
    # Nomes exatos gerados pelo clean_names(): nqx e ndx sem underscore
    across(c(n_mx, n_ax, nqx, lx, ndx, n_lx, sx, tx, ex), as.numeric)
  )

#---------------------------------------------------------------------
# transforma as tábuas de mortalidade do IBGE em grupos quinquenais 
# desde a idade 0 até 80+
#---------------------------------------------------------------------

ibge_lt_quinquenal_80 <- ibge_lt %>%
  group_by(ano, sexo, cod, sigla, local) %>%
  group_modify(~ {
    # Extração dos grupos-chave:
    r0  <- .x %>% filter(idade == 0)
    r1  <- .x %>% filter(idade == 1)
    r5  <- .x %>% filter(idade == 5)
    r80 <- .x %>% filter(idade == 80)
    # Grupos intermediários (5 a 75 anos):
    meio <- .x %>% filter(idade >= 5 & idade < 80)
    # Recalcula o grupo 0-4 (n = 5):
    d5_0 <- r0$ndx + r1$ndx
    l5_0 <- r0$n_lx + r1$n_lx
    q5_0 <- d5_0 / r0$lx
    m5_0 <- d5_0 / l5_0
    a5_0 <- (l5_0 - 5 * r5$lx) / d5_0
    s5_0 <- r5$n_lx / l5_0
    
    linha_0_4 <- tibble(
      idade              = 0,
      intervalo_de_idade = "5",
      n_mx               = m5_0,
      n_ax               = a5_0,
      nqx                = q5_0,
      lx                 = r0$lx,
      ndx                = d5_0,
      n_lx               = l5_0,
      sx                 = s5_0,
      tx                 = r0$tx,
      ex                 = r0$ex
    )
    # Fechamento terminal no grupo 80+:
    linha_80_plus <- tibble(
      idade              = 80,
      intervalo_de_idade = "+",
      n_mx               = r80$lx / r80$tx, # ou 1 / r80$ex
      n_ax               = r80$ex,
      nqx                = 1.0,
      lx                 = r80$lx,
      ndx                = r80$lx,
      n_lx               = r80$tx,
      sx                 = 0.0,
      tx                 = r80$tx,
      ex                 = r80$ex
    )
    # Combinar: 0-4 + faixas 5 a 75 + 80+
    bind_rows(linha_0_4, meio, linha_80_plus)
  }) %>%
  ungroup() %>%
  arrange(ano, local, sexo, idade)

# Filtra nas tábuas do IBGE as taxas de interesse:

this_ibge <- ibge_lt_quinquenal_80 %>%
  select(ano, sexo, sigla, idade, n_mx, ex) %>%
  filter(ano > 2018 & ano < 2025, sexo!='Ambos') %>%
  filter(sigla %in% c("BR", "CO", "ND", "NO", "SD", "SU"))


manter <- c("this_ibge")
rm(list = setdiff(ls(), manter))

save.image(file = "C:/Users/Marcos/OneDrive/PROJETOS/CEBRAP-RAÇA-COR/Dados/Outras/tabua_vida_ibge.RData")
