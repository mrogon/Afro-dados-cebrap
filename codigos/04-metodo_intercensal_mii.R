#########################################################################
# Tábuas de vida intercensitárias ajustadas pela reclassificação racial #
#########################################################################

library(tidyverse)
library(readxl)
library(tidyr)
library(purrr)

options(scipen = 999)

#------------------------------------------------------------------------------
# Carrega as bases de população e óbitos por raça/cor a a função do método ilt
#------------------------------------------------------------------------------

# Definir o caminho do arquivo
arquivo <- "G:/Meu Drive/Projeto_Indicadores_Saude_Populacao_Negra/DADOS/População/base_pop.csv"
# Ler a planilha somente com as informações necessárias
pop <- read.csv(arquivo, sep=",")
# Definir o caminho do arquivo
arquivo <- "G:/Meu Drive/Projeto_Indicadores_Saude_Populacao_Negra/DADOS/Óbitos/base_obitos.csv"
# Ler a planilha somente com as informações necessárias
obitos <- read.csv(arquivo, sep=",")

# Carrega a função do método iterativo intercensal:
source("G:/Meu Drive/Projeto_Indicadores_Saude_Populacao_Negra/CODIGOS/funcao-ilt.R")


#--------------------------------------------------------------------------------
# Prepara os dados por raça/cor para aplicar a função ilt no período 2010 a 2020
#--------------------------------------------------------------------------------

df <- left_join(pop, obitos, by=c('regiao', 'sexo', 'raca_cor', 'idade')) %>%
  select(regiao, sexo, raca_cor, idade, pop_2010, pop_2020, D)


#--------------------------------------------------------------------------------
# Registrando o método de impressão das saídas da função ilt:
#--------------------------------------------------------------------------------

print.ilt <- function(x, ...) {
  if (!is.null(x$Table_1)) {
    cat("/nTable 1. Census-based method/n")
    print(round(x$Table_1, 4))
  }
  
  if (!is.null(x$Table_2)) {
    cat("/nTable 2. Death-distribution method/n")
    print(round(x$Table_2, 4))
  }
  
  if (!is.null(x$Table_3)) {
    cat("/nTable 3. Death-distribution method with corrected growth rates (iterative method)/n")
    print(round(x$Table_3, 4))
  }
  
  if (!is.null(x$Table_4)) {
    cat("/nTable 4. Census-based method with corrected growth rates (iterative method)/n")
    print(round(x$Table_4, 4))
  }
  
  if (!is.null(x$Table_5)) {
    cat("/nTable 5. Difference and ratio btw. observed and projected populations/n")
    print(round(x$Table_5, 3))
    cat("Note: N(t2)proj uses survivorship ratios derived from Table 3./n")
  }
  
  invisible(x)
}


#--------------------------------------------------------------------------------
# Aplica a função para cada combinação de região, sexo e raça/cor
#--------------------------------------------------------------------------------

# Define as variáveis de estratificação:
grupos <- interaction(df$regiao, df$sexo, df$raca_cor, drop = TRUE, sep = "_")

# Divide o dataframe mantendo apenas as colunas que a função exige:
subsets_dados <- lapply(split(df, grupos), function(sub) {
  sub[, c("idade", "pop_2010", "pop_2020", "D")]
})

# Itera a função ilt sobre a lista de subsets:
resultados_lista <- lapply(names(subsets_dados), function(nome_grupo) {
  cat("/n######################################################################")
  cat("/n  PROCESSANDO:", nome_grupo)
  cat("/n######################################################################/n")
  
  res <- ilt(
    data        = subsets_dados[[nome_grupo]],
    interval    = 10,
    census      = FALSE,
    death       = TRUE,
    iterative   = TRUE,
    residual    = TRUE
  )
  
  return(res)
})

# Restaura os nomes na lista resultante
names(resultados_lista) <- names(subsets_dados)

# verificando o resultado para Homens brancos e pretos no Brasil
resultados_lista$Brasil_Homens_Branca
resultados_lista$Brasil_Homens_Preta


#--------------------------------------------------------------------------------
# Extraindo todos os resultados automaticamente de todos os estratos demográficos
#--------------------------------------------------------------------------------

## Table 2. Método de Distribuição dos óbitos:
DDM_consolidada <- map_dfr(names(resultados_lista), function(nome_grupo) {
  tabela <- resultados_lista[[nome_grupo]]$Table_2
  
  if (is.null(tabela)) return(NULL)
  
  tabela %>%
    rownames_to_column(var = "idade") %>%
    mutate(
      idade = as.numeric(idade),
      estrato = nome_grupo
    )
})

DDM_consolidada <- DDM_consolidada %>%
  tidyr::separate(estrato, into = c("regiao", "sexo", "raca_cor"), sep = "_")

DDM_consolidada <- DDM_consolidada %>% 
  select(regiao, sexo, raca_cor, idade, r, d, Ld, Td, ld, qd, ed)


## Table 3. Método iterativo intercensal:
ilt_consolidada <- map_dfr(names(resultados_lista), function(nome_grupo) {
  tabela <- resultados_lista[[nome_grupo]]$Table_3
  
  if (is.null(tabela)) return(NULL)
  
  tabela %>%
    rownames_to_column(var = "idade") %>%
    mutate(
      idade = as.numeric(idade),
      estrato = nome_grupo
    )
})

ilt_consolidada <- ilt_consolidada %>%
  tidyr::separate(estrato, into = c("regiao", "sexo", "raca_cor"), sep = "_")

ilt_consolidada <- ilt_consolidada %>% 
  select(regiao, sexo, raca_cor, idade, ri, di, Li, Ti, li, qi, ei)


## Table 5. Direrença entre pop observada e projetada:
Dif_consolidada <- map_dfr(names(resultados_lista), function(nome_grupo) {
  tabela <- resultados_lista[[nome_grupo]]$Table_5
  
  if (is.null(tabela)) return(NULL)
  
  tabela %>%
    rownames_to_column(var = "idade") %>%
    mutate(
      idade = as.numeric(idade),
      estrato = nome_grupo
    )
})

Dif_consolidada <- Dif_consolidada %>%
  tidyr::separate(estrato, into = c("regiao", "sexo", "raca_cor"), sep = "_")

Dif_consolidada <- Dif_consolidada %>% 
  select(regiao, sexo, raca_cor, idade, `N(t2)`, `N(t2)proj`, `N(t2)-N(t2)proj`, `N(t2)/N(t2)proj`)


# Big Datafrane com as tábuas intercensitárias estimadas pelo DDM e ilt

DDM_consolidada$metodo <- 'DDM'
ilt_consolidada$metodo <- 'ilt'

DDM_consolidada <- DDM_consolidada %>%
  rename(rx = r,
         dx = d,
         Lx = Ld,
         Tx = Td,
         lx = ld,
         qx = qd,
         ex = ed) %>%
  select(metodo, regiao, sexo, raca_cor, idade, rx, dx, Lx, Tx, lx, qx, ex)

ilt_consolidada <- ilt_consolidada %>%
  rename(rx = ri,
         dx = di,
         Lx = Li,
         Tx = Ti,
         lx = li,
         qx = qi,
         ex = ei) %>%
  select(metodo, regiao, sexo, raca_cor, idade, rx, dx, Lx, Tx, lx, qx, ex)

tv_intercensal <- rbind(DDM_consolidada, ilt_consolidada)


# Define os nomes dos objetos a serem mantidos na base:
manter <- c("pop", "obitos", "resultados_lista", "tv_intercensal", "Dif_consolidada")

#rm(list = setdiff(ls(), manter))

save.image(file = "C:/Users/Marcos/OneDrive/PROJETOS/CEBRAP-RAÇA-COR/Resultados/tv_intercensal.RData")


