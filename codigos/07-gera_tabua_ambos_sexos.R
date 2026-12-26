library(tidyverse)

# 1. Configurar o caminho do projeto no Drive
caminho_projeto <- "G:/Meu Drive/Projeto_Indicadores_Saude_Populacao_Negra"

# 2. Carregar os resultados salvos pelo Script 6
load(file.path(caminho_projeto, "resultados", "tv_metodo3.RData"))

# 3. Função para reconstruir a tábua a partir da taxa central (nMx)
recalcular_tabua <- function(df) {
  df %>%
    group_by(ano, regiao, sexo, raca_cor) %>%
    arrange(idade, .by_group = TRUE) %>%
    mutate(
      n = lead(idade) - idade,
      n = ifelse(is.na(n), 1 / nMx_novo, n),
      
      ax = ifelse(idade == 0, 0.07 + 1.7 * nMx_novo, n / 2),
      ax = ifelse(idade >= 80, 1 / nMx_novo, ax),
      
      nqx_calc = ifelse(idade >= 80, 1.0, (n * nMx_novo) / (1 + (n - ax) * nMx_novo)),
      nqx_calc = pmin(pmax(nqx_calc, 0), 1),
      
      px_calc = 1 - nqx_calc,
      lx_calc = cumprod(c(1, px_calc[-n()])),
      ndx_calc = lx_calc * nqx_calc,
      
      nLx_calc = ifelse(idade >= 80, lx_calc / nMx_novo, (lx_calc - ndx_calc) * n + ax * ndx_calc),
      Tx_calc  = rev(cumsum(rev(nLx_calc))),
      
      ex_calc  = Tx_calc / lx_calc
    ) %>%
    ungroup()
}

# 4. Função com Ponderação Demográfica Pela População Estacionária (sum(ndx) / sum(nLx))
gerar_ambos_sexos <- function(df_tabuas) {
  
  ambos_nMx <- df_tabuas %>%
    filter(sexo %in% c("Homens", "Mulheres")) %>%
    group_by(ano, regiao, raca_cor, idade) %>%
    summarise(
      # Ponderação pela população estacionária da tábua
      nMx_novo = sum(ndx, na.rm = TRUE) / sum(nLx, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(sexo = "Ambos")
  
  ambos_tabua <- recalcular_tabua(ambos_nMx) %>%
    select(
      ano, regiao, sexo, raca_cor, idade,
      nMx = nMx_novo, nqx = nqx_calc, lx = lx_calc,
      ndx = ndx_calc, nLx = nLx_calc, Tx = Tx_calc, ex = ex_calc
    )
  
  bind_rows(df_tabuas, ambos_tabua) %>%
    arrange(ano, regiao, raca_cor, sexo, idade)
}

# 5. Executar a combinação sobre a base tv_final_reduzida
tv_completa_com_ambos <- gerar_ambos_sexos(tv_final_reduzida)

# 6. Salvar as novas bases consolidadas
saveRDS(
  tv_completa_com_ambos,
  file.path(caminho_projeto, "resultados", "tv_metodo3_com_ambos.rds")
)

write.csv(
  tv_completa_com_ambos,
  file.path(caminho_projeto, "resultados", "tv_metodo3_com_ambos.csv"),
  row.names = FALSE
)

# 7. Validação da regra: Homens <= Ambos <= Mulheres
validacao <- tv_completa_com_ambos %>%
  filter(idade == 0) %>%
  select(ano, regiao, raca_cor, sexo, ex) %>%
  pivot_wider(names_from = sexo, values_from = ex) %>%
  mutate(valido = (Ambos >= Homens & Ambos <= Mulheres))

print(validacao, n = 30)
