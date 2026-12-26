# ==============================================================================
# PROJETO: INDICADORES PRIORITÁRIOS DE SAÚDE DA POPULAÇÃO NEGRA NO BRASIL
# OBJETIVO: Comparar Taxas de Mortalidade (2019–2024) segundo duas populações
#           expostas: População Bruta (sem reclassificação) vs. População
#           Ancorada (com ajuste de reclassificação racial ILT + IBGE 2024)
# ==============================================================================

library(tidyverse)
library(scales)

# Recria tempdir() caso o Windows tenha limpado a pasta temporária da sessão
if (!dir.exists(tempdir())) {
  dir.create(tempdir(), recursive = TRUE, showWarnings = FALSE)
}

options(scipen = 999)

# ------------------------------------------------------------------------------
# 1. DEFINIÇÃO DE CAMINHOS
# ------------------------------------------------------------------------------
caminho_renato_ancorada <- "C:/Users/kleyt/Downloads/df_taxas_finais_renato.csv"
caminho_pop_bruta       <- "G:/Meu Drive/Projeto_Indicadores_Saude_Populacao_Negra/DADOS/População/base_pop.csv"
pasta_resultados        <- "G:/Meu Drive/Projeto_Indicadores_Saude_Populacao_Negra/resultados"

if (!dir.exists(pasta_resultados)) {
  dir.create(pasta_resultados, recursive = TRUE, showWarnings = FALSE)
}

# ------------------------------------------------------------------------------
# 2. CARREGAR BASE ANCORADA DO RENATO E EXTRAIR OS ÓBITOS DO SIM
# ------------------------------------------------------------------------------
df_ancorada_raw <- read_csv(caminho_renato_ancorada, show_col_types = FALSE) %>%
  mutate(
    causa_obito = if_else(causa_obito == "Diabetes melitus", "Diabetes mellitus", causa_obito)
  )

faixas_4 <- c("0-19 anos", "Jovens (20-29)", "Adultos (30-59)", "Idosos (60 anos e mais)")

obitos_sim <- df_ancorada_raw %>%
  filter(
    regiao %in% c("Brasil", "Norte", "Nordeste", "Sudeste", "Sul", "Centro-Oeste"),
    ano %in% 2019:2024,
    sexo %in% c("Homens", "Mulheres", "Total"),
    raca_cor %in% c("Branca", "Parda", "Preta"),
    faixa_idade %in% faixas_4,
    !is.na(causa_obito),
    causa_obito != "Total"
  ) %>%
  select(regiao, ano, sexo, raca_cor, faixa_idade, causa_obito, obitos) %>%
  complete(
    nesting(regiao, ano, sexo, raca_cor, causa_obito),
    faixa_idade = faixas_4,
    fill = list(obitos = 0)
  )

# ------------------------------------------------------------------------------
# 3. CARREGAR E TRANSFORMAR A POPULAÇÃO BRUTA (FORMATO WIDE -> LONG + 4 FAIXAS)
# ------------------------------------------------------------------------------
primeira_linha <- readLines(caminho_pop_bruta, n = 1, encoding = "UTF-8")
sep_pop <- if (str_count(primeira_linha, ";") > str_count(primeira_linha, ",")) ";" else ","

pop_bruta_raw <- read_delim(caminho_pop_bruta, delim = sep_pop, show_col_types = FALSE)

pop_bruta_base <- pop_bruta_raw %>%
  select(regiao, sexo, raca_cor, idade, pop_2019, pop_2020, pop_2021, pop_2022, pop_2023, pop_2024) %>%
  pivot_longer(
    cols = starts_with("pop_20"),
    names_to = "ano",
    names_prefix = "pop_",
    values_to = "pop_bruta"
  ) %>%
  mutate(
    ano = as.integer(ano),
    pop_bruta = as.numeric(pop_bruta),
    # Extrai a idade inicial (funciona tanto para idade simples 0, 1, 2... quanto faixas "0-4", "80+")
    idade_num = readr::parse_number(as.character(idade)),
    faixa_idade = case_when(
      idade_num < 20 ~ "0-19 anos",
      idade_num < 30 ~ "Jovens (20-29)",
      idade_num < 60 ~ "Adultos (30-59)",
      idade_num >= 60 ~ "Idosos (60 anos e mais)",
      TRUE ~ NA_character_
    ),
    sexo = case_when(
      str_detect(tolower(sexo), "^hom|^masc") ~ "Homens",
      str_detect(tolower(sexo), "^mul|^fem")  ~ "Mulheres",
      str_detect(tolower(sexo), "^tot")       ~ "Total",
      TRUE ~ as.character(sexo)
    ),
    raca_cor = str_to_title(trimws(as.character(raca_cor)))
  ) %>%
  filter(
    raca_cor %in% c("Branca", "Parda", "Preta"),
    faixa_idade %in% faixas_4,
    ano %in% 2019:2024
  ) %>%
  group_by(regiao, ano, sexo, raca_cor, faixa_idade) %>%
  summarise(pop_bruta = sum(pop_bruta, na.rm = TRUE), .groups = "drop")

# Adicionar Brasil (soma das 5 macrorregiões) caso não esteja na base bruta
if (!"Brasil" %in% pop_bruta_base$regiao) {
  pop_br <- pop_bruta_base %>%
    filter(regiao %in% c("Norte", "Nordeste", "Sudeste", "Sul", "Centro-Oeste")) %>%
    group_by(ano, sexo, raca_cor, faixa_idade) %>%
    summarise(pop_bruta = sum(pop_bruta, na.rm = TRUE), .groups = "drop") %>%
    mutate(regiao = "Brasil")
  pop_bruta_base <- bind_rows(pop_bruta_base, pop_br)
}

# Adicionar sexo == "Total" (Homens + Mulheres) caso não esteja na base bruta
if (!"Total" %in% pop_bruta_base$sexo) {
  pop_sex_tot <- pop_bruta_base %>%
    filter(sexo %in% c("Homens", "Mulheres")) %>%
    group_by(regiao, ano, raca_cor, faixa_idade) %>%
    summarise(pop_bruta = sum(pop_bruta, na.rm = TRUE), .groups = "drop") %>%
    mutate(sexo = "Total")
  pop_bruta_base <- bind_rows(pop_bruta_base, pop_sex_tot)
}

pop_bruta_clean <- pop_bruta_base %>%
  group_by(regiao, ano, sexo, raca_cor, faixa_idade) %>%
  summarise(pop_bruta = sum(pop_bruta, na.rm = TRUE), .groups = "drop")

# ------------------------------------------------------------------------------
# 4. CALCULAR TAXAS COM POPULAÇÃO BRUTA (ESPECÍFICAS, BRUTA TOTAL E PADRONIZADA)
# ------------------------------------------------------------------------------
pop_padrao_bruta <- pop_bruta_clean %>%
  filter(regiao == "Brasil", ano == 2022, sexo == "Total") %>%
  group_by(faixa_idade) %>%
  summarise(pop_pad = sum(pop_bruta, na.rm = TRUE), .groups = "drop") %>%
  mutate(coef = pop_pad / sum(pop_pad)) %>%
  select(faixa_idade, coef)

tx_bruta_especifica <- obitos_sim %>%
  inner_join(pop_bruta_clean, by = c("regiao", "ano", "sexo", "raca_cor", "faixa_idade")) %>%
  mutate(taxa_pop_bruta = (obitos / pop_bruta) * 100000)

tx_bruta_total <- tx_bruta_especifica %>%
  group_by(regiao, ano, sexo, raca_cor, causa_obito) %>%
  summarise(
    obitos = sum(obitos, na.rm = TRUE),
    pop_bruta = sum(pop_bruta, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    faixa_idade = "Total",
    taxa_pop_bruta = (obitos / pop_bruta) * 100000
  )

tx_bruta_padronizada <- tx_bruta_especifica %>%
  inner_join(pop_padrao_bruta, by = "faixa_idade") %>%
  group_by(regiao, ano, sexo, raca_cor, causa_obito) %>%
  summarise(
    obitos = sum(obitos, na.rm = TRUE),
    pop_bruta = NA_real_,
    taxa_pop_bruta = sum(taxa_pop_bruta * coef, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(faixa_idade = "Taxa ajustada por idade")

df_cenario_bruta <- bind_rows(tx_bruta_especifica, tx_bruta_total, tx_bruta_padronizada)

# ------------------------------------------------------------------------------
# 5. RECALCULAR TAXA AJUSTADA ANCORADA SEM ZEROS ESTRUTURAIS E UNIR OS DOIS CENÁRIOS
# ------------------------------------------------------------------------------
pop_padrao_ancorada <- df_ancorada_raw %>%
  filter(regiao == "Brasil", ano == 2022, sexo == "Total",
         raca_cor %in% c("Branca", "Parda", "Preta"),
         faixa_idade %in% faixas_4, causa_obito == "Total") %>%
  group_by(faixa_idade) %>%
  summarise(pop_pad = sum(pop, na.rm = TRUE), .groups = "drop") %>%
  mutate(coef = pop_pad / sum(pop_pad)) %>%
  select(faixa_idade, coef)

tx_anc_especifica <- df_ancorada_raw %>%
  filter(
    raca_cor %in% c("Branca", "Parda", "Preta"),
    faixa_idade %in% faixas_4,
    !is.na(causa_obito),
    causa_obito != "Total"
  ) %>%
  select(regiao, ano, sexo, raca_cor, faixa_idade, causa_obito, pop_ancorada = pop, obitos) %>%
  complete(
    nesting(regiao, ano, sexo, raca_cor, causa_obito),
    faixa_idade = faixas_4,
    fill = list(obitos = 0)
  ) %>%
  group_by(regiao, ano, sexo, raca_cor, faixa_idade) %>%
  fill(pop_ancorada, .direction = "downup") %>%
  ungroup() %>%
  mutate(taxa_pop_ancorada = (obitos / pop_ancorada) * 100000)

tx_anc_total <- tx_anc_especifica %>%
  group_by(regiao, ano, sexo, raca_cor, causa_obito) %>%
  summarise(
    obitos = sum(obitos, na.rm = TRUE),
    pop_ancorada = sum(pop_ancorada, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    faixa_idade = "Total",
    taxa_pop_ancorada = (obitos / pop_ancorada) * 100000
  )

tx_anc_padronizada <- tx_anc_especifica %>%
  inner_join(pop_padrao_ancorada, by = "faixa_idade") %>%
  group_by(regiao, ano, sexo, raca_cor, causa_obito) %>%
  summarise(
    obitos = sum(obitos, na.rm = TRUE),
    pop_ancorada = NA_real_,
    taxa_pop_ancorada = sum(taxa_pop_ancorada * coef, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(faixa_idade = "Taxa ajustada por idade")

df_cenario_ancorada <- bind_rows(tx_anc_especifica, tx_anc_total, tx_anc_padronizada)

# Junção lado a lado: População Bruta vs. População Ancorada
base_comparativa <- inner_join(
  df_cenario_bruta,
  df_cenario_ancorada %>% select(-obitos),
  by = c("regiao", "ano", "sexo", "raca_cor", "faixa_idade", "causa_obito")
) %>%
  mutate(
    dif_pop_abs  = pop_ancorada - pop_bruta,
    dif_pop_pct  = round((dif_pop_abs / pop_bruta) * 100, 2),
    dif_taxa_abs = taxa_pop_ancorada - taxa_pop_bruta,
    dif_taxa_pct = round((dif_taxa_abs / taxa_pop_bruta) * 100, 2)
  )

# Salvar base consolidada em CSV local + Google Drive
arq_csv_local <- file.path("C:/Users/kleyt/Downloads", "comparacao_taxas_bruta_vs_ancorada_2019_2024.csv")
arq_csv_drive <- file.path(pasta_resultados, "comparacao_taxas_bruta_vs_ancorada_2019_2024.csv")

write_csv2(base_comparativa, arq_csv_local)
file.copy(arq_csv_local, arq_csv_drive, overwrite = TRUE)

# ------------------------------------------------------------------------------
# 6. GERAR FIGURAS COMPARATIVAS (BRUTA vs. ANCORADA) PARA O PROF. MARCOS
# ------------------------------------------------------------------------------
paleta_raca <- c(
  "Branca" = "#46ac9b",
  "Preta"  = "#8B50A0",
  "Parda"  = "#E69F00"
)

fonte_padrao <- "Fonte: SIM/DATASUS e Projeções Populacionais (Projeto CEBRAP/MS)."

dados_figuras <- base_comparativa %>%
  filter(
    faixa_idade == "Taxa ajustada por idade",
    causa_obito %in% c(
      "Doenças do aparelho circulatório",
      "Neoplasia",
      "Causas externas",
      "Doenças Infecciosas",
      "Diabetes mellitus",
      "Covid-19"
    )
  ) %>%
  pivot_longer(
    cols = c(taxa_pop_bruta, taxa_pop_ancorada),
    names_to = "cenario_pop",
    values_to = "taxa_padronizada"
  ) %>%
  mutate(
    cenario_pop = recode(
      cenario_pop,
      "taxa_pop_bruta"    = "População Bruta (Sem Reclassificação)",
      "taxa_pop_ancorada" = "População Ancorada (Com Reclassificação)"
    ),
    cenario_pop = factor(
      cenario_pop,
      levels = c("População Bruta (Sem Reclassificação)", "População Ancorada (Com Reclassificação)")
    )
  )

# FIGURA 1: Brasil - Total (Ambos os Sexos)
fig1_brasil_total <- dados_figuras %>%
  filter(regiao == "Brasil", sexo == "Total") %>%
  ggplot(aes(x = ano, y = taxa_padronizada, color = raca_cor, linetype = cenario_pop, shape = cenario_pop)) +
  geom_line(linewidth = 0.95) +
  geom_point(size = 2.2) +
  facet_wrap(~ causa_obito, ncol = 2, scales = "free_y") +
  scale_x_continuous(breaks = 2019:2024) +
  scale_color_manual(values = paleta_raca) +
  scale_linetype_manual(values = c("dashed", "solid")) +
  scale_shape_manual(values = c(1, 16)) +
  labs(
    title = "Taxas de Mortalidade Padronizadas por Idade: População Bruta vs. Ancorada",
    subtitle = "Brasil, Ambos os Sexos, 2019–2024 (por 100 mil habitantes)",
    x = "Ano",
    y = "Taxa padronizada por 100 mil hab.",
    color = "Raça/cor",
    linetype = "Denominador Populacional",
    shape = "Denominador Populacional",
    caption = fonte_padrao
  ) +
  theme_minimal(base_size = 11) +
  theme(
    legend.position = "bottom",
    legend.box = "vertical",
    panel.grid.minor = element_blank(),
    strip.text = element_text(face = "bold", size = 10),
    plot.title = element_text(face = "bold", size = 13),
    plot.caption = element_text(hjust = 0, size = 9, color = "gray35")
  )

# FIGURA 2: Brasil - Por Sexo (Homens vs. Mulheres)
fig2_brasil_sexo <- dados_figuras %>%
  filter(
    regiao == "Brasil",
    sexo %in% c("Homens", "Mulheres"),
    causa_obito %in% c("Doenças do aparelho circulatório", "Neoplasia", "Causas externas", "Diabetes mellitus")
  ) %>%
  ggplot(aes(x = ano, y = taxa_padronizada, color = raca_cor, linetype = cenario_pop, shape = cenario_pop)) +
  geom_line(linewidth = 0.9) +
  geom_point(size = 1.8) +
  facet_grid(causa_obito ~ sexo, scales = "free_y") +
  scale_x_continuous(breaks = 2019:2024) +
  scale_color_manual(values = paleta_raca) +
  scale_linetype_manual(values = c("dashed", "solid")) +
  scale_shape_manual(values = c(1, 16)) +
  labs(
    title = "Impacto da Reclassificação Racial nas Taxas Padronizadas por Sexo",
    subtitle = "Brasil, Homens e Mulheres, 2019–2024 (Linha tracejada = Pop. Bruta | Linha contínua = Pop. Ancorada)",
    x = "Ano",
    y = "Taxa padronizada por 100 mil hab.",
    color = "Raça/cor",
    linetype = "Denominador Populacional",
    shape = "Denominador Populacional",
    caption = fonte_padrao
  ) +
  theme_minimal(base_size = 11) +
  theme(
    legend.position = "bottom",
    legend.box = "vertical",
    panel.grid.minor = element_blank(),
    strip.text = element_text(face = "bold"),
    plot.title = element_text(face = "bold", size = 13),
    plot.caption = element_text(hjust = 0, size = 9, color = "gray35")
  )

# FIGURA 3: Variação Percentual (%) na Taxa Padronizada (Ancorada vs. Bruta) em 2022
dados_fig3 <- base_comparativa %>%
  filter(
    regiao == "Brasil",
    ano == 2022,
    sexo %in% c("Homens", "Mulheres"),
    faixa_idade == "Taxa ajustada por idade",
    causa_obito %in% c("Doenças do aparelho circulatório", "Neoplasia", "Causas externas", "Diabetes mellitus", "Doenças Infecciosas")
  )

fig3_variacao_pct <- dados_fig3 %>%
  ggplot(aes(x = causa_obito, y = dif_taxa_pct, fill = raca_cor)) +
  geom_col(position = position_dodge(width = 0.75), width = 0.65) +
  geom_hline(yintercept = 0, color = "gray30", linewidth = 0.6) +
  geom_text(
    aes(
      label = paste0(ifelse(dif_taxa_pct > 0, "+", ""), dif_taxa_pct, "%"),
      hjust = ifelse(dif_taxa_pct >= 0, -0.15, 1.15)
    ),
    position = position_dodge(width = 0.75),
    size = 3.1
  ) +
  facet_wrap(~ sexo) +
  coord_flip() +
  scale_y_continuous(expand = expansion(mult = c(0.18, 0.18))) +
  scale_fill_manual(values = paleta_raca) +
  labs(
    title = "Variação Percentual (%) na Taxa Ajustada após Reclassificação Racial",
    subtitle = "Brasil, 2022 — Diferença relativa [(Taxa Ancorada − Taxa Bruta) / Taxa Bruta]",
    x = NULL,
    y = "Variação percentual na taxa (%)",
    fill = "Raça/cor",
    caption = fonte_padrao
  ) +
  theme_minimal(base_size = 11) +
  theme(
    legend.position = "bottom",
    panel.grid.minor = element_blank(),
    strip.text = element_text(face = "bold"),
    plot.title = element_text(face = "bold", size = 12.5),
    plot.caption = element_text(hjust = 0, size = 9, color = "gray35")
  )

# 7. SALVAR FIGURAS EM ALTA RESOLUÇÃO (LOCAL + GOOGLE DRIVE)
salvar_figura <- function(plot_obj, nome_png, largura = 11, altura = 7.5) {
  arq_loc <- file.path("C:/Users/kleyt/Downloads", nome_png)
  arq_drv <- file.path(pasta_resultados, nome_png)
  ggsave(arq_loc, plot = plot_obj, width = largura, height = altura, dpi = 300, bg = "white")
  file.copy(arq_loc, arq_drv, overwrite = TRUE)
}

salvar_figura(fig1_brasil_total, "Fig1_Comparacao_Taxas_Bruta_vs_Ancorada_Brasil_Total.png", 11, 8)
salvar_figura(fig2_brasil_sexo,  "Fig2_Comparacao_Taxas_Bruta_vs_Ancorada_Por_Sexo.png", 11, 8.5)
salvar_figura(fig3_variacao_pct, "Fig3_Variacao_Percentual_Reclassificacao_2022.png", 11, 6.5)

message("✅ PROCESSAMENTO CONCLUÍDO COM SUCESSO!")
message("📁 Base comparativa salva em: ", arq_csv_drive)
message("🖼️ Figuras PNG salvas em: ", pasta_resultados)