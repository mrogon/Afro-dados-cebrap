# ==============================================================================
# PROJETO CEBRAP - INDICADORES DE SAÚDE DA POPULAÇÃO NEGRA
# Download, Cálculo e Figuras — Incidência de Tuberculose
# Período: 2019–2024 | Fonte: SINAN-TUBERCULOSE + População Ancorada
# ==============================================================================
library(microdatasus)
library(tidyverse)
library(ggplot2)

options(scipen = 999)

# ------------------------------------------------------------------------------
# 1. CAMINHOS E PARÂMETROS
# ------------------------------------------------------------------------------
pasta_base      <- "G:/Meu Drive/Projeto_Indicadores_Saude_Populacao_Negra"
caminho_pop_anc <- file.path(pasta_base, "DADOS", "População", "base_pop_ancorada_racacor.csv")
pasta_anos      <- file.path(pasta_base, "resultados", "sinan_tb_anos")
pasta_saida     <- file.path(pasta_base, "resultados")
pasta_figuras   <- file.path(pasta_saida, "figuras_tuberculose")
arq_final       <- file.path(pasta_saida, "incidencia_tuberculose_sinan_2019_2024.csv")

dir.create(pasta_anos, recursive = TRUE, showWarnings = FALSE)
dir.create(pasta_saida, recursive = TRUE, showWarnings = FALSE)
dir.create(pasta_figuras, recursive = TRUE, showWarnings = FALSE)

anos_alvo       <- 2019:2024
max_tentativas  <- 6      # tentativas por ano em caso de erro/timeout
espera_segundos <- 5      # pausa entre tentativas
timeout_seg     <- 600    # timeout por chamada de fetch_datasus()

faixas_ord <- c("0-19 anos", "Jovens (20-29)", "Adultos (30-59)", "Idosos (60 anos e mais)")

# ------------------------------------------------------------------------------
# 2. DOWNLOAD INCREMENTAL COM RETENTATIVAS E TOLERÂNCIA A FALHAS
# ------------------------------------------------------------------------------
anos_com_falha <- integer(0)

for (ano in anos_alvo) {
  arq_ano <- file.path(pasta_anos, sprintf("tb_proc_%d.rds", ano))
  
  # Pula anos que já existem em disco
  if (file.exists(arq_ano)) {
    message(sprintf("⏭️  Ano %d já salvo (%s). Pulando download...", ano, basename(arq_ano)))
    next
  }
  
  baixado_ok <- FALSE
  
  for (tentativa in seq_len(max_tentativas)) {
    message(sprintf("🔄 Baixando SINAN-TUBERCULOSE | Ano %d | Tentativa %d/%d...",
                    ano, tentativa, max_tentativas))
    
    res_download <- tryCatch(
      {
        fetch_datasus(
          year_start = ano,
          year_end = ano,
          information_system = "SINAN-TUBERCULOSE",
          timeout = timeout_seg,
          stop_on_error = FALSE,
          quiet = FALSE
        )
      },
      error = function(e) {
        message(sprintf("   ❌ Erro na tentativa %d do ano %d: %s",
                        tentativa, ano, conditionMessage(e)))
        NULL
      }
    )
    
    if (!is.null(res_download) && nrow(res_download) > 0) {
      res_proc <- tryCatch(
        process_sinan(res_download),
        error = function(e) {
          warning(sprintf("   ⚠️ process_sinan() falhou no ano %d: %s. Salvando bruto.",
                          ano, conditionMessage(e)))
          res_download
        }
      )
      
      saveRDS(res_proc, arq_ano)
      message(sprintf("✅ Ano %d salvo (%d registros).", ano, nrow(res_proc)))
      baixado_ok <- TRUE
      break
    } else {
      message(sprintf("   ⚠️ Sem retorno válido para o ano %d na tentativa %d.", ano, tentativa))
      if (tentativa < max_tentativas) {
        Sys.sleep(espera_segundos)
      }
    }
  }
  
  if (!baixado_ok) {
    anos_com_falha <- c(anos_com_falha, ano)
    message(sprintf("⏭️  Ignorando ano %d após %d tentativas e seguindo...", ano, max_tentativas))
  }
}

# ------------------------------------------------------------------------------
# 3. CONFERÊNCIA E EMPILHAMENTO DOS ANOS DISPONÍVEIS (2019–2024)
# ------------------------------------------------------------------------------
todos_rds <- list.files(pasta_anos, pattern = "^tb_proc_\\d{4}\\.rds$", full.names = TRUE)
anos_rds  <- as.integer(str_extract(basename(todos_rds), "\\d{4}"))

idx_alvo          <- anos_rds %in% anos_alvo
arquivos_baixados <- todos_rds[idx_alvo]
anos_disponiveis  <- sort(anos_rds[idx_alvo])
anos_ausentes     <- setdiff(anos_alvo, anos_disponiveis)

message("\n==================== RESUMO DO PERÍODO (2019–2024) ====================")
message("Anos carregados: ",
        if (length(anos_disponiveis) > 0) paste(anos_disponiveis, collapse = ", ") else "nenhum")
message("Anos ausentes:   ",
        if (length(anos_ausentes) > 0) paste(anos_ausentes, collapse = ", ") else "nenhum")
message("=========================================================================\n")

if (length(arquivos_baixados) == 0) {
  stop("Nenhum arquivo anual de 2019–2024 disponível em: ", pasta_anos)
}

tb_empilhado <- map_dfr(arquivos_baixados, readRDS)
print(table(tb_empilhado$TRATAMENTO, useNA = "ifany"))
if ("SITUA_ENCE" %in% names(tb_empilhado)) {
  print(table(tb_empilhado$SITUA_ENCE, useNA = "ifany"))
}

# ------------------------------------------------------------------------------
# 4. FILTROS (TRATAMENTO %in% c(1, 4, 6) E !SITUA_ENCE %in% 6) E HARMONIZAÇÃO
# ------------------------------------------------------------------------------
situa_ence_vec <- if ("SITUA_ENCE" %in% names(tb_empilhado)) {
  as.character(tb_empilhado$SITUA_ENCE)
} else {
  rep(NA_character_, nrow(tb_empilhado))
}

tb_limpo <- tb_empilhado %>%
  mutate(
    .situa_ence_raw = situa_ence_vec,
    ano_raw = as.character(NU_ANO),
    ano = suppressWarnings(as.integer(if_else(
      str_detect(ano_raw, "^\\d{4}-\\d{2}-\\d{2}"),
      str_sub(ano_raw, 1, 4),
      str_extract(ano_raw, "\\d{4}")
    ))),
    
    # TRATAMENTO %in% c(1, 4, 6) e !SITUA_ENCE %in% 6
    trat_num  = suppressWarnings(as.integer(str_extract(trimws(as.character(TRATAMENTO)), "\\d+"))),
    trat_val  = str_to_lower(str_squish(as.character(TRATAMENTO))),
    trat_ok   = trat_num %in% c(1L, 4L, 6L) |
      trat_val %in% c("1", "01", "caso novo", "casos novos",
                      "4", "04", "transferencia", "transferência",
                      "6", "06", "pos-obito", "pós-óbito", "pos obito", "pós óbito"),
    
    ence_num  = suppressWarnings(as.integer(str_extract(trimws(.situa_ence_raw), "\\d+"))),
    ence_val  = str_to_lower(str_squish(.situa_ence_raw)),
    mudanca_diag = (!is.na(ence_num) & ence_num == 6L) |
      str_detect(ence_val, "mudan.*diagn"),
    filtro_epidemiologico_ok = trat_ok & !mudanca_diag,
    
    cod_uf = if_else(
      !is.na(ID_MN_RESI) & nchar(trimws(as.character(ID_MN_RESI))) >= 2,
      str_sub(trimws(as.character(ID_MN_RESI)), 1, 2),
      trimws(as.character(SG_UF))
    ),
    regiao = case_when(
      cod_uf %in% c("11", "12", "13", "14", "15", "16", "17", "RO", "AC", "AM", "RR", "PA", "AP", "TO") ~ "Norte",
      cod_uf %in% c("21", "22", "23", "24", "25", "26", "27", "28", "29", "MA", "PI", "CE", "RN", "PB", "PE", "AL", "SE", "BA") ~ "Nordeste",
      cod_uf %in% c("31", "32", "33", "35", "MG", "ES", "RJ", "SP") ~ "Sudeste",
      cod_uf %in% c("41", "42", "43", "PR", "SC", "RS") ~ "Sul",
      cod_uf %in% c("50", "51", "52", "53", "MS", "MT", "GO", "DF") ~ "Centro-Oeste",
      TRUE ~ NA_character_
    ),
    
    sexo_val = str_to_lower(str_squish(as.character(CS_SEXO))),
    sexo = case_when(
      sexo_val %in% c("1", "m", "masculino", "homens") ~ "Homens",
      sexo_val %in% c("2", "f", "feminino", "mulheres") ~ "Mulheres",
      TRUE ~ NA_character_
    ),
    
    raca_val = str_to_lower(str_squish(as.character(CS_RACA))),
    raca_cor = case_when(
      raca_val %in% c("1", "branca")   ~ "Branca",
      raca_val %in% c("2", "preta")    ~ "Preta",
      raca_val %in% c("3", "amarela")  ~ "Amarela",
      raca_val %in% c("4", "parda")    ~ "Parda",
      raca_val %in% c("5", "indígena", "indigena") ~ "Indígena",
      TRUE ~ "Ignorada"
    ),
    
    idade_num = suppressWarnings(as.numeric(as.character(NU_IDADE_N))),
    idade_anos = case_when(
      idade_num >= 4000 & idade_num < 5000 ~ idade_num - 4000,
      idade_num >= 1000 & idade_num < 4000 ~ 0,
      idade_num >= 0 & idade_num <= 120    ~ idade_num,
      TRUE ~ NA_real_
    ),
    faixa_idade = case_when(
      idade_anos < 20  ~ "0-19 anos",
      idade_anos < 30  ~ "Jovens (20-29)",
      idade_anos < 60  ~ "Adultos (30-59)",
      idade_anos >= 60 ~ "Idosos (60 anos e mais)",
      TRUE ~ NA_character_
    )
  ) %>%
  filter(
    filtro_epidemiologico_ok,
    ano %in% anos_disponiveis,
    !is.na(regiao),
    !is.na(sexo),
    !is.na(faixa_idade)
  )

message("Total de casos válidos após filtros (TRATAMENTO in c(1,4,6) & SITUA_ENCE != 6): ",
        nrow(tb_limpo))

# ------------------------------------------------------------------------------
# 5. AGREGAÇÃO DE CASOS (REGIÕES, BRASIL, SEXO TOTAL E TODAS AS RAÇAS)
# ------------------------------------------------------------------------------
casos_base <- tb_limpo %>%
  group_by(regiao, ano, sexo, raca_cor, faixa_idade) %>%
  summarise(casos_novos = n(), .groups = "drop")

casos_br <- casos_base %>%
  group_by(ano, sexo, raca_cor, faixa_idade) %>%
  summarise(casos_novos = sum(casos_novos), .groups = "drop") %>%
  mutate(regiao = "Brasil")

casos_reg <- bind_rows(casos_base, casos_br)

casos_sex <- bind_rows(
  casos_reg,
  casos_reg %>%
    group_by(regiao, ano, raca_cor, faixa_idade) %>%
    summarise(casos_novos = sum(casos_novos), .groups = "drop") %>%
    mutate(sexo = "Total")
)

casos_completos <- bind_rows(
  casos_sex,
  casos_sex %>%
    group_by(regiao, ano, sexo, faixa_idade) %>%
    summarise(casos_novos = sum(casos_novos), .groups = "drop") %>%
    mutate(raca_cor = "Todas as raças")
) %>%
  complete(
    nesting(regiao, ano, sexo, raca_cor),
    faixa_idade = faixas_ord,
    fill = list(casos_novos = 0)
  )

# ------------------------------------------------------------------------------
# 6. POPULAÇÃO ANCORADA (`pop_ancorada`) E CÁLCULO DAS TAXAS
# ------------------------------------------------------------------------------
pop_raw <- read_csv2(caminho_pop_anc, show_col_types = FALSE)

pop_anc <- pop_raw %>%
  mutate(
    ano = as.integer(ano),
    pop = as.numeric(str_replace_all(as.character(pop_ancorada), ",", ".")),
    faixa_idade = str_squish(as.character(faixa_idade)),
    sexo = case_when(
      str_detect(str_to_lower(as.character(sexo)), "^hom|^masc|^1$") ~ "Homens",
      str_detect(str_to_lower(as.character(sexo)), "^mul|^fem|^2$")  ~ "Mulheres",
      str_detect(str_to_lower(as.character(sexo)), "^tot")            ~ "Total",
      TRUE ~ str_to_sentence(trimws(as.character(sexo)))
    ),
    raca_cor = str_to_title(trimws(as.character(raca_cor)))
  ) %>%
  filter(faixa_idade %in% faixas_ord, ano %in% anos_disponiveis) %>%
  group_by(regiao, ano, sexo, raca_cor, faixa_idade) %>%
  summarise(pop = sum(pop, na.rm = TRUE), .groups = "drop")

pop_com_sexo_total <- bind_rows(
  pop_anc,
  pop_anc %>%
    group_by(regiao, ano, raca_cor, faixa_idade) %>%
    summarise(pop = sum(pop, na.rm = TRUE), .groups = "drop") %>%
    mutate(sexo = "Total")
)

pop_final <- bind_rows(
  pop_com_sexo_total,
  pop_com_sexo_total %>%
    group_by(regiao, ano, sexo, faixa_idade) %>%
    summarise(pop = sum(pop, na.rm = TRUE), .groups = "drop") %>%
    mutate(raca_cor = "Todas as raças")
)

df_inc_especifica <- casos_completos %>%
  inner_join(pop_final, by = c("regiao", "ano", "sexo", "raca_cor", "faixa_idade")) %>%
  mutate(
    indicador = "Taxa de incidência de tuberculose (por 100 mil hab.)",
    taxa_incidencia = (casos_novos / pop) * 100000
  )

pop_padrao_2022 <- pop_final %>%
  filter(regiao == "Brasil", ano == 2022, sexo == "Total", raca_cor == "Todas as raças") %>%
  mutate(coef = pop / sum(pop)) %>%
  select(faixa_idade, coef)

stopifnot(nrow(pop_padrao_2022) == length(faixas_ord))

df_inc_padronizada <- df_inc_especifica %>%
  inner_join(pop_padrao_2022, by = "faixa_idade") %>%
  group_by(regiao, ano, sexo, raca_cor, indicador) %>%
  summarise(
    casos_novos = sum(casos_novos),
    pop = sum(pop),
    taxa_incidencia = sum(taxa_incidencia * coef),
    .groups = "drop"
  ) %>%
  mutate(faixa_idade = "Taxa ajustada por idade")

# Mantém Branca, Parda, Preta e "Todas as raças" (média/total de referência)
df_incidencia_final <- bind_rows(df_inc_especifica, df_inc_padronizada) %>%
  filter(raca_cor %in% c("Branca", "Parda", "Preta", "Todas as raças")) %>%
  arrange(regiao, ano, sexo, raca_cor, faixa_idade)

write_csv2(df_incidencia_final, arq_final)
message(">>> Concluído! Base final salva em: ", arq_final)

# ------------------------------------------------------------------------------
# 7. CONFERÊNCIA RÁPIDA (BRASIL | SEXO = TOTAL | TAXA AJUSTADA POR IDADE)
# ------------------------------------------------------------------------------
df_incidencia_final %>%
  filter(regiao == "Brasil", sexo == "Total", faixa_idade == "Taxa ajustada por idade") %>%
  select(ano, raca_cor, casos_novos, pop, taxa_incidencia) %>%
  arrange(ano, raca_cor) %>%
  mutate(
    pop = round(pop),
    taxa_incidencia = round(taxa_incidencia, 2)
  ) %>%
  print(n = Inf)

# ------------------------------------------------------------------------------
# 8. GERAÇÃO DAS 4 FIGURAS (COM "Todas as raças" NO MEIO / REFERÊNCIA)
# ------------------------------------------------------------------------------
df_inc <- df_incidencia_final %>%
  mutate(
    ano = as.integer(ano),
    raca_cor = factor(raca_cor, levels = c("Branca", "Parda", "Todas as raças", "Preta")),
    sexo = factor(sexo, levels = c("Total", "Homens", "Mulheres")),
    regiao = factor(
      regiao,
      levels = c("Brasil", "Norte", "Nordeste", "Sudeste", "Sul", "Centro-Oeste")
    ),
    faixa_idade = factor(
      faixa_idade,
      levels = c(
        "0-19 anos",
        "Jovens (20-29)",
        "Adultos (30-59)",
        "Idosos (60 anos e mais)",
        "Taxa ajustada por idade"
      )
    )
  )

paleta_raca <- c(
  "Branca"         = "#1f78b4",
  "Parda"          = "#e69f00",
  "Todas as raças" = "#111111",
  "Preta"          = "#d95f02"
)

linhas_raca <- c(
  "Branca"         = "solid",
  "Parda"          = "solid",
  "Todas as raças" = "dashed",
  "Preta"          = "solid"
)

espessura_raca <- c(
  "Branca"         = 0.95,
  "Parda"          = 0.95,
  "Todas as raças" = 1.15,
  "Preta"          = 0.95
)

fonte_tb <- "Fonte: SINAN/DataSUS e População Ancorada (Projeto CEBRAP/MS)."

salvar_png_branco <- function(plot_obj, caminho_arq, largura, altura, dpi = 300) {
  if (requireNamespace("ragg", quietly = TRUE)) {
    ggplot2::ggsave(
      filename = caminho_arq,
      plot = plot_obj,
      device = ragg::agg_png,
      width = largura,
      height = altura,
      units = "in",
      dpi = dpi,
      bg = "white"
    )
  } else {
    ggplot2::ggsave(
      filename = caminho_arq,
      plot = plot_obj,
      device = grDevices::png,
      width = largura,
      height = altura,
      units = "in",
      dpi = dpi,
      bg = "white",
      type = "cairo"
    )
  }
}

tema_minimal_branco <- theme_minimal(base_size = 11) +
  theme(
    plot.background = element_rect(fill = "white", color = NA),
    panel.background = element_rect(fill = "white", color = NA),
    legend.background = element_rect(fill = "white", color = NA),
    legend.box.background = element_rect(fill = "white", color = NA),
    legend.position = "bottom",
    panel.grid.minor = element_blank(),
    strip.text = element_text(face = "bold", size = 10.5),
    plot.title = element_text(face = "bold", size = 13),
    plot.caption = element_text(hjust = 0, size = 8.5, color = "gray35"),
    axis.text.x = element_text(angle = 35, hjust = 1)
  )

tema_bw_branco <- theme_bw(base_size = 10.5) +
  theme(
    plot.background = element_rect(fill = "white", color = NA),
    panel.background = element_rect(fill = "white", color = NA),
    legend.background = element_rect(fill = "white", color = NA),
    legend.box.background = element_rect(fill = "white", color = NA),
    legend.position = "bottom",
    panel.grid.minor = element_blank(),
    strip.background = element_rect(fill = "gray92", color = "gray70"),
    strip.text = element_text(face = "bold"),
    plot.title = element_text(face = "bold", size = 12.5),
    plot.caption = element_text(hjust = 0, size = 8.5, color = "gray35"),
    axis.text.x = element_text(angle = 35, hjust = 1)
  )

# Figura 1: Brasil — Taxa ajustada por idade por sexo (2019–2024)
fig1 <- df_inc %>%
  filter(regiao == "Brasil", faixa_idade == "Taxa ajustada por idade") %>%
  ggplot(aes(
    x = ano, y = taxa_incidencia,
    color = raca_cor, linetype = raca_cor, linewidth = raca_cor, group = raca_cor
  )) +
  geom_line() +
  geom_point(size = 2.2) +
  facet_wrap(~ sexo, nrow = 1) +
  scale_color_manual(values = paleta_raca, drop = FALSE) +
  scale_linetype_manual(values = linhas_raca, drop = FALSE) +
  scale_linewidth_manual(values = espessura_raca, drop = FALSE) +
  scale_x_continuous(breaks = 2019:2024) +
  labs(
    title = "Taxa de Incidência de Tuberculose Ajustada por Idade por Raça/Cor e Sexo",
    subtitle = "Brasil, 2019–2024 (por 100 mil habitantes)",
    x = "Ano",
    y = "Taxa ajustada (por 100 mil hab.)",
    color = "Raça/cor",
    linetype = "Raça/cor",
    linewidth = "Raça/cor",
    caption = fonte_tb
  ) +
  tema_minimal_branco

print(fig1)
salvar_png_branco(
  plot_obj = fig1,
  caminho_arq = file.path(pasta_figuras, "fig1_incidencia_ajustada_brasil_sexo.png"),
  largura = 11.5,
  altura = 5.5,
  dpi = 300
)

# Figura 2: Taxa ajustada por idade por região (Total / ambos os sexos)
fig2 <- df_inc %>%
  filter(sexo == "Total", faixa_idade == "Taxa ajustada por idade") %>%
  ggplot(aes(
    x = ano, y = taxa_incidencia,
    color = raca_cor, linetype = raca_cor, linewidth = raca_cor, group = raca_cor
  )) +
  geom_line() +
  geom_point(size = 2.0) +
  facet_wrap(~ regiao, ncol = 3, scales = "free_y") +
  scale_color_manual(values = paleta_raca, drop = FALSE) +
  scale_linetype_manual(values = linhas_raca, drop = FALSE) +
  scale_linewidth_manual(values = espessura_raca, drop = FALSE) +
  scale_x_continuous(breaks = 2019:2024) +
  labs(
    title = "Taxa de Incidência de Tuberculose Ajustada por Idade por Raça/Cor e Região",
    subtitle = "Brasil e Macrorregiões, Total (ambos os sexos), 2019–2024 (por 100 mil hab.)",
    x = "Ano",
    y = "Taxa ajustada (por 100 mil hab.)",
    color = "Raça/cor",
    linetype = "Raça/cor",
    linewidth = "Raça/cor",
    caption = fonte_tb
  ) +
  tema_minimal_branco

print(fig2)
salvar_png_branco(
  plot_obj = fig2,
  caminho_arq = file.path(pasta_figuras, "fig2_incidencia_ajustada_regiao_total.png"),
  largura = 12,
  altura = 7.5,
  dpi = 300
)

# Figura 3: Brasil — Taxas específicas por faixa etária e sexo
fig3 <- df_inc %>%
  filter(regiao == "Brasil", faixa_idade != "Taxa ajustada por idade") %>%
  ggplot(aes(
    x = ano, y = taxa_incidencia,
    color = raca_cor, linetype = raca_cor, linewidth = raca_cor, group = raca_cor
  )) +
  geom_line() +
  geom_point(size = 1.8) +
  facet_grid(faixa_idade ~ sexo, scales = "free_y") +
  scale_color_manual(values = paleta_raca, drop = FALSE) +
  scale_linetype_manual(values = linhas_raca, drop = FALSE) +
  scale_linewidth_manual(values = espessura_raca, drop = FALSE) +
  scale_x_continuous(breaks = 2019:2024) +
  labs(
    title = "Taxas Específicas de Incidência de Tuberculose por Faixa Etária, Sexo e Raça/Cor",
    subtitle = "Brasil, 2019–2024 (por 100 mil habitantes)",
    x = "Ano",
    y = "Taxa específica (por 100 mil hab.)",
    color = "Raça/cor",
    linetype = "Raça/cor",
    linewidth = "Raça/cor",
    caption = fonte_tb
  ) +
  tema_bw_branco

print(fig3)
salvar_png_branco(
  plot_obj = fig3,
  caminho_arq = file.path(pasta_figuras, "fig3_incidencia_faixa_idade_sexo.png"),
  largura = 11.5,
  altura = 9.5,
  dpi = 300
)

# Figura 4: Matriz Região x Sexo — Taxa ajustada por idade
fig4 <- df_inc %>%
  filter(faixa_idade == "Taxa ajustada por idade") %>%
  ggplot(aes(
    x = ano, y = taxa_incidencia,
    color = raca_cor, linetype = raca_cor, linewidth = raca_cor, group = raca_cor
  )) +
  geom_line() +
  geom_point(size = 1.6) +
  facet_grid(regiao ~ sexo, scales = "free_y") +
  scale_color_manual(values = paleta_raca, drop = FALSE) +
  scale_linetype_manual(values = linhas_raca, drop = FALSE) +
  scale_linewidth_manual(values = espessura_raca, drop = FALSE) +
  scale_x_continuous(breaks = 2019:2024) +
  labs(
    title = "Taxa de Incidência de Tuberculose Ajustada por Idade: Região vs. Sexo",
    subtitle = "Brasil e Macrorregiões, 2019–2024 (por 100 mil habitantes)",
    x = "Ano",
    y = "Taxa ajustada (por 100 mil hab.)",
    color = "Raça/cor",
    linetype = "Raça/cor",
    linewidth = "Raça/cor",
    caption = fonte_tb
  ) +
  tema_bw_branco

print(fig4)
salvar_png_branco(
  plot_obj = fig4,
  caminho_arq = file.path(pasta_figuras, "fig4_incidencia_ajustada_painel_regiao_sexo.png"),
  largura = 11.5,
  altura = 10.5,
  dpi = 300
)

message(">>> Figuras de Tuberculose salvas com fundo branco em: ", pasta_figuras)
