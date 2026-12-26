#####################################################
# FIGURAS para avaliação dos resultados do metodo 3 #
#####################################################

library(dplyr)
library(ggplot2)
library(ggrepel)
library(patchwork)
library(purrr)

options(scipen = 999)

rm(list = ls())

#-------------------------------------------------------------
# Carrega e organiza a base do IBGE e as tabuas do método 3
#-------------------------------------------------------------

load("C:/Users/Marcos/OneDrive/PROJETOS/CEBRAP-RAÇA-COR/Resultados/tv_metodo3.RData")
load("C:/Users/Marcos/OneDrive/PROJETOS/CEBRAP-RAÇA-COR/Dados/tabua_vida_ibge.RData")


# Configurações gerais e mapeamento de regiões
dir_saida <- "C:/Users/Marcos/OneDrive/PROJETOS/CEBRAP-RAÇA-COR/Resultados/Figuras_avaliacao_metodo3"
if (!dir.exists(dir_saida)) dir.create(dir_saida, recursive = TRUE)

mapa_regioes <- c(
  "Brasil"       = "BR",
  "Centro-Oeste" = "CO",
  "Nordeste"     = "ND",
  "Norte"        = "NO",
  "Sudeste"      = "SD",
  "Sul"          = "SU"
)

paleta_cores <- c(
  "IBGE / Todas" = "#000000",
  "Branca"       = "#d95f02",
  "Parda"        = "#7570b3",
  "Preta"        = "#1b9e77"
)

# -------------------------------------------------------------------------
# Cálculo prévio dos limites GLOBAIS do eixo X para e(0) e e(60)
# Garante que todos os painéis gerados usem exatamente a mesma escala
# -------------------------------------------------------------------------
obter_limites_globais <- function(df_ibge, df_tabuas, idade_alvo) {
  val_ibge <- df_ibge %>% 
    filter(idade == idade_alvo) %>% 
    pull(ex)
  
  val_tabuas <- df_tabuas %>% 
    filter(idade == idade_alvo, raca_cor %in% c("Branca", "Preta", "Parda")) %>% 
    pull(ex)
  
  todos_valores <- c(val_ibge, val_tabuas)
  
  lim_min <- floor(min(todos_valores, na.rm = TRUE)) - 1
  lim_max <- ceiling(max(todos_valores, na.rm = TRUE)) + 1
  
  c(lim_min, lim_max)
}

limites_e0  <- obter_limites_globais(this_ibge, tv_final_reduzida, 0)   # ex: c(63, 83)
limites_e60 <- obter_limites_globais(this_ibge, tv_final_reduzida, 60)  # ex: c(12, 26)

# -------------------------------------------------------------------------
# Funções de construção dos gráficos
# -------------------------------------------------------------------------
extrair_taxas <- function(df_ibge, df_tabuas, ano_alvo, reg_nome, reg_sigla, sx) {
  ibge <- df_ibge %>% 
    filter(ano == ano_alvo, sexo == sx, sigla == reg_sigla) %>% 
    select(idade, ex, taxa = n_mx) %>% 
    mutate(raca_cor = "IBGE / Todas")
  
  racas <- df_tabuas %>% 
    filter(ano == ano_alvo, sexo == sx, regiao == reg_nome, raca_cor %in% c("Branca", "Preta", "Parda")) %>% 
    select(idade, ex, taxa = nMx, raca_cor)
  
  bind_rows(ibge, racas) %>% 
    mutate(
      log_taxa = log(taxa),
      raca_cor = factor(raca_cor, levels = c("IBGE / Todas", "Branca", "Parda", "Preta"))
    )
}

gerar_grafico_taxa <- function(dados, titulo_sexo) {
  ggplot(dados, aes(x = idade, y = log_taxa, color = raca_cor)) +
    geom_line(data = filter(dados, raca_cor != "IBGE / Todas"), linewidth = 0.9) +
    geom_point(data = filter(dados, raca_cor == "IBGE / Todas"), size = 2) +
    scale_color_manual(name = "Raça / Fonte", values = paleta_cores) +
    scale_x_continuous(breaks = seq(0, 80, by = 10)) +
    labs(
      title = titulo_sexo,
      x = "Grupo Etário",
      y = expression(ln(n*M[x]))
    ) +
    theme_minimal(base_size = 11) +
    theme(
      plot.title = element_text(face = "bold", size = 12),
      panel.grid.minor = element_blank(),
      panel.grid.major = element_line(color = "gray92"),
      plot.margin = margin(t = 5, r = 10, b = 25, l = 10)
    )
}

# Parâmetro 'limites_x' adicionado para fixar o eixo X globalmente
gerar_dumbbell <- function(df, idade_alvo, titulo, rotulo_x, limites_x, intervalo_breaks = 2) {
  df_sub <- df %>% filter(idade == idade_alvo)
  
  df_seg <- df_sub %>% 
    group_by(sexo) %>% 
    summarise(x_min = min(ex), x_max = max(ex), .groups = "drop")
  
  ggplot() +
    geom_hline(data = df_sub, aes(yintercept = sexo), color = "gray88", linetype = "dashed") +
    geom_segment(data = df_seg, aes(y = sexo, yend = sexo, x = x_min, xend = x_max),
                 color = "#b5b5b5", linewidth = 2.4) +
    geom_point(data = df_sub, aes(x = ex, y = sexo, color = raca_cor), size = 4) +
    geom_text_repel(
      data = df_sub,
      aes(x = ex, y = sexo, label = sprintf("%.2f", ex), color = raca_cor),
      direction = "both", nudge_y = 0.22, box.padding = 0.25, point.padding = 0.2,
      segment.size = 0.3, segment.color = "gray75", size = 3.2, fontface = "bold",
      show.legend = FALSE
    ) +
    scale_color_manual(name = "Raça / Fonte", values = paleta_cores) +
    scale_x_continuous(
      limits = limites_x,
      breaks = seq(limites_x[1], limites_x[2], by = intervalo_breaks)
    ) +
    scale_y_discrete(expand = expansion(add = c(0.5, 0.6))) +
    labs(title = titulo, x = rotulo_x, y = NULL) +
    theme_minimal(base_size = 11) +
    theme(
      plot.title = element_text(face = "bold", size = 12, margin = margin(t = 15, b = 10)),
      axis.text.y = element_text(face = "bold", color = "black", size = 11),
      panel.grid.major.y = element_blank(),
      panel.grid.minor = element_blank(),
      panel.grid.major.x = element_line(color = "gray92"),
      plot.margin = margin(t = 10, r = 10, b = 5, l = 10)
    )
}

# -------------------------------------------------------------------------
# Geração do painel
# -------------------------------------------------------------------------
gerar_painel <- function(ano_alvo, reg_nome, reg_sigla) {
  message(sprintf("Processando: %s (%s) - %d...", reg_nome, reg_sigla, ano_alvo))
  
  dados_taxas_M <- extrair_taxas(this_ibge, tv_final_reduzida, ano_alvo, reg_nome, reg_sigla, "Mulheres")
  dados_taxas_H <- extrair_taxas(this_ibge, tv_final_reduzida, ano_alvo, reg_nome, reg_sigla, "Homens")
  
  GM <- gerar_grafico_taxa(dados_taxas_M, "Mulheres")
  GH <- gerar_grafico_taxa(dados_taxas_H, "Homens")
  
  ibge_ex <- this_ibge %>% 
    filter(ano == ano_alvo, sigla == reg_sigla) %>% 
    select(sexo, idade, ex) %>% 
    mutate(raca_cor = "IBGE / Todas")
  
  racas_ex <- tv_final_reduzida %>% 
    filter(ano == ano_alvo, regiao == reg_nome, raca_cor %in% c("Branca", "Preta", "Parda")) %>% 
    select(raca_cor, sexo, idade, ex)
  
  ex_tipo <- bind_rows(ibge_ex, racas_ex)
  
  # Passando os limites fixos pré-calculados
  P_e0  <- gerar_dumbbell(ex_tipo, 0,  "Expectativa de Vida ao Nascer — e(0)", "Idade", limites_e0, intervalo_breaks = 2)
  P_e60 <- gerar_dumbbell(ex_tipo, 60, "Expectativa de Vida aos 60 Anos — e(60)", "Idade", limites_e60, intervalo_breaks = 1)
  
  painel_final <- (GM | GH) / (P_e0 | P_e60) +
    plot_layout(guides = "collect", heights = c(1.1, 0.9)) +
    plot_annotation(
      title = sprintf("Mortalidade e Expectativa de Vida por Raça/Cor e Sexo (%s, %d)", reg_nome, ano_alvo),
      theme = theme(
        plot.title = element_text(face = "bold", size = 15, hjust = 0.5, margin = margin(b = 10))
      )
    ) &
    theme(legend.position = "bottom")
  
  nome_limpo <- tolower(gsub("[^a-zA-Z0-9]", "_", reg_nome))
  caminho_arquivo <- file.path(dir_saida, sprintf("painel_mortalidade_%s_%d.png", nome_limpo, ano_alvo))
  
  ggsave(caminho_arquivo, painel_final, width = 13, height = 9, dpi = 300)
}

# -------------------------------------------------------------------------
# Execução em lote
# -------------------------------------------------------------------------
grid_execucao <- expand.grid(
  reg_nome = names(mapa_regioes),
  ano_alvo = sort(unique(tv_final_reduzida$ano)),
  stringsAsFactors = FALSE
) %>% 
  mutate(reg_sigla = mapa_regioes[reg_nome])

pwalk(grid_execucao, function(ano_alvo, reg_nome, reg_sigla) {
  gerar_painel(ano_alvo, reg_nome, reg_sigla)
})





