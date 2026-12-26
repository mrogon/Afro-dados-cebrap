# ==============================================================================
# SCRIPT 1 ADAPTADO - PREPARACAO DOS INSUMOS DO MII (2010-2020)
# Projeto: Indicadores de Saude da Populacao Negra - Afro-Dados
#
# OBJETIVOS
#   3. Selecionar exatamente 01/08/2010 a 31/07/2020 (10 anos).
#   4. Excluir os obitos com raca/cor ignorada, sem redistribuicao pro-rata.
#   5. Ler o Excel oficial da Tabela SIDRA 9606 (Censos 2010 e 2022).
#   6. Trazer a populacao de 2022 para 01/08/2020 ANTES do MII.
#   7. Gerar bases prontas para entrada na funcao ilt().
#
# IMPORTANTE SOBRE A POPULACAO DE 2020
#   Na reuniao, o Prof. Marcos determinou o ponto final em 01/08/2020.
#   A interpolacao abaixo reproduz a metodologia do Script_4.4 Interpolacao.R:
#     r = ln(N_t2/N_t1)/intervalo
#     N(t) = N_t1 * exp(r*t)
#   Aqui, o intervalo censitario 2010-2022 e de 12 anos e o alvo 2020 fica
#   10 anos depois de 2010. Assim como no Script 4.4, se uma das populacoes
#   censitarias for zero, r e fixado em zero. O resultado final e arredondado.
# ==============================================================================

suppressPackageStartupMessages({
  library(tidyverse)
  library(lubridate)
  library(data.table)
  library(readxl)
  library(stringi)
})

# ==============================================================================
# 0. CONFIGURACOES - ALTERE SOMENTE ESTE BLOCO
# ==============================================================================

# Pasta exclusiva deste projeto (fora de curso/Mestrado).
# Crie/sincronize esta pasta no seu computador exatamente neste local.
caminho_projeto <- file.path(
  "G:/Meu Drive",
  "Projeto_Indicadores_Saude_Populacao_Negra"
)

# Os arquivos de obitos ja existentes continuam sendo apenas INSUMOS.
# O script nao grava nenhum resultado dentro da pasta da dissertacao.
caminho_obitos_dissertacao <- paste0(
  "G:/Outros computadores/Meu laptop/curso/Mestrado/",
  "Tema para o mestrado/Resultados"
)

pasta_intercensitario <- file.path(
  caminho_obitos_dissertacao, "dados_brutos", "intercensitario"
)

pasta_parciais <- file.path(
  caminho_obitos_dissertacao, "dados_brutos", "parciais"
)

# Informe onde voce salvou manualmente o Excel da Tabela 9606.
caminho_pop_sidra <- file.path(
  caminho_projeto, "dados_brutos", "censo", "Tabela 9606.xlsx"
)

pasta_saida <- file.path(caminho_projeto, "resultados", "MII_2010_2020")

DATA_INICIAL <- as.Date("2010-08-01")
DATA_FINAL_EXCLUSIVA <- as.Date("2020-08-01")
INTERVALO_ANOS <- 10

# A pasta parciais tem prioridade quando a mesma combinacao ano-UF existir
# nas duas pastas. A pasta intercensitario apenas completa o que faltar.
PRIORIDADE_PASTAS <- c("parciais", "intercensitario")

dir.create(file.path(caminho_projeto, "dados_brutos", "censo"),
           recursive = TRUE, showWarnings = FALSE)
dir.create(pasta_saida, recursive = TRUE, showWarnings = FALSE)

stopifnot(DATA_FINAL_EXCLUSIVA > DATA_INICIAL)
if (as.numeric(difftime(DATA_FINAL_EXCLUSIVA, DATA_INICIAL, units = "days")) != 3653) {
  stop("A janela configurada nao corresponde a 01/08/2010-01/08/2020.")
}

# ==============================================================================
# 1. INVENTARIO DOS ARQUIVOS DO SIM E ELIMINACAO DE DUPLICACOES
# ==============================================================================

ufs_esperadas <- c(
  "AC", "AL", "AP", "AM", "BA", "CE", "DF", "ES", "GO", "MA", "MT",
  "MS", "MG", "PA", "PB", "PR", "PE", "PI", "RJ", "RN", "RS", "RO",
  "RR", "SC", "SP", "SE", "TO"
)

inventariar_pasta <- function(pasta, origem) {
  tibble(
    arquivo = list.files(
      pasta,
      pattern = "^sim_[0-9]{4}_[A-Z]{2}\\.rds$",
      full.names = TRUE
    )
  ) |>
    mutate(
      nome = basename(arquivo),
      ano = as.integer(str_extract(nome, "(?<=sim_)\\d{4}")),
      uf = str_extract(nome, "[A-Z]{2}(?=\\.rds$)"),
      origem = origem
    ) |>
    filter(ano %in% 2010:2020, uf %in% ufs_esperadas)
}

inventario_completo <- bind_rows(
  inventariar_pasta(pasta_parciais, "parciais"),
  inventariar_pasta(pasta_intercensitario, "intercensitario")
) |>
  mutate(
    prioridade = match(origem, PRIORIDADE_PASTAS)
  ) |>
  arrange(ano, uf, prioridade)

duplicacoes_ano_uf <- inventario_completo |>
  count(ano, uf, name = "numero_copias") |>
  filter(numero_copias > 1)

inventario_usado <- inventario_completo |>
  distinct(ano, uf, .keep_all = TRUE) |>
  arrange(ano, uf)

grade_esperada <- expand_grid(
  ano = 2010:2020,
  uf = ufs_esperadas
)

arquivos_ausentes <- grade_esperada |>
  anti_join(inventario_usado, by = c("ano", "uf"))

write_csv2(inventario_completo, file.path(pasta_saida, "auditoria_inventario_completo.csv"))
write_csv2(inventario_usado, file.path(pasta_saida, "auditoria_arquivos_usados.csv"))
write_csv2(duplicacoes_ano_uf, file.path(pasta_saida, "auditoria_duplicacoes_ano_uf.csv"))
write_csv2(arquivos_ausentes, file.path(pasta_saida, "auditoria_arquivos_ausentes.csv"))

if (nrow(arquivos_ausentes) > 0) {
  print(arquivos_ausentes, n = Inf)
  stop(
    "Faltam arquivos ano-UF. Consulte auditoria_arquivos_ausentes.csv. ",
    "Nenhuma estimativa foi calculada."
  )
}

message(">>> Inventario concluido: 297 combinacoes ano-UF encontradas.")
message(">>> Copias repetidas foram resolvidas pela prioridade: parciais > intercensitario.")

# ==============================================================================
# 2. FUNCOES DE PADRONIZACAO DOS MICRODADOS
# ==============================================================================

primeira_coluna_existente <- function(df, candidatas, obrigatoria = TRUE) {
  encontrada <- candidatas[candidatas %in% names(df)][1]
  if (length(encontrada) == 0 || is.na(encontrada)) {
    if (obrigatoria) {
      stop("Nenhuma destas colunas foi encontrada: ", paste(candidatas, collapse = ", "))
    }
    return(NULL)
  }
  encontrada
}

converter_data_obito <- function(x) {
  if (inherits(x, "Date")) return(x)
  if (inherits(x, c("POSIXct", "POSIXt"))) return(as.Date(x))

  texto <- str_trim(as.character(x))
  resultado <- suppressWarnings(as.Date(parse_date_time(
    texto,
    orders = c("Ymd", "ymd", "dmY", "dmy", "mdY", "mdy"),
    quiet = TRUE
  )))
  resultado
}

converter_idade_anos <- function(idade_anos = NULL, idade_codigo = NULL) {
  if (!is.null(idade_anos)) {
    idade_num <- suppressWarnings(as.numeric(as.character(idade_anos)))
  } else {
    idade_num <- rep(NA_real_, length(idade_codigo))
  }

  precisa_codigo <- is.na(idade_num) & !is.na(idade_codigo)
  codigo <- str_pad(str_trim(as.character(idade_codigo)), width = 3, side = "left", pad = "0")
  unidade <- substr(codigo, 1, 1)
  valor <- suppressWarnings(as.numeric(substr(codigo, 2, 4)))

  idade_decodificada <- case_when(
    unidade %in% c("0", "1", "2", "3") ~ 0,
    unidade == "4" ~ valor,
    unidade == "5" ~ valor + 100,
    TRUE ~ NA_real_
  )

  idade_num[precisa_codigo] <- idade_decodificada[precisa_codigo]
  idade_num
}

normalizar_microdado <- function(arquivo, ano_arquivo, uf_arquivo) {
  df <- readRDS(arquivo) |> as_tibble()

  col_data <- primeira_coluna_existente(df, c("DTOBITO", "data_obito"))
  col_sexo <- primeira_coluna_existente(df, c("SEXO", "sexo"))
  col_raca <- primeira_coluna_existente(df, c("RACACOR", "raca_cor", "raca_nome"))
  col_mun <- primeira_coluna_existente(df, c("CODMUNRES", "codmunres", "CODMUNOCOR"))
  col_idade_anos <- primeira_coluna_existente(
    df, c("IDADEanos", "idade_anos", "idade_simples"), obrigatoria = FALSE
  )
  col_idade_codigo <- primeira_coluna_existente(
    df, c("IDADE_CODIGO", "IDADE", "idade"), obrigatoria = is.null(col_idade_anos)
  )

  data_obito <- converter_data_obito(df[[col_data]])
  idade_anos <- converter_idade_anos(
    if (!is.null(col_idade_anos)) df[[col_idade_anos]] else NULL,
    if (!is.null(col_idade_codigo)) df[[col_idade_codigo]] else NULL
  )

  sexo_original <- str_to_lower(stri_trans_general(as.character(df[[col_sexo]]), "Latin-ASCII"))
  raca_original <- str_to_lower(stri_trans_general(as.character(df[[col_raca]]), "Latin-ASCII"))
  cod_municipio <- as.character(df[[col_mun]])
  cod_uf_res <- substr(str_pad(cod_municipio, width = 6, pad = "0"), 1, 2)

  tibble(
    ano_arquivo = ano_arquivo,
    uf_arquivo = uf_arquivo,
    data_obito = data_obito,
    cod_uf_res = cod_uf_res,
    sexo = case_when(
      sexo_original %in% c("1", "masculino", "homens", "homem", "male") ~ "Homens",
      sexo_original %in% c("2", "feminino", "mulheres", "mulher", "female") ~ "Mulheres",
      TRUE ~ "Ignorado"
    ),
    raca_cor = case_when(
      raca_original %in% c("1", "branca", "branco") ~ "Branca",
      raca_original %in% c("2", "preta", "preto") ~ "Preta",
      raca_original %in% c("3", "amarela", "amarelo") ~ "Amarela",
      raca_original %in% c("4", "parda", "pardo") ~ "Parda",
      raca_original %in% c("5", "indigena") ~ "Indigena",
      TRUE ~ "Ignorada"
    ),
    idade_anos = idade_anos
  ) |>
    filter(
      !is.na(data_obito),
      data_obito >= DATA_INICIAL,
      data_obito < DATA_FINAL_EXCLUSIVA,
      sexo != "Ignorado",
      !is.na(idade_anos),
      idade_anos >= 0
    ) |>
    mutate(
      regiao = case_when(
        cod_uf_res %in% c("11", "12", "13", "14", "15", "16", "17") ~ "Norte",
        cod_uf_res %in% c("21", "22", "23", "24", "25", "26", "27", "28", "29") ~ "Nordeste",
        cod_uf_res %in% c("31", "32", "33", "35") ~ "Sudeste",
        cod_uf_res %in% c("41", "42", "43") ~ "Sul",
        cod_uf_res %in% c("50", "51", "52", "53") ~ "Centro-Oeste",
        TRUE ~ NA_character_
      ),
      age_x = case_when(
        idade_anos < 5 ~ 0,
        idade_anos >= 80 ~ 80,
        TRUE ~ floor(idade_anos / 5) * 5
      )
    ) |>
    filter(!is.na(regiao)) |>
    select(data_obito, regiao, sexo, raca_cor, idade_anos, age_x)
}

# ==============================================================================
# 3. LEITURA E AGREGACAO DOS OBITOS DE 01/08/2010 A 31/07/2020
# ==============================================================================

message(">>> Lendo e reduzindo os microdados do SIM arquivo por arquivo...")

lista_obitos <- vector("list", nrow(inventario_usado))

for (i in seq_len(nrow(inventario_usado))) {
  item <- inventario_usado[i, ]
  message(
    sprintf(">>> [%03d/%03d] %s", i, nrow(inventario_usado), item$nome)
  )
  lista_obitos[[i]] <- normalizar_microdado(
    item$arquivo,
    item$ano,
    item$uf
  )
}

obitos_individuais <- bind_rows(lista_obitos)
rm(lista_obitos)
invisible(gc())

# Duplica cada óbito:
# uma linha permanece na região e outra representa o Brasil
obitos_regiaos <- bind_rows(
  obitos_individuais,
  obitos_individuais |>
    mutate(regiao = "Brasil")
)

racas_validas <- c("Branca", "Preta", "Amarela", "Parda", "Indigena")
regiaos_validos <- c(
  "Brasil", "Norte", "Nordeste", "Sudeste", "Sul", "Centro-Oeste"
)
sexos_validos <- c("Homens", "Mulheres")
idades_mii <- c(seq(0, 75, 5), 80)

grade_mii <- expand_grid(
  regiao = regiaos_validos,
  sexo = sexos_validos,
  raca_cor = racas_validas,
  age_x = idades_mii
)

auditoria_raca_ignorada <- obitos_regiaos |>
  mutate(raca_ignorada = raca_cor == "Ignorada") |>
  group_by(regiao, sexo, age_x) |>
  summarise(
    obitos_total_antes_exclusao = n(),
    obitos_raca_ignorada = sum(raca_ignorada),
    percentual_raca_ignorada =
      100 * obitos_raca_ignorada / obitos_total_antes_exclusao,
    .groups = "drop"
  )

obitos_sem_ignorados <- obitos_regiaos |>
  filter(raca_cor %in% racas_validas) |>
  count(
    regiao,
    sexo,
    raca_cor,
    age_x,
    name = "obitos_total"
  ) |>
  right_join(
    grade_mii,
    by = c("regiao", "sexo", "raca_cor", "age_x")
  ) |>
  mutate(
    obitos_total = replace_na(obitos_total, 0L),
    D = obitos_total / INTERVALO_ANOS
  ) |>
  arrange(regiao, sexo, raca_cor, age_x)

auditoria_obitos <- tibble(
  data_minima = min(obitos_individuais$data_obito),
  data_maxima = max(obitos_individuais$data_obito),
  total_registros = nrow(obitos_individuais),
  intervalo_anos = INTERVALO_ANOS
)

if (auditoria_obitos$data_minima < DATA_INICIAL ||
    auditoria_obitos$data_maxima >= DATA_FINAL_EXCLUSIVA) {
  stop("A base final contem obitos fora da janela intercensitaria.")
}

saveRDS(obitos_sem_ignorados,
        file.path(pasta_saida, "obitos_D_2010_2020_sem_ignorados.rds"))
write_csv22(obitos_sem_ignorados,
          file.path(pasta_saida, "obitos_D_2010_2020_sem_ignorados.csv"))
write_csv22(auditoria_raca_ignorada,
          file.path(pasta_saida, "auditoria_exclusao_raca_ignorada.csv"))
write_csv2(auditoria_obitos, file.path(pasta_saida, "auditoria_periodo_obitos.csv"))

# ==============================================================================
# 4. LEITURA DO EXCEL OFICIAL DA TABELA SIDRA 9606
# ==============================================================================

message(">>> Lendo o Excel manual da Tabela SIDRA 9606...")

ler_tabela_9606 <- function(caminho) {
  bruto <- read_excel(
    caminho,
    sheet = "Tabela",
    col_names = FALSE,
    col_types = "text"
  )

  if (nrow(bruto) < 7 || ncol(bruto) < 4) {
    stop("O arquivo nao possui o layout esperado da Tabela SIDRA 9606.")
  }

  preencher_frente <- function(x) {
    saida <- as.character(x)
    ultimo <- NA_character_
    for (i in seq_along(saida)) {
      if (!is.na(saida[i]) && saida[i] != "") ultimo <- saida[i]
      saida[i] <- ultimo
    }
    saida
  }

  colunas_valores <- 3:ncol(bruto)

  metadados <- tibble(
    coluna = names(bruto)[colunas_valores],
    ano = preencher_frente(unlist(bruto[4, colunas_valores], use.names = FALSE)),
    raca_cor = preencher_frente(unlist(bruto[5, colunas_valores], use.names = FALSE)),
    sexo = as.character(unlist(bruto[6, colunas_valores], use.names = FALSE))
  )

  dados <- bruto[7:nrow(bruto), ]
  names(dados)[1:2] <- c("regiao", "faixa_etaria")

  dados |>
    mutate(
      regiao = preencher_frente(regiao),
      linha = row_number()
    ) |>
    filter(
      regiao %in% regiaos_validos,
      !is.na(faixa_etaria),
      str_detect(faixa_etaria, "^[0-9]+ a [0-9]+ anos$|^100 anos ou mais$")
    ) |>
    pivot_longer(
      cols = all_of(metadados$coluna),
      names_to = "coluna",
      values_to = "populacao"
    ) |>
    left_join(metadados, by = "coluna") |>
    mutate(
      ano = as.integer(ano),
      populacao = parse_number(populacao, locale = locale(grouping_mark = ".")),
      raca_cor = stri_trans_general(raca_cor, "Latin-ASCII"),
      age_x_original = as.numeric(str_extract(faixa_etaria, "^[0-9]+")),
      age_x = if_else(age_x_original >= 80, 80, age_x_original)
    ) |>
    filter(
      ano %in% c(2010, 2022),
      sexo %in% sexos_validos,
      raca_cor %in% racas_validas,
      !is.na(populacao),
      !is.na(age_x)
    ) |>
    group_by(ano, regiao, sexo, raca_cor, age_x) |>
    summarise(populacao = sum(populacao), .groups = "drop") |>
    arrange(ano, regiao, sexo, raca_cor, age_x)
}

pop_censos <- ler_tabela_9606(caminho_pop_sidra)

auditoria_pop <- pop_censos |>
  count(ano, regiao, sexo, raca_cor, name = "n_idades")

if (any(auditoria_pop$n_idades != length(idades_mii))) {
  print(auditoria_pop |> filter(n_idades != length(idades_mii)), n = Inf)
  stop("A populacao nao possui os 17 grupos etarios esperados em todos os estratos.")
}

# ==============================================================================
# 5. INTERPOLACAO DA POPULACAO PARA 01/08/2020
# ==============================================================================

pop_2010_2022 <- pop_censos |>
  pivot_wider(
    names_from = ano,
    values_from = populacao,
    names_prefix = "pop_"
  )

if (any(is.na(pop_2010_2022$pop_2010)) || any(is.na(pop_2010_2022$pop_2022))) {
  stop("Existem estratos sem populacao em 2010 ou 2022.")
}

pop_2010_2020 <- pop_2010_2022 |>
  mutate(
    # Mesma regra do Script 4.4, ajustando apenas os pontos temporais:
    # no Script 4.4: 2012-2022 = 10 anos;
    # neste projeto: 2010-2022 = 12 anos.
    r_crescimento = if_else(
      pop_2010 > 0 & pop_2022 > 0,
      log(pop_2022 / pop_2010) / 12,
      0
    ),
    # 2020 esta 10 anos depois do ponto inicial de 2010.
    # N(2020) = N(2010) * exp(r * 10).
    pop_2020 = round(pop_2010 * exp(r_crescimento * INTERVALO_ANOS), 0),
    data1 = as.Date("2010-08-01"),
    data2 = as.Date("2020-08-01")
  )

if (any(is.na(pop_2010_2020$pop_2020)) || any(pop_2010_2020$pop_2020 < 0)) {
  stop("A interpolacao produziu populacoes ausentes ou negativas.")
}

saveRDS(pop_censos, file.path(pasta_saida, "pop_censos_2010_2022_sidra9606.rds"))
saveRDS(pop_2010_2020, file.path(pasta_saida, "pop_2010_2020_interpolada.rds"))
write_csv2(pop_censos, file.path(pasta_saida, "pop_censos_2010_2022_sidra9606.csv"))
write_csv2(pop_2010_2020, file.path(pasta_saida, "pop_2010_2020_interpolada.csv"))

# ==============================================================================
# 6. BASES DE ENTRADA PARA O MII
# ==============================================================================

chaves <- c("regiao", "sexo", "raca_cor", "age_x")

base_mii <- pop_2010_2020 |>
  select(all_of(chaves), N_t1 = pop_2010, N_t2 = pop_2020, data1, data2) |>
  left_join(
    obitos_sem_ignorados |>
      select(all_of(chaves), D, obitos_total),
    by = chaves
  ) |>
  arrange(regiao, sexo, raca_cor, age_x)

if (anyNA(base_mii[c("N_t1", "N_t2", "D")])) {
  stop("A base do MII possui valores ausentes apos a juncao.")
}

saveRDS(base_mii, file.path(pasta_saida, "base_mii_2010_2020_sem_ignorados.rds"))
write_csv2(base_mii, file.path(pasta_saida, "base_mii_2010_2020_sem_ignorados.csv"))

# ==============================================================================
# 7. AUDITORIA FINAL
# ==============================================================================

auditoria_final <- base_mii |>
  summarise(
    tratamento_raca = "exclusao_direta_dos_ignorados",
    linhas = n(),
    pop_2010 = sum(N_t1),
    pop_2020 = sum(N_t2),
    obitos_10_anos = sum(obitos_total),
    D_soma = sum(D)
  )

write_csv2(auditoria_pop, file.path(pasta_saida, "auditoria_estratos_populacao.csv"))
write_csv2(auditoria_final, file.path(pasta_saida, "auditoria_final_mii.csv"))

message("============================================================")
message("SCRIPT CONCLUIDO")
message("Periodo dos obitos: 01/08/2010 a 31/07/2020")
message("Populacao inicial: 01/08/2010")
message("Populacao final interpolada: 01/08/2020")
message("Metodo pop 2020: geometrico/exponencial do Script 4.4")
message("Raca ignorada: exclusao direta, sem redistribuicao pro-rata")
message("Saidas: ", pasta_saida)
message("Formula: r=ln(P2022/P2010)/12; P2020=P2010*exp(r*10).")
message("============================================================")

print(auditoria_final)
