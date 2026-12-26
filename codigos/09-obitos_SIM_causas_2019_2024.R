# ============================================================
# ÓBITOS POR CAUSAS — SIM, 2019 A 2024
# Brasil e Grandes Regiões
# Sexo, raça/cor e grupos etários: 0, 5, ..., 80+
#
# Executar após o script de auditoria RDS x TabNet.
# Não modifica os arquivos de entrada.
# ============================================================

library(dplyr)
library(tidyr)
library(purrr)
library(readr)
library(readxl)
library(stringr)

# 1. VERIFICAR OBJETOS DA AUDITORIA ANTERIOR --------------------

objetos_necessarios <- c(
  "inventario", "grade", "microdados", "chaves", "projeto",
  "pegar_coluna", "normalizar_texto", "ler_data", "ler_idade"
)

faltantes <- objetos_necessarios[
  !vapply(objetos_necessarios, exists, logical(1))
]

if (length(faltantes) > 0) {
  stop(
    "Execute primeiro o script de auditoria. Faltam: ",
    paste(faltantes, collapse = ", ")
  )
}

stopifnot(
  nrow(inventario) == 162,
  all(inventario$ano %in% 2019:2024),
  nrow(distinct(inventario, ano, uf)) == 162,
  all(file.exists(inventario$arquivo)),
  nrow(grade) == 6120
)

pasta_causas <- file.path(
  projeto, "resultados", "obitos_causas_2019_2024"
)

dir.create(
  pasta_causas,
  recursive = TRUE,
  showWarnings = FALSE
)

salvar_causas <- function(dados, nome) {
  write_excel_csv2(dados, file.path(pasta_causas, nome))
}

# 2. LER A CLASSIFICAÇÃO DO RENATO ------------------------------

message("Selecione o arquivo cid_10_causas.xlsx.")
arquivo_classificacao <- file.choose()

classificacao <- read_excel(
  arquivo_classificacao,
  sheet = "descrição grupos",
  col_types = "text"
)

stopifnot(
  all(c("CATINIC", "CATFIM", "selecao") %in% names(classificacao))
)

classificacao <- classificacao |>
  mutate(
    CATINIC = str_to_upper(str_trim(CATINIC)),
    CATFIM = str_to_upper(str_trim(CATFIM)),
    selecao = str_squish(selecao)
  ) |>
  filter(!is.na(selecao), selecao != "")

# Converte letra + dois números em uma ordem numérica.
# Permite representar intervalos que atravessam letras,
# como X85–Y09.
ordem_cid <- function(x) {
  pos_letra <- match(substr(x, 1, 1), LETTERS)
  numero <- suppressWarnings(as.integer(substr(x, 2, 3)))
  (pos_letra - 1L) * 100L + numero
}

if (
  anyNA(classificacao$CATINIC) ||
  anyNA(classificacao$CATFIM) ||
  any(!str_detect(classificacao$CATINIC, "^[A-Z][0-9]{2}$")) ||
  any(!str_detect(classificacao$CATFIM, "^[A-Z][0-9]{2}$"))
) {
  stop("Há intervalos CID ausentes ou com formato inesperado.")
}

if (any(
  ordem_cid(classificacao$CATINIC) >
  ordem_cid(classificacao$CATFIM)
)) {
  stop("Há intervalo com CATINIC posterior a CATFIM.")
}

# Universo de categorias de três caracteres.
universo_cid <- expand_grid(
  letra = LETTERS,
  numero = 0:99
) |>
  transmute(
    categoria = paste0(letra, sprintf("%02d", numero)),
    ordem = ordem_cid(categoria)
  )

dicionario_causas <- pmap_dfr(
  classificacao |> select(CATINIC, CATFIM, selecao),
  function(CATINIC, CATFIM, selecao) {
    universo_cid |>
      filter(
        ordem >= ordem_cid(CATINIC),
        ordem <= ordem_cid(CATFIM)
      ) |>
      transmute(
        categoria,
        causa = selecao,
        CATINIC = CATINIC,
        CATFIM = CATFIM
      )
  }
)

# Evita que um mesmo código multiplique registros na junção.
sobreposicoes <- dicionario_causas |>
  count(categoria, name = "numero_intervalos") |>
  filter(numero_intervalos > 1)

if (nrow(sobreposicoes) > 0) {
  print(sobreposicoes, n = Inf)
  stop("Há códigos em mais de um intervalo. Verifique a classificação.")
}

causas <- unique(classificacao$selecao)

stopifnot(length(causas) == 5)

print(
  classificacao |>
    count(selecao, name = "intervalos"),
  n = Inf
)

salvar_causas(
  classificacao,
  "classificacao_causas_utilizada.csv"
)

salvar_causas(
  dicionario_causas,
  "dicionario_categorias_causas.csv"
)

# 3. PADRONIZAR OS REGISTROS E ATRIBUIR AS CAUSAS ----------------

ler_causas <- function(arquivo, ano_arquivo) {
  
  message("Processando: ", basename(arquivo))
  
  df <- readRDS(arquivo)
  
  if (!is.data.frame(df)) {
    stop("RDS não contém uma tabela: ", basename(arquivo))
  }
  
  data <- ler_data(
    pegar_coluna(df, c("DTOBITO", "data_obito"))
  )
  
  if (anyNA(data)) {
    stop("Datas ausentes/inválidas em: ", basename(arquivo))
  }
  
  ano_data <- as.integer(format(data, "%Y"))
  
  if (any(ano_data != ano_arquivo)) {
    stop("Ano incompatível com o arquivo: ", basename(arquivo))
  }
  
  sx <- normalizar_texto(
    pegar_coluna(df, c("SEXO", "sexo"))
  )
  
  rc <- normalizar_texto(
    pegar_coluna(df, c("RACACOR", "raca_cor", "raca_nome"))
  )
  
  municipio <- str_trim(as.character(
    pegar_coluna(df, c("CODMUNRES", "codmunres"))
  ))
  
  uf_res <- substr(municipio, 1, 2)
  idade_anos <- ler_idade(df)
  
  causabas <- str_to_upper(str_trim(as.character(
    pegar_coluna(df, "CAUSABAS")
  )))
  
  # Apenas os três primeiros caracteres, conforme Renato.
  categoria <- substr(causabas, 1, 3)
  
  tipo <- pegar_coluna(
    df, "TIPOBITO", obrigatoria = FALSE
  )
  
  if (is.null(tipo)) {
    manter_tipo <- rep(TRUE, nrow(df))
  } else {
    manter_tipo <- normalizar_texto(tipo) %in%
      c("2", "nao fetal", "nao-fetal")
  }
  
  dados <- tibble(
    ano = ano_data,
    regiao = case_when(
      uf_res %in% c("11", "12", "13", "14", "15", "16", "17") ~ "Norte",
      uf_res %in% as.character(21:29) ~ "Nordeste",
      uf_res %in% c("31", "32", "33", "35") ~ "Sudeste",
      uf_res %in% c("41", "42", "43") ~ "Sul",
      uf_res %in% c("50", "51", "52", "53") ~ "Centro-Oeste",
      TRUE ~ NA_character_
    ),
    sexo = case_when(
      sx %in% c("1", "masculino", "homens", "homem", "masc") ~ "Homens",
      sx %in% c("2", "feminino", "mulheres", "mulher", "fem") ~ "Mulheres",
      TRUE ~ NA_character_
    ),
    raca_cor = case_when(
      rc %in% c("1", "branca", "branco") ~ "Branca",
      rc %in% c("2", "preta", "preto") ~ "Preta",
      rc %in% c("3", "amarela", "amarelo") ~ "Amarela",
      rc %in% c("4", "parda", "pardo") ~ "Parda",
      rc %in% c("5", "indigena") ~ "Indigena",
      TRUE ~ NA_character_
    ),
    idade = pmin(floor(idade_anos / 5) * 5, 80),
    categoria = categoria,
    manter_tipo = manter_tipo
  ) |>
    filter(
      manter_tipo,
      !is.na(regiao),
      !is.na(sexo),
      !is.na(raca_cor),
      !is.na(idade),
      idade >= 0
    )
  
  # Agrega antes da junção para economizar memória.
  contagens <- dados |>
    count(
      ano, regiao, sexo, raca_cor, idade, categoria,
      name = "obitos"
    ) |>
    left_join(
      dicionario_causas |> select(categoria, causa),
      by = "categoria"
    )
  
  geral <- contagens |>
    group_by(ano, regiao, sexo, raca_cor, idade) |>
    summarise(
      obitos_recontados = sum(obitos),
      .groups = "drop"
    )
  
  selecionadas <- contagens |>
    filter(!is.na(causa)) |>
    group_by(ano, regiao, sexo, raca_cor, idade, causa) |>
    summarise(obitos = sum(obitos), .groups = "drop")
  
  # Registra categorias fora dos cinco grupos.
  # Isso não significa, por si só, erro de classificação.
  nao_selecionadas <- contagens |>
    filter(is.na(causa)) |>
    group_by(ano, categoria) |>
    summarise(obitos = sum(obitos), .groups = "drop")
  
  auditoria <- tibble(
    arquivo = basename(arquivo),
    ano = ano_arquivo,
    registros_lidos = nrow(df),
    registros_validos = nrow(dados),
    obitos_causas_selecionadas = sum(selecionadas$obitos),
    obitos_fora_da_selecao = sum(nao_selecionadas$obitos),
    tem_TIPOBITO = !is.null(tipo)
  )
  
  list(
    geral = geral,
    causas = selecionadas,
    nao_selecionadas = nao_selecionadas,
    auditoria = auditoria
  )
}

# 4. PROCESSAR OS 162 ARQUIVOS ---------------------------------

resultados_causas <- vector("list", nrow(inventario))

for (i in seq_len(nrow(inventario))) {
  resultados_causas[[i]] <- ler_causas(
    arquivo = inventario$arquivo[i],
    ano_arquivo = inventario$ano[i]
  )
}

auditoria_arquivos_causas <- bind_rows(
  map(resultados_causas, "auditoria")
)

geral_recontado <- bind_rows(
  map(resultados_causas, "geral")
) |>
  group_by(ano, regiao, sexo, raca_cor, idade) |>
  summarise(
    obitos_recontados = sum(obitos_recontados),
    .groups = "drop"
  )

causas_regioes <- bind_rows(
  map(resultados_causas, "causas")
) |>
  group_by(ano, regiao, sexo, raca_cor, idade, causa) |>
  summarise(obitos = sum(obitos), .groups = "drop")

categorias_fora_selecao <- bind_rows(
  map(resultados_causas, "nao_selecionadas")
) |>
  group_by(ano, categoria) |>
  summarise(obitos = sum(obitos), .groups = "drop")

rm(resultados_causas)
invisible(gc())

# 5. CONFERIR SE A SELEÇÃO GERAL REPRODUZ A AUDITORIA ------------

controle_geral <- microdados |>
  filter(regiao != "Brasil") |>
  full_join(geral_recontado, by = chaves) |>
  mutate(
    obitos_recontados = replace_na(obitos_recontados, 0L),
    diferenca = obitos_recontados - obitos_microdados
  )

salvar_causas(
  controle_geral,
  "controle_recontagem_obitos_gerais.csv"
)

if (
  anyNA(controle_geral$obitos_microdados) ||
  anyNA(controle_geral$diferenca) ||
  any(controle_geral$diferenca != 0)
) {
  stop("A seleção dos registros divergiu da auditoria anterior.")
}

# 6. GERAR BRASIL E COMPLETAR COMBINAÇÕES COM ZERO ---------------

causas_brasil <- causas_regioes |>
  group_by(ano, sexo, raca_cor, idade, causa) |>
  summarise(obitos = sum(obitos), .groups = "drop") |>
  mutate(regiao = "Brasil")

grade_causas <- crossing(
  grade,
  causa = causas
)

obitos_causas_2019_2024 <- grade_causas |>
  left_join(
    bind_rows(causas_regioes, causas_brasil),
    by = c(chaves, "causa")
  ) |>
  mutate(obitos = replace_na(obitos, 0L)) |>
  select(ano, regiao, sexo, raca_cor, idade, causa, obitos) |>
  arrange(ano, regiao, sexo, raca_cor, idade, causa)

# 7. VERIFICAÇÕES ----------------------------------------------

duplicados_causas <- obitos_causas_2019_2024 |>
  count(ano, regiao, sexo, raca_cor, idade, causa) |>
  filter(n != 1)

# Os cinco grupos são apenas uma parte dos óbitos gerais.
controle_soma_causas <- obitos_causas_2019_2024 |>
  group_by(ano, regiao, sexo, raca_cor, idade) |>
  summarise(
    obitos_causas = sum(obitos),
    .groups = "drop"
  ) |>
  left_join(microdados, by = chaves) |>
  mutate(
    obitos_fora_dos_cinco_grupos =
      obitos_microdados - obitos_causas
  )

controle_brasil_causas <- obitos_causas_2019_2024 |>
  group_by(ano, sexo, raca_cor, idade, causa) |>
  summarise(
    brasil = sum(obitos[regiao == "Brasil"]),
    soma_regioes = sum(obitos[regiao != "Brasil"]),
    diferenca = brasil - soma_regioes,
    .groups = "drop"
  )

stopifnot(
  nrow(obitos_causas_2019_2024) == 30600,
  nrow(duplicados_causas) == 0,
  !anyNA(obitos_causas_2019_2024),
  all(obitos_causas_2019_2024$obitos >= 0),
  !anyNA(controle_soma_causas$obitos_microdados),
  all(controle_soma_causas$obitos_fora_dos_cinco_grupos >= 0),
  all(controle_brasil_causas$diferenca == 0)
)

resumo_brasil_causas <- obitos_causas_2019_2024 |>
  filter(regiao == "Brasil") |>
  group_by(ano, causa) |>
  summarise(obitos = sum(obitos), .groups = "drop")

auditoria_final_causas <- tibble(
  verificacao = c(
    "arquivos_processados",
    "grupos_de_causas",
    "linhas_base_final",
    "linhas_esperadas",
    "combinacoes_duplicadas",
    "valores_ausentes",
    "obitos_negativos",
    "maior_diferenca_recontagem_geral",
    "maior_diferenca_brasil_regioes",
    "combinacoes_causas_acima_total_geral"
  ),
  valor = c(
    nrow(inventario),
    length(causas),
    nrow(obitos_causas_2019_2024),
    30600,
    nrow(duplicados_causas),
    sum(is.na(obitos_causas_2019_2024)),
    sum(obitos_causas_2019_2024$obitos < 0),
    max(abs(controle_geral$diferenca)),
    max(abs(controle_brasil_causas$diferenca)),
    sum(controle_soma_causas$obitos_fora_dos_cinco_grupos < 0)
  )
)

# 8. SALVAR ----------------------------------------------------

salvar_causas(
  obitos_causas_2019_2024,
  "obitos_SIM_causas_2019_2024_empilhados.csv"
)

saveRDS(
  obitos_causas_2019_2024,
  file.path(
    pasta_causas,
    "obitos_SIM_causas_2019_2024_empilhados.rds"
  )
)

salvar_causas(
  auditoria_arquivos_causas,
  "auditoria_arquivos_causas.csv"
)

salvar_causas(
  categorias_fora_selecao,
  "categorias_fora_da_selecao.csv"
)

salvar_causas(
  controle_soma_causas,
  "controle_causas_e_total_geral.csv"
)

salvar_causas(
  controle_brasil_causas,
  "controle_brasil_regioes_causas.csv"
)

salvar_causas(
  resumo_brasil_causas,
  "resumo_brasil_por_ano_causa.csv"
)

salvar_causas(
  auditoria_final_causas,
  "auditoria_final_causas.csv"
)

message("============================================================")
message("TABULAÇÃO POR CAUSAS CONCLUÍDA")
message("Período: anos completos de 2019 a 2024")
message("Faixa inicial: 0–4 anos; faixa final: 80 anos ou mais")
message("Classificação: CAUSABAS e intervalos enviados por Renato")
message("Saídas: ", pasta_causas)
message("============================================================")

print(auditoria_final_causas, n = Inf)
print(resumo_brasil_causas, n = Inf)
print(obitos_causas_2019_2024, n = 20)
