# João Pedro Nossol e Luiz Antônio Gonçalves
# Projeto Final - Integração e análise comparativa de redes complexas (DS879)

library(nanoparquet)
library(stringdist)
library(igraph)

#-------------------------------------------------------------------------------
### Preparação das pastas e funções auxiliares

# Fixa a semente para garantir a reprodutibilidade dos layouts, da detecção de
# comunidades e dos sorteios de falhas aleatórias em qualquer execução.
set.seed(2026)

pasta_dados <- file.path(getwd(), "dados_projeto_final")
pasta_saida <- file.path(getwd(), "resultados_projeto_final")
dir.create(pasta_dados, showWarnings = FALSE, recursive = TRUE)
dir.create(pasta_saida, showWarnings = FALSE, recursive = TRUE)

# Salva todas as tabelas geradas pelo projeto em UTF-8, sem coluna de índices.
salvar_csv <- function(dados, nome_arquivo) {
  write.csv(dados, file.path(pasta_saida, nome_arquivo),
            row.names = FALSE, fileEncoding = "UTF-8")
}

# Baixa um arquivo público apenas se ele ainda não estiver salvo na pasta local.
garantir_arquivo <- function(nome_local, url_origem) {
  destino <- file.path(pasta_dados, nome_local)
  if (!file.exists(destino)) {
    cat("Baixando:", nome_local, "\n")
    download.file(url_origem, destfile = destino, mode = "wb", quiet = TRUE)
  }
  destino
}

################################################################################
### ETAPA 1 - IMPORTAÇÃO E REPRESENTAÇÃO PADRONIZADA DAS REDES
################################################################################

#-------------------------------------------------------------------------------
### Importação unificada de listas de arestas (Exercícios 1, 2 e 3)

# Lê uma lista de arestas (compactada em .zip ou .gz), preserva os IDs originais
# como texto, converte redes direcionadas para não direcionadas quando indicado
# e remove loops e arestas múltiplas logo na entrada.
importar_rede_arestas <- function(nome, dominio, origem_dados, url_origem,
                                  arquivo_local, separador, direcionada_origem,
                                  n_colunas, descricao_nos, descricao_arestas,
                                  atributos_originais) {
  caminho <- garantir_arquivo(arquivo_local, url_origem)

  if (grepl("\\.zip$", caminho)) {
    conteudo_zip <- unzip(caminho, list = TRUE)$Name
    interno <- conteudo_zip[grepl("\\.(edges|mtx|txt)$", conteudo_zip)][1]
    conexao <- unz(caminho, interno)
    on.exit(try(close(conexao), silent = TRUE), add = TRUE)
  } else if (grepl("\\.gz$", caminho)) {
    conexao <- gzfile(caminho, open = "rt")
    on.exit(try(close(conexao), silent = TRUE), add = TRUE)
  } else {
    conexao <- caminho
  }

  # Importa as colunas como texto para preservar os identificadores originais
  # (evitando deslocamentos numéricos em IDs iniciados em zero).
  bruto <- read.table(conexao, header = FALSE, sep = separador,
                      comment.char = "%", quote = "",
                      stringsAsFactors = FALSE, colClasses = "character")

  if (ncol(bruto) < 2 || ncol(bruto) != n_colunas) {
    stop(paste("Formato inesperado de colunas na rede", nome))
  }

  arestas_brutas <- nrow(bruto)
  arestas <- data.frame(origem = bruto[[1]], destino = bruto[[2]],
                        stringsAsFactors = FALSE)
  arestas <- arestas[nzchar(arestas$origem) & nzchar(arestas$destino), ,
                     drop = FALSE]

  grafo_bruto <- graph_from_data_frame(arestas, directed = direcionada_origem)
  nos_brutos <- vcount(grafo_bruto)

  # Padroniza todas as redes como grafos simples e não direcionados para que as
  # métricas topológicas, o K-core e a resiliência sejam diretamente comparáveis.
  grafo <- grafo_bruto
  if (is_directed(grafo)) {
    grafo <- as_undirected(grafo, mode = "collapse")
  }
  grafo <- simplify(grafo, remove.multiple = TRUE, remove.loops = TRUE)

  grafo$nome <- nome
  grafo$dominio <- dominio

  representacao <- data.frame(
    Rede = nome,
    Dominio = dominio,
    Fonte = origem_dados,
    Direcionada_na_origem = direcionada_origem,
    Nos_brutos = nos_brutos,
    Arestas_brutas = arestas_brutas,
    Nos_apos_limpeza = vcount(grafo),
    Arestas_apos_limpeza = ecount(grafo),
    Representacao_nos = descricao_nos,
    Representacao_arestas = descricao_arestas,
    Atributos = atributos_originais,
    stringsAsFactors = FALSE
  )

  list(grafo = grafo, representacao = representacao)
}

#-------------------------------------------------------------------------------
### Importação, limpeza e construção das redes de tweets (Exercício 4)

# Lê os tweets da base Twitter US Airline Sentiment a partir do arquivo local
# ou do pacote fastNaiveBayes, filtrando pela menção da companhia escolhida.
carregar_airline_tweets <- function(mencao) {
  zip_raiz <- file.path(getwd(), "twitterairlinesentiment.zip")
  csv_raiz <- file.path(getwd(), "Tweets.csv")

  if (file.exists(csv_raiz)) {
    dados <- read.csv(csv_raiz, stringsAsFactors = FALSE)
  } else if (file.exists(zip_raiz)) {
    dados <- read.csv(unz(zip_raiz, "Tweets.csv"), stringsAsFactors = FALSE)
  } else {
    url_espelho <- paste0(
      "https://raw.githubusercontent.com/ruchitgandhi/",
      "Twitter-Airline-Sentiment-Analysis/master/Tweets.csv"
    )
    caminho <- garantir_arquivo("Tweets.csv", url_espelho)
    dados <- read.csv(caminho, stringsAsFactors = FALSE)
  }

  selecionados <- dados[grepl(mencao, tolower(as.character(dados$text)),
                              fixed = TRUE), , drop = FALSE]
  data.frame(
    texto = as.character(selecionados$text),
    sentimento = as.character(selecionados$airline_sentiment),
    stringsAsFactors = FALSE
  )
}

# Lê um subconjunto da coleção TweetEval em formato Parquet usando nanoparquet,
# baixando o arquivo oficial do Hugging Face caso não esteja salvo localmente.
carregar_tweeteval <- function(subconjunto = "sentiment", split = "validation") {
  nome_parquet <- paste0(split, "-00000-of-00001.parquet")
  caminho_local <- file.path("tweet_eval", subconjunto, nome_parquet)

  if (file.exists(caminho_local)) {
    dados <- read_parquet(caminho_local)
  } else {
    url_hf <- paste0(
      "https://huggingface.co/datasets/cardiffnlp/tweet_eval/resolve/main/",
      subconjunto, "/", nome_parquet
    )
    caminho_cache <- garantir_arquivo(paste0("tweeteval_", subconjunto, "_", nome_parquet),
                                      url_hf)
    dados <- read_parquet(caminho_cache)
  }

  mapa_rotulos <- c("0" = "negative", "1" = "neutral", "2" = "positive")
  data.frame(
    texto = as.character(dados$text),
    sentimento = unname(mapa_rotulos[as.character(dados$label)]),
    stringsAsFactors = FALSE
  )
}

# Converte para minúsculas e remove links, marcadores de URL do TweetEval,
# menções a usuários, entidades HTML e espaços duplicados.
limpar_textos <- function(textos) {
  limpos <- tolower(textos)
  limpos <- gsub("https?://\\S+|www\\.\\S+|\\{\\{url\\}\\}", " ", limpos)
  limpos <- gsub("\\bhttps?\\b", " ", limpos)
  limpos <- gsub("@\\w+", " ", limpos)
  limpos <- gsub("&[a-z]+;|&#[0-9]+;", " ", limpos)
  limpos <- gsub("\\s+", " ", limpos)
  trimws(limpos)
}

contar_palavras <- function(textos) {
  sapply(strsplit(textos, " "), function(x) sum(nzchar(x)))
}

# Prepara um conjunto de tweets limpos e registra suas estatísticas descritivas.
preparar_conjunto_tweets <- function(nome, origem, tabela_bruta) {
  textos_limpos <- limpar_textos(tabela_bruta$texto)
  validos <- nchar(textos_limpos) > 0
  tabela_bruta <- tabela_bruta[validos, , drop = FALSE]
  textos_limpos <- textos_limpos[validos]

  dados <- data.frame(
    ID_tweet = paste0(nome, "_", seq_len(nrow(tabela_bruta))),
    Conjunto = nome,
    Sentimento = tabela_bruta$sentimento,
    Texto_original = tabela_bruta$texto,
    Texto_limpo = textos_limpos,
    Caracteres = nchar(textos_limpos),
    Palavras = as.integer(contar_palavras(textos_limpos)),
    stringsAsFactors = FALSE
  )

  resumo <- data.frame(
    Conjunto = nome,
    Origem = origem,
    Numero_tweets = nrow(dados),
    Media_caracteres = mean(dados$Caracteres),
    Mediana_caracteres = median(dados$Caracteres),
    DP_caracteres = sd(dados$Caracteres),
    Media_palavras = mean(dados$Palavras),
    Negativos_pct = 100 * mean(dados$Sentimento == "negative"),
    Neutros_pct = 100 * mean(dados$Sentimento == "neutral"),
    Positivos_pct = 100 * mean(dados$Sentimento == "positive"),
    stringsAsFactors = FALSE
  )

  list(dados = dados, resumo = resumo)
}

# Constrói o grafo não direcionado de tweets para um limiar de similaridade.
construir_grafo_tweets <- function(nome, matriz, dados, limiar) {
  adjacencia <- matriz
  adjacencia[adjacencia < limiar] <- 0
  diag(adjacencia) <- 0

  grafo <- graph_from_adjacency_matrix(
    adjacencia, mode = "undirected", weighted = TRUE, diag = FALSE
  )
  V(grafo)$sentimento <- dados$Sentimento
  V(grafo)$texto <- dados$Texto_original
  V(grafo)$texto_limpo <- dados$Texto_limpo
  grafo$nome <- nome
  grafo$dominio <- "Mensagens"
  grafo
}

#-------------------------------------------------------------------------------
### Carregamento das quatro redes estruturais e construção das duas redes de texto

cat("Carregando redes estruturais...\n")

rede_biogrid <- importar_rede_arestas(
  nome = "BioGridMouse",
  dominio = "Biológico",
  origem_dados = "Network Repository (BioGRID)",
  url_origem = "https://nrvis.com/download/data/bio/bio-grid-mouse.zip",
  arquivo_local = "bio-grid-mouse.zip",
  separador = ",",
  direcionada_origem = FALSE,
  n_colunas = 2,
  descricao_nos = "Proteínas/genes de camundongo (Mus musculus)",
  descricao_arestas = "Interações físicas ou genéticas proteína-proteína",
  atributos_originais = "Sem pesos; IDs originais preservados após remoção de arestas repetidas"
)

rede_euroroad <- importar_rede_arestas(
  nome = "EuroRoad",
  dominio = "Tecnológico",
  origem_dados = "Network Repository (E-road)",
  url_origem = "https://nrvis.com/download/data/road/road-euroroad.zip",
  arquivo_local = "road-euroroad.zip",
  separador = "",
  direcionada_origem = FALSE,
  n_colunas = 2,
  descricao_nos = "Cidades conectadas pela malha rodoviária internacional europeia",
  descricao_arestas = "Trechos rodoviários diretos entre cidades",
  atributos_originais = "Grafo espacial não ponderado"
)

rede_facebook <- importar_rede_arestas(
  nome = "Facebook",
  dominio = "Social (amizades)",
  origem_dados = "SNAP Stanford (ego-Facebook)",
  url_origem = "https://snap.stanford.edu/data/facebook_combined.txt.gz",
  arquivo_local = "facebook_combined.txt.gz",
  separador = "",
  direcionada_origem = FALSE,
  n_colunas = 2,
  descricao_nos = "Perfis anonimizados de usuários do Facebook",
  descricao_arestas = "Relações mútuas de amizade entre usuários",
  atributos_originais = "Grafo social não direcionado e conexo"
)

rede_bieber <- importar_rede_arestas(
  nome = "JustinBieber",
  dominio = "Social (retweets)",
  origem_dados = "Network Repository (Retweet)",
  url_origem = "https://nrvis.com/download/data/rt/rt_justinbieber.zip",
  arquivo_local = "rt_justinbieber.zip",
  separador = ",",
  direcionada_origem = TRUE,
  n_colunas = 3,
  descricao_nos = "Contas de usuários do Twitter",
  descricao_arestas = "Interações de retweet associadas ao tópico Justin Bieber",
  atributos_originais = "Timestamp na 3ª coluna (convertido em grafo simples não direcionado)"
)

cat("Processando conjuntos de tweets e matrizes de Levenshtein...\n")

# Conferência do exemplo do Exercício 4 ("Elisabete" vs "Elizabete").
dist_ex <- as.numeric(stringdist("Elisabete", "Elizabete", method = "lv"))
sim_form <- 1 - dist_ex / max(nchar("Elisabete"), nchar("Elizabete"))
sim_pkg <- as.numeric(stringsim("Elisabete", "Elizabete", method = "lv"))
salvar_csv(data.frame(
  Texto_A = "Elisabete", Texto_B = "Elizabete",
  Distancia = dist_ex, Similaridade_formula = sim_form,
  Similaridade_stringsim = sim_pkg, Valores_iguais = isTRUE(all.equal(sim_form, sim_pkg))
), "ex4_exemplo_elisabete.csv")

tweets_virgin <- preparar_conjunto_tweets(
  "VirginAmerica", "Twitter US Airline Sentiment (@virginamerica)",
  carregar_airline_tweets("@virginamerica")
)
tweets_tweeteval <- preparar_conjunto_tweets(
  "TweetEval", "TweetEval Hugging Face (sentiment/validation)",
  carregar_tweeteval("sentiment", "validation")
)

conjuntos_tweets <- list(VirginAmerica = tweets_virgin, TweetEval = tweets_tweeteval)
resumo_tweets <- do.call(rbind, lapply(conjuntos_tweets, `[[`, "resumo"))
salvar_csv(resumo_tweets, "ex4_caracterizacao_tweets.csv")

# Calcula a matriz de similaridade de Levenshtein para os dois conjuntos.
calcular_matriz_tweets <- function(nome, dados) {
  matriz <- stringsimmatrix(dados$Texto_limpo, dados$Texto_limpo, method = "lv")
  rownames(matriz) <- dados$ID_tweet
  colnames(matriz) <- dados$ID_tweet
  pares <- matriz[upper.tri(matriz)]
  qs <- quantile(pares, probs = c(0.25, 0.50, 0.75, 0.90, 0.95, 0.99))

  resumo <- data.frame(
    Conjunto = nome,
    Numero_pares = length(pares),
    Minimo = min(pares),
    Q1 = as.numeric(qs["25%"]),
    Media = mean(pares),
    Mediana = as.numeric(qs["50%"]),
    Q3 = as.numeric(qs["75%"]),
    P95 = as.numeric(qs["95%"]),
    P99 = as.numeric(qs["99%"]),
    Desvio_padrao = sd(pares),
    Maximo = max(pares)
  )
  list(matriz = matriz, pares = pares, resumo = resumo)
}

similaridades_tweets <- lapply(names(conjuntos_tweets), function(nm) {
  calcular_matriz_tweets(nm, conjuntos_tweets[[nm]]$dados)
})
names(similaridades_tweets) <- names(conjuntos_tweets)
salvar_csv(do.call(rbind, lapply(similaridades_tweets, `[[`, "resumo")),
           "ex4_resumo_similaridade.csv")

# Malha de limiares incluindo tanto 0,32 (usado no script Python anterior)
# quanto 0,35 (adotado após revisão integrada) e a faixa de 0,40 a 0,80.
limiares_ex4 <- c(0.30, 0.32, 0.33, 0.35, 0.40, 0.50, 0.60, 0.70, 0.80)
limiar_escolhido <- 0.35

tabela_limiares <- do.call(rbind, lapply(names(conjuntos_tweets), function(nm) {
  do.call(rbind, lapply(limiares_ex4, function(lim) {
    g <- construir_grafo_tweets(nm, similaridades_tweets[[nm]]$matriz,
                                conjuntos_tweets[[nm]]$dados, lim)
    comp <- components(g)
    isol <- sum(degree(g) == 0)
    lcc_n <- max(comp$csize)
    g_con <- delete_vertices(g, degree(g) == 0)
    mod_val <- if (vcount(g_con) > 1 && ecount(g_con) > 0) {
      modularity(cluster_louvain(g_con))
    } else {
      NA_real_
    }
    data.frame(
      Conjunto = nm, Limiar = lim, Nos = vcount(g), Arestas = ecount(g),
      Isolados = isol, Isolados_pct = 100 * isol / vcount(g),
      Componentes = comp$no, Componentes_nao_triviais = sum(comp$csize >= 2),
      Tamanho_LCC = lcc_n, Fracao_LCC_pct = 100 * lcc_n / vcount(g),
      Modularidade = mod_val
    )
  }))
}))
salvar_csv(tabela_limiares, "ex4_teste_limiares.csv")

# Constrói as duas redes finais de mensagens no limiar revisado (0,35) e as
# incorpora à lista única de redes do projeto.
grafo_virgin <- construir_grafo_tweets(
  "VirginAmerica", similaridades_tweets$VirginAmerica$matriz,
  conjuntos_tweets$VirginAmerica$dados, limiar_escolhido
)
grafo_tweeteval <- construir_grafo_tweets(
  "TweetEval", similaridades_tweets$TweetEval$matriz,
  conjuntos_tweets$TweetEval$dados, limiar_escolhido
)

rep_virgin <- data.frame(
  Rede = "VirginAmerica", Dominio = "Mensagens",
  Fonte = "Twitter US Airline Sentiment (@virginamerica)",
  Direcionada_na_origem = FALSE, Nos_brutos = vcount(grafo_virgin),
  Arestas_brutas = ecount(grafo_virgin), Nos_apos_limpeza = vcount(grafo_virgin),
  Arestas_apos_limpeza = ecount(grafo_virgin),
  Representacao_nos = "Tweets dirigidos à companhia Virgin America",
  Representacao_arestas = "Pares de tweets com similaridade de Levenshtein >= 0,35",
  Atributos = "Sentimento (negativo/neutro/positivo), texto limpo e peso de similaridade",
  stringsAsFactors = FALSE
)

rep_tweeteval <- data.frame(
  Rede = "TweetEval", Dominio = "Mensagens",
  Fonte = "TweetEval Hugging Face (sentiment/validation)",
  Direcionada_na_origem = FALSE, Nos_brutos = vcount(grafo_tweeteval),
  Arestas_brutas = ecount(grafo_tweeteval), Nos_apos_limpeza = vcount(grafo_tweeteval),
  Arestas_apos_limpeza = ecount(grafo_tweeteval),
  Representacao_nos = "Tweets em inglês de assuntos gerais (validação SemEval)",
  Representacao_arestas = "Pares de tweets com similaridade de Levenshtein >= 0,35",
  Atributos = "Sentimento (negativo/neutro/positivo), texto limpo e peso de similaridade",
  stringsAsFactors = FALSE
)

todas_redes <- list(
  BioGridMouse = rede_biogrid$grafo,
  EuroRoad = rede_euroroad$grafo,
  Facebook = rede_facebook$grafo,
  JustinBieber = rede_bieber$grafo,
  VirginAmerica = grafo_virgin,
  TweetEval = grafo_tweeteval
)
nomes_redes <- names(todas_redes)

tabela_representacao <- rbind(
  rede_biogrid$representacao,
  rede_euroroad$representacao,
  rede_facebook$representacao,
  rede_bieber$representacao,
  rep_virgin,
  rep_tweeteval
)
salvar_csv(tabela_representacao, "etapa1_representacao_redes.csv")

################################################################################
### ETAPA 2 - FUNÇÕES UNIFICADAS DE CARACTERIZAÇÃO, HUBS E COMUNIDADES
################################################################################

#-------------------------------------------------------------------------------
### Caracterização topológica global, hubs e Louvain (escrita uma única vez)

# Aplica exatamente o mesmo protocolo de métricas globais, centralidades
# (Grau e Betweenness), decomposição K-core e comunidades de Louvain a
# qualquer rede do projeto.
analisar_estrutura_rede <- function(grafo) {
  nome <- grafo$nome
  dominio <- grafo$dominio
  cat("Analisando estrutura e centralidades:", nome, "\n")

  graus <- degree(grafo)
  isolados <- sum(graus == 0)
  comp <- components(grafo)
  id_lcc <- which.max(comp$csize)
  lcc <- induced_subgraph(grafo, vids = which(comp$membership == id_lcc))

  # Usa weights = NA nas distâncias para medir caminhos topológicos em número
  # de arestas, evitando inverter os pesos de similaridade nas redes de texto.
  diametro_lcc <- if (vcount(lcc) > 1) {
    diameter(lcc, directed = FALSE, weights = NA)
  } else {
    0
  }
  caminho_medio_lcc <- if (vcount(lcc) > 1) {
    mean_distance(lcc, directed = FALSE, unconnected = FALSE, weights = NA)
  } else {
    NA_real_
  }

  # Calcula a intermediação sem pesos em toda a rede e identifica os cinco
  # principais atores segundo o grau e segundo a betweenness.
  intermediacao <- betweenness(grafo, directed = FALSE, weights = NA)
  ids <- V(grafo)$name

  ord_grau <- head(order(-graus, -intermediacao, ids), 5)
  ord_bet <- head(order(-intermediacao, -graus, ids), 5)
  coincidencia_top5 <- length(intersect(ids[ord_grau], ids[ord_bet]))

  top5_grau <- data.frame(
    Rede = nome, Criterio = "Grau", Posicao = 1:5,
    ID_no = ids[ord_grau], Grau = as.integer(graus[ord_grau]),
    Betweenness = as.numeric(intermediacao[ord_grau]),
    stringsAsFactors = FALSE
  )
  top5_bet <- data.frame(
    Rede = nome, Criterio = "Betweenness", Posicao = 1:5,
    ID_no = ids[ord_bet], Grau = as.integer(graus[ord_bet]),
    Betweenness = as.numeric(intermediacao[ord_bet]),
    stringsAsFactors = FALSE
  )

  # Calcula coreness, núcleo máximo (k-max) e os 5 nós de maior grau interno
  # dentro do próprio subgrafo k-max.
  valores_core <- coreness(grafo)
  k_max <- max(valores_core)
  nucleo <- induced_subgraph(grafo, vids = which(valores_core == k_max))
  graus_nucleo <- degree(nucleo)
  ids_nucleo <- V(nucleo)$name
  graus_rede_nucleo <- graus[match(ids_nucleo, ids)]
  ord_nuc <- head(order(-graus_nucleo, -graus_rede_nucleo, ids_nucleo), 5)

  top5_nucleo <- data.frame(
    Rede = nome, K_max = as.integer(k_max), Posicao = seq_along(ord_nuc),
    ID_no = ids_nucleo[ord_nuc],
    Grau_na_rede = as.integer(graus_rede_nucleo[ord_nuc]),
    Grau_no_nucleo = as.integer(graus_nucleo[ord_nuc]),
    Grau_relativo_nucleo = graus_nucleo[ord_nuc] / max(1, vcount(nucleo) - 1),
    stringsAsFactors = FALSE
  )

  # Detecta comunidades com Louvain tanto na LCC quanto no subgrafo conectado
  # sem isolados, registrando a modularidade para comparação entre domínios.
  set.seed(2026)
  com_lcc <- cluster_louvain(lcc, weights = NA)
  g_sem_isolados <- delete_vertices(grafo, graus == 0)
  set.seed(2026)
  com_conectado <- if (ecount(g_sem_isolados) > 0) {
    cluster_louvain(g_sem_isolados)
  } else {
    com_lcc
  }

  metricas <- data.frame(
    Rede = nome,
    Dominio = dominio,
    Ordem_nos = vcount(grafo),
    Nos_conectados = vcount(grafo) - isolados,
    Isolados = isolados,
    Tamanho_arestas = ecount(grafo),
    Grau_medio = mean(graus),
    Grau_maximo = max(graus),
    Densidade = edge_density(grafo, loops = FALSE),
    Componentes = comp$no,
    Tamanho_LCC = vcount(lcc),
    Fracao_LCC_pct = 100 * vcount(lcc) / vcount(grafo),
    Diametro_LCC = diametro_lcc,
    Caminho_medio_LCC = caminho_medio_lcc,
    Transitividade_global = transitivity(grafo, type = "global"),
    Assortatividade_grau = assortativity_degree(grafo, directed = FALSE),
    K_max = as.integer(k_max),
    Nos_kmax = vcount(nucleo),
    Fracao_kmax_pct = 100 * vcount(nucleo) / vcount(grafo),
    Densidade_kmax = edge_density(nucleo, loops = FALSE),
    Comunidades_LCC = length(com_lcc),
    Modularidade_LCC = modularity(com_lcc),
    Comunidades_conectadas = length(com_conectado),
    Modularidade_conectada = modularity(com_conectado),
    Coincidencia_top5_hubs = coincidencia_top5,
    stringsAsFactors = FALSE
  )

  list(
    metricas = metricas,
    graus = graus,
    intermediacao = intermediacao,
    coreness = valores_core,
    k_max = k_max,
    nucleo = nucleo,
    lcc = lcc,
    com_lcc = com_lcc,
    g_sem_isolados = g_sem_isolados,
    com_conectado = com_conectado,
    top5_grau = top5_grau,
    top5_bet = top5_bet,
    top5_nucleo = top5_nucleo
  )
}

analises <- lapply(todas_redes, analisar_estrutura_rede)
names(analises) <- nomes_redes

tabela_metricas <- do.call(rbind, lapply(analises, `[[`, "metricas"))
tabela_hubs <- do.call(rbind, c(
  lapply(analises, `[[`, "top5_grau"),
  lapply(analises, `[[`, "top5_bet")
))
tabela_kcore_top5 <- do.call(rbind, lapply(analises, `[[`, "top5_nucleo"))

salvar_csv(tabela_metricas, "etapa2_metricas_globais_todas_redes.csv")
salvar_csv(tabela_hubs, "etapa2_top5_hubs_todas_redes.csv")
salvar_csv(tabela_kcore_top5, "etapa3_top5_nucleo_todas_redes.csv")

cat("\nTabela comparativa de todas as redes:\n")
print(tabela_metricas[, c("Rede", "Dominio", "Ordem_nos", "Tamanho_arestas",
                          "Densidade", "Diametro_LCC", "Transitividade_global",
                          "Assortatividade_grau", "K_max", "Fracao_kmax_pct",
                          "Modularidade_LCC")],
      row.names = FALSE, digits = 4)

################################################################################
### ETAPA 3 - FUNÇÃO UNIFICADA DE SIMULAÇÃO DE RESILIÊNCIA
################################################################################

#-------------------------------------------------------------------------------
### Remoção progressiva de nós: ataque por betweenness vs falha aleatória

# Mede o tamanho da LCC e o caminho médio na LCC após cada passo de remoção.
medir_estado_rede <- function(grafo, n_inicial, lcc_inicial) {
  if (vcount(grafo) == 0) {
    return(data.frame(Nos_restantes = 0L, Componentes = 0L, LCC_nos = 0L,
                      LCC_pct_inicial = 0, Caminho_medio_LCC = NA_real_))
  }
  comp <- components(grafo)
  membros <- which(comp$membership == which.max(comp$csize))
  n_lcc <- length(membros)
  apl <- if (n_lcc > 1) {
    mean_distance(induced_subgraph(grafo, vids = membros),
                  directed = FALSE, unconnected = FALSE, weights = NA)
  } else {
    NA_real_
  }
  data.frame(
    Nos_restantes = vcount(grafo),
    Componentes = comp$no,
    LCC_nos = n_lcc,
    LCC_pct_inicial = 100 * n_lcc / lcc_inicial,
    Caminho_medio_LCC = as.numeric(apl)
  )
}

simular_sequencia <- function(grafo, nome, estrategia, alvos, rep_id, estado0) {
  n_ini <- vcount(grafo)
  lcc_ini <- estado0$LCC_nos
  passos <- vector("list", length(alvos) + 1L)
  passos[[1]] <- cbind(
    data.frame(Rede = nome, Estrategia = estrategia, Repeticao = rep_id,
               Remocoes = 0L, ID_removido = NA_character_,
               stringsAsFactors = FALSE),
    estado0
  )

  g_atual <- grafo
  for (i in seq_along(alvos)) {
    alvo <- as.character(alvos[i])
    g_atual <- delete_vertices(g_atual, v = match(alvo, V(g_atual)$name))
    med <- medir_estado_rede(g_atual, n_ini, lcc_ini)
    passos[[i + 1L]] <- cbind(
      data.frame(Rede = nome, Estrategia = estrategia, Repeticao = rep_id,
                 Remocoes = i, ID_removido = alvo, stringsAsFactors = FALSE),
      med
    )
  }
  do.call(rbind, passos)
}

media_finita <- function(x) {
  x <- x[is.finite(x)]
  if (length(x) == 0) NA_real_ else mean(x)
}

dp_finito <- function(x) {
  x <- x[is.finite(x)]
  if (length(x) < 2) 0 else sd(x)
}

# Executa o protocolo de 10 ataques direcionados (maior betweenness) e 5
# repetições de 10 falhas aleatórias em qualquer rede analisada.
simular_resiliencia_rede <- function(nome, grafo, info) {
  cat("Simulando resiliência sob estresse:", nome, "\n")
  ids <- V(grafo)$name
  ord_alvos <- head(order(-info$intermediacao, -info$graus, ids), 10)
  alvos_ataque <- ids[ord_alvos]

  top10_alvos <- data.frame(
    Rede = nome,
    Ordem_ataque = seq_along(ord_alvos),
    ID_no = alvos_ataque,
    Grau = as.integer(info$graus[ord_alvos]),
    Betweenness = as.numeric(info$intermediacao[ord_alvos]),
    Coreness = as.integer(info$coreness[ord_alvos]),
    K_max = as.integer(info$k_max),
    Pertence_ao_kmax = info$coreness[ord_alvos] == info$k_max,
    Esta_no_top5_nucleo = alvos_ataque %in% info$top5_nucleo$ID_no,
    stringsAsFactors = FALSE
  )

  lcc_ini <- vcount(info$lcc)
  estado0 <- medir_estado_rede(grafo, vcount(grafo), lcc_ini)
  ataque <- simular_sequencia(grafo, nome, "Direcionado", alvos_ataque, 1L, estado0)

  set.seed(2026)
  reps_aleat <- lapply(1:5, function(r) {
    sorteados <- sample(ids, 10L, replace = FALSE)
    simular_sequencia(grafo, nome, "Aleatorio", sorteados, r, estado0)
  })
  aleat_bruto <- do.call(rbind, reps_aleat)

  medias_aleat <- do.call(rbind, lapply(0:10, function(p) {
    sub <- aleat_bruto[aleat_bruto$Remocoes == p, , drop = FALSE]
    data.frame(
      Rede = nome, Remocoes = p,
      LCC_nos_media = media_finita(sub$LCC_nos),
      LCC_pct_media = media_finita(sub$LCC_pct_inicial),
      LCC_pct_dp = dp_finito(sub$LCC_pct_inicial),
      APL_media = media_finita(sub$Caminho_medio_LCC),
      APL_dp = dp_finito(sub$Caminho_medio_LCC)
    )
  }))

  fim_atq <- ataque[ataque$Remocoes == 10, ]
  fim_ale <- medias_aleat[medias_aleat$Remocoes == 10, ]
  quedas <- diff(ataque$LCC_nos)
  idx_queda <- which.min(quedas) + 1L
  pico_apl <- which.max(ataque$Caminho_medio_LCC)

  resumo <- data.frame(
    Rede = nome,
    Dominio = grafo$dominio,
    Nos_totais = vcount(grafo),
    Fracao_10_nos_pct = 100 * 10 / vcount(grafo),
    LCC_inicial = lcc_ini,
    LCC_final_ataque = fim_atq$LCC_nos,
    Perda_LCC_ataque_pct = 100 - fim_atq$LCC_pct_inicial,
    LCC_final_aleatorio = fim_ale$LCC_nos_media,
    Perda_LCC_aleatorio_pct = 100 - fim_ale$LCC_pct_media,
    APL_inicial = estado0$Caminho_medio_LCC,
    APL_pico_ataque = ataque$Caminho_medio_LCC[pico_apl],
    Passo_pico_APL = ataque$Remocoes[pico_apl],
    APL_final_ataque = fim_atq$Caminho_medio_LCC,
    APL_final_aleatorio = fim_ale$APL_media,
    Alvos_no_kmax = sum(top10_alvos$Pertence_ao_kmax),
    Alvos_no_top5_nucleo = sum(top10_alvos$Esta_no_top5_nucleo),
    Passo_maior_queda = ataque$Remocoes[idx_queda],
    No_maior_queda = ataque$ID_removido[idx_queda],
    Magnitude_maior_queda = -quedas[idx_queda - 1L],
    stringsAsFactors = FALSE
  )

  list(ataque = ataque, medias_aleat = medias_aleat,
       top10 = top10_alvos, resumo = resumo)
}

resiliencia <- lapply(nomes_redes, function(nm) {
  simular_resiliencia_rede(nm, todas_redes[[nm]], analises[[nm]])
})
names(resiliencia) <- nomes_redes

tabela_resiliencia <- do.call(rbind, lapply(resiliencia, `[[`, "resumo"))
tabela_top10_ataque <- do.call(rbind, lapply(resiliencia, `[[`, "top10"))
salvar_csv(tabela_resiliencia, "etapa3_resumo_resiliencia_todas_redes.csv")
salvar_csv(tabela_top10_ataque, "etapa3_top10_alvos_betweenness.csv")

cat("\nResumo da simulação de resiliência (todas as 6 redes):\n")
print(tabela_resiliencia[, c("Rede", "LCC_inicial", "LCC_final_ataque",
                             "Perda_LCC_ataque_pct", "Perda_LCC_aleatorio_pct",
                             "Alvos_no_kmax", "Alvos_no_top5_nucleo")],
      row.names = FALSE, digits = 4)

#-------------------------------------------------------------------------------
### Tabela síntese integrada (Etapa 4) e detalhes das comunidades de tweets

sintese_integrada <- merge(
  tabela_metricas,
  tabela_resiliencia[, c("Rede", "Perda_LCC_ataque_pct", "Perda_LCC_aleatorio_pct",
                         "Alvos_no_kmax", "Alvos_no_top5_nucleo",
                         "No_maior_queda", "Magnitude_maior_queda")],
  by = "Rede", sort = FALSE
)
sintese_integrada <- sintese_integrada[match(nomes_redes, sintese_integrada$Rede), ]
salvar_csv(sintese_integrada, "etapa4_sintese_comparativa_6_redes.csv")

# Exporta a composição de sentimento e exemplos das maiores comunidades de tweets.
traducao_sent <- c(negative = "negativo", neutral = "neutro", positive = "positivo")
resumir_comunidades_tweets <- function(nm) {
  g_con <- analises[[nm]]$g_sem_isolados
  com <- analises[[nm]]$com_conectado
  memb <- membership(com)
  ids_c <- sort(unique(memb))

  tab <- do.call(rbind, lapply(ids_c, function(cid) {
    idx <- which(memb == cid)
    s <- factor(V(g_con)$sentimento[idx], levels = c("negative", "neutral", "positive"))
    cnt <- table(s)
    princ <- names(which.max(cnt))
    data.frame(
      Conjunto = nm, Comunidade = as.integer(cid), Tamanho = length(idx),
      Negativos = as.integer(cnt["negative"]),
      Neutros = as.integer(cnt["neutral"]),
      Positivos = as.integer(cnt["positive"]),
      Predominante = unname(traducao_sent[princ]),
      Pureza_pct = 100 * max(cnt) / length(idx),
      stringsAsFactors = FALSE
    )
  }))
  tab <- tab[order(-tab$Tamanho), , drop = FALSE]
  rownames(tab) <- NULL
  salvar_csv(tab, paste0("ex4_comunidades_", nm, ".csv"))

  # Seleciona os tweets de maior grau nas cinco maiores comunidades.
  top_c <- head(tab$Comunidade, 5)
  graus_c <- degree(g_con)
  ex <- do.call(rbind, lapply(top_c, function(cid) {
    idx <- which(memb == cid)
    sel <- idx[head(order(-graus_c[idx]), 4)]
    data.frame(
      Conjunto = nm, Comunidade = as.integer(cid),
      ID_tweet = V(g_con)$name[sel], Grau = as.integer(graus_c[sel]),
      Sentimento = V(g_con)$sentimento[sel], Texto = V(g_con)$texto[sel],
      stringsAsFactors = FALSE
    )
  }))
  salvar_csv(ex, paste0("ex4_exemplos_comunidades_", nm, ".csv"))
  tab
}

com_tweets_virgin <- resumir_comunidades_tweets("VirginAmerica")
com_tweets_eval <- resumir_comunidades_tweets("TweetEval")

################################################################################
### ETAPA 4 - GERAÇÃO PADRONIZADA DE TODAS AS FIGURAS DO RELATÓRIO
################################################################################

#-------------------------------------------------------------------------------
### Cálculo único de layouts para consistência visual entre as figuras

calcular_layout_padrao <- function(grafo) {
  set.seed(2026)
  pos <- if (vcount(grafo) > 1500) {
    layout_with_drl(grafo)
  } else {
    layout_with_fr(grafo)
  }
  norm_coords(pos, xmin = -1, xmax = 1, ymin = -1, ymax = 1)
}

redes_estruturais <- c("BioGridMouse", "EuroRoad", "Facebook", "JustinBieber")

layouts_completos <- lapply(redes_estruturais, function(nm) {
  calcular_layout_padrao(todas_redes[[nm]])
})
names(layouts_completos) <- redes_estruturais

layouts_lcc <- lapply(redes_estruturais, function(nm) {
  calcular_layout_padrao(analises[[nm]]$lcc)
})
names(layouts_lcc) <- redes_estruturais

#-------------------------------------------------------------------------------
### Figura 1 (Exercício 1) - Representação visual das 4 redes estruturais

png(file.path(pasta_saida, "fig1_representacao_estruturais.png"),
    width = 2800, height = 2200, res = 210)
par(mfrow = c(2, 2), mar = c(1.5, 1.5, 3.2, 1.5))
cores_dominio <- c(
  BioGridMouse = "#2B8CBE",
  EuroRoad = "#1B9E77",
  Facebook = "#7570B3",
  JustinBieber = "#D95F02"
)
for (nm in redes_estruturais) {
  g <- todas_redes[[nm]]
  gr <- analises[[nm]]$graus
  tam <- pmin(7.5, 1.4 + 0.85 * log1p(gr))
  plot(g, layout = layouts_completos[[nm]], rescale = FALSE, vertex.label = NA,
       vertex.size = tam, vertex.color = adjustcolor(cores_dominio[nm], 0.82),
       vertex.frame.color = NA,
       edge.color = adjustcolor("#666666", alpha.f = if (ecount(g) > 10000) 0.06 else 0.22),
       edge.width = 0.4,
       main = sprintf("%s (%s | V = %d, E = %d)", nm, g$dominio, vcount(g), ecount(g)))
}
dev.off()

#-------------------------------------------------------------------------------
### Figura 2 (Exercício 2) - Comunidades de Louvain e Top-5 hubs (LCC)

png(file.path(pasta_saida, "fig2_comunidades_hubs_lcc.png"),
    width = 2800, height = 2200, res = 210)
par(mfrow = c(2, 2), mar = c(1.5, 1.5, 3.2, 1.5))
paleta_base <- c("#1B9E77", "#D95F02", "#7570B3", "#E7298A", "#66A61E",
                 "#E6AB02", "#A6761D", "#377EB8", "#984EA3", "#4DAF4A")
for (nm in redes_estruturais) {
  lcc <- analises[[nm]]$lcc
  com <- analises[[nm]]$com_lcc
  memb <- membership(com)
  n_c <- max(memb)
  pal <- colorRampPalette(paleta_base)(max(n_c, 2))
  gr <- degree(lcc)
  top_bet_ids <- analises[[nm]]$top5_bet$ID_no
  destaque <- V(lcc)$name %in% top_bet_ids
  tam <- ifelse(destaque, 7.5, pmin(5.8, 1.4 + 0.75 * log1p(gr)))

  plot(lcc, layout = layouts_lcc[[nm]], rescale = FALSE,
       vertex.label = ifelse(destaque, V(lcc)$name, NA),
       vertex.label.cex = 0.65, vertex.label.font = 2, vertex.label.color = "#111111",
       vertex.size = tam, vertex.color = pal[memb],
       vertex.frame.color = ifelse(destaque, "#000000", NA),
       edge.color = adjustcolor("#777777", alpha.f = if (ecount(lcc) > 10000) 0.05 else 0.20),
       edge.width = 0.4,
       main = sprintf("%s | Louvain na LCC (%d grupos, Q = %.3f)",
                      nm, length(com), modularity(com)))
  legend("bottomleft", legend = "Borda preta + rótulo: Top-5 Betweenness",
         pch = 21, pt.bg = "#FFFFFF", col = "#000000", pt.cex = 1.2,
         cex = 0.72, bty = "n")
}
dev.off()

#-------------------------------------------------------------------------------
### Figura 3 (Exercício 3) - Decomposição K-core nas 4 redes estruturais

png(file.path(pasta_saida, "fig3_kcore_estruturais.png"),
    width = 2800, height = 2200, res = 210)
par(mfrow = c(2, 2), mar = c(1.5, 1.5, 3.2, 1.5))
for (nm in redes_estruturais) {
  g <- todas_redes[[nm]]
  vc <- analises[[nm]]$coreness
  kmax <- analises[[nm]]$k_max
  niveis <- sort(unique(vc))
  pal_k <- colorRampPalette(c("#440154", "#21918C", "#FDE725"))(length(niveis))
  cores_k <- pal_k[match(vc, niveis)]
  gr <- analises[[nm]]$graus
  tam <- pmin(7.0, 1.4 + 0.80 * log1p(gr))

  plot(g, layout = layouts_completos[[nm]], rescale = FALSE, vertex.label = NA,
       vertex.size = tam, vertex.color = cores_k, vertex.frame.color = NA,
       edge.color = adjustcolor("#777777", alpha.f = if (ecount(g) > 10000) 0.05 else 0.18),
       edge.width = 0.4,
       main = sprintf("%s | K-core (k-max = %d, núcleo = %.1f%% dos nós)",
                      nm, kmax, 100 * sum(vc == kmax) / vcount(g)))

  # Exibe até 5 faixas na legenda para manter a leitura limpa mesmo quando k-max é alto.
  idx_leg <- unique(round(seq(1, length(niveis), length.out = min(5, length(niveis)))))
  legend("bottomleft", legend = paste0("k = ", niveis[idx_leg]),
         pch = 21, pt.bg = pal_k[idx_leg], col = "grey40",
         pt.cex = 1.25, cex = 0.72, bty = "n")
}
dev.off()

#-------------------------------------------------------------------------------
### Figuras 4 e 5 (Exercício 3 + 4) - Resiliência nas 6 redes do projeto

plotar_painel_resiliencia <- function(nm, metrica = c("LCC", "APL")) {
  metrica <- match.arg(metrica)
  atq <- resiliencia[[nm]]$ataque
  ale <- resiliencia[[nm]]$medias_aleat
  x <- 0:10

  if (metrica == "LCC") {
    y_atq <- atq$LCC_pct_inicial
    y_ale <- ale$LCC_pct_media
    dp <- ale$LCC_pct_dp
    yl <- c(0, 106)
    rot_y <- "LCC (% da LCC inicial)"
  } else {
    y_atq <- atq$Caminho_medio_LCC
    y_ale <- ale$APL_media
    dp <- ale$APL_dp
    vals <- c(y_atq, y_ale - dp, y_ale + dp)
    vals <- vals[is.finite(vals)]
    rng <- range(vals)
    mrg <- max(0.15, diff(rng) * 0.14)
    yl <- c(max(0, rng[1] - mrg), rng[2] + mrg)
    rot_y <- "Caminho médio na LCC"
  }

  plot(x, y_atq, type = "n", xlim = c(0, 10), ylim = yl, xaxt = "n",
       xlab = "Nós removidos", ylab = rot_y,
       main = sprintf("%s (%s)", nm, todas_redes[[nm]]$dominio), cex.main = 0.95)
  axis(1, at = 0:10)
  grid(col = "#E0E0E0")

  inf <- y_ale - dp
  sup <- y_ale + dp
  if (all(is.finite(inf)) && all(is.finite(sup))) {
    polygon(c(x, rev(x)), c(inf, rev(sup)),
            col = adjustcolor("#377EB8", alpha.f = 0.18), border = NA)
  }
  lines(x, y_ale, type = "o", lwd = 2.0, pch = 16, cex = 0.75, col = "#377EB8")
  lines(x, y_atq, type = "o", lwd = 2.0, pch = 17, cex = 0.75, col = "#D95F02")
  legend("bottomleft",
         legend = c("Ataque (betweenness)", "Aleatório (média +/- DP)"),
         col = c("#D95F02", "#377EB8"), lty = 1, lwd = 2, pch = c(17, 16),
         cex = 0.68, bty = "n")
}

png(file.path(pasta_saida, "fig4_resiliencia_lcc_6_redes.png"),
    width = 3000, height = 1900, res = 210)
par(mfrow = c(2, 3), mar = c(4.2, 4.4, 3.0, 1.2))
for (nm in nomes_redes) plotar_painel_resiliencia(nm, "LCC")
dev.off()

png(file.path(pasta_saida, "fig5_resiliencia_caminho_medio_6_redes.png"),
    width = 3000, height = 1900, res = 210)
par(mfrow = c(2, 3), mar = c(4.2, 4.4, 3.0, 1.2))
for (nm in nomes_redes) plotar_painel_resiliencia(nm, "APL")
dev.off()

#-------------------------------------------------------------------------------
### Figura 6 (Exercício 4) - Histogramas de Levenshtein e sensibilidade ao limiar

png(file.path(pasta_saida, "fig6_tweets_similaridade_limiares.png"),
    width = 2800, height = 2000, res = 210)
par(mfrow = c(2, 2), mar = c(4.3, 4.6, 3.2, 1.4))

for (nm in names(conjuntos_tweets)) {
  pares <- similaridades_tweets[[nm]]$pares
  hist(pares, breaks = 45, xlim = c(0, 1),
       col = adjustcolor("#377EB8", 0.75), border = "white",
       xlab = "Similaridade de Levenshtein", ylab = "Frequência (pares)",
       main = paste(nm, "- Distribuição das similaridades"))
  abline(v = mean(pares), col = "#D95F02", lwd = 2)
  abline(v = 0.32, col = "#7570B3", lwd = 1.8, lty = 3)
  abline(v = 0.35, col = "#E7298A", lwd = 2, lty = 2)
  legend("topright",
         legend = c(sprintf("Média = %.3f", mean(pares)),
                    "Limiar anterior (0,32)", "Limiar revisado (0,35)"),
         col = c("#D95F02", "#7570B3", "#E7298A"), lty = c(1, 3, 2), lwd = 2,
         cex = 0.74, bty = "n")
}

for (nm in names(conjuntos_tweets)) {
  sub <- tabela_limiares[tabela_limiares$Conjunto == nm, ]
  plot(sub$Limiar, sub$Isolados_pct, type = "n", ylim = c(0, 105), xaxt = "n",
       xlab = "Limiar de similaridade", ylab = "Percentual dos tweets (%)",
       main = paste(nm, "- Transição de conectividade"))
  axis(1, at = c(0.30, 0.35, 0.40, 0.50, 0.60, 0.70, 0.80))
  grid(col = "#E0E0E0")
  lines(sub$Limiar, sub$Isolados_pct, type = "o", lwd = 2, pch = 16, col = "#D95F02")
  lines(sub$Limiar, sub$Fracao_LCC_pct, type = "o", lwd = 2, pch = 17, col = "#377EB8")
  abline(v = 0.32, col = "#7570B3", lwd = 1.6, lty = 3)
  abline(v = 0.35, col = "#E7298A", lwd = 1.8, lty = 2)
  legend("right",
         legend = c("Tweets isolados (%)", "LCC (%)", "Limiar 0,32", "Limiar 0,35"),
         col = c("#D95F02", "#377EB8", "#7570B3", "#E7298A"),
         lty = c(1, 1, 3, 2), lwd = 2, pch = c(16, 17, NA, NA),
         cex = 0.72, bty = "n")
}
dev.off()

#-------------------------------------------------------------------------------
### Figura 7 (Exercício 4) - Comunidades e sentimento nas redes de tweets

# Ajusta verticalmente os rótulos das comunidades para evitar sobreposição,
# incorporando a estratégia usada no script em Python do Exercício 4.
deslocar_rotulos <- function(xs, ys, textos) {
  passos <- c(0, as.vector(rbind(1:12, -(1:12))) * 0.085)
  caixas <- list()
  res_x <- numeric(length(textos))
  res_y <- numeric(length(textos))

  for (i in seq_along(textos)) {
    for (dy in passos) {
      yt <- ys[i] + dy
      caixa <- c(xs[i] - 0.24, yt - 0.055, xs[i] + 0.24, yt + 0.055)
      bate <- any(vapply(caixas, function(outra) {
        !(caixa[3] < outra[1] || caixa[1] > outra[3] ||
          caixa[4] < outra[2] || caixa[2] > outra[4])
      }, logical(1)))
      if (!bate) {
        caixas[[length(caixas) + 1L]] <- caixa
        res_x[i] <- xs[i]
        res_y[i] <- yt
        break
      }
    }
  }
  list(x = res_x, y = res_y, texto = textos)
}

cores_sentimento <- c(negative = "#D95F02", neutral = "#7570B3", positive = "#1B9E77")

png(file.path(pasta_saida, "fig7_redes_tweets_comunidades_sentimentos.png"),
    width = 2800, height = 2200, res = 210)
par(mfrow = c(2, 2), mar = c(1.5, 1.5, 3.2, 1.5))

for (nm in c("VirginAmerica", "TweetEval")) {
  g_con <- analises[[nm]]$g_sem_isolados
  com <- analises[[nm]]$com_conectado
  memb <- membership(com)
  pos <- calcular_layout_padrao(g_con)
  gr <- degree(g_con)
  tam <- pmin(8.0, 2.0 + 0.95 * log1p(gr))
  pal <- colorRampPalette(paleta_base)(max(memb))

  tab_c <- if (nm == "VirginAmerica") com_tweets_virgin else com_tweets_eval
  top6 <- head(tab_c, 6)
  cx <- vapply(top6$Comunidade, function(cid) mean(pos[memb == cid, 1]), numeric(1))
  cy <- vapply(top6$Comunidade, function(cid) mean(pos[memb == cid, 2]), numeric(1))
  txt <- sprintf("C%d: %s (%.0f%%)", top6$Comunidade, top6$Predominante, top6$Pureza_pct)
  rot <- deslocar_rotulos(cx, cy, txt)

  plot(g_con, layout = pos, rescale = FALSE, vertex.label = NA,
       vertex.size = tam, vertex.color = pal[memb], vertex.frame.color = NA,
       edge.color = adjustcolor("#777777", 0.25), edge.width = 0.5,
       main = sprintf("%s | Comunidades Louvain (limiar = 0,35, Q = %.3f)",
                      nm, modularity(com)))
  text(rot$x, rot$y, rot$texto, font = 2, cex = 0.72, col = "#111111")

  plot(g_con, layout = pos, rescale = FALSE, vertex.label = NA,
       vertex.size = tam,
       vertex.color = unname(cores_sentimento[V(g_con)$sentimento]),
       vertex.frame.color = NA,
       edge.color = adjustcolor("#777777", 0.25), edge.width = 0.5,
       main = sprintf("%s | Sentimento dos tweets conectados", nm))
  legend("bottomleft", legend = c("Negativo", "Neutro", "Positivo"),
         pch = 21, pt.bg = unname(cores_sentimento), col = "grey40",
         pt.cex = 1.35, cex = 0.78, bty = "n")
}
dev.off()

#-------------------------------------------------------------------------------
### Figura 8 (Etapa 4) - Síntese comparativa entre domínios

png(file.path(pasta_saida, "fig8_sintese_dominios.png"),
    width = 2800, height = 1750, res = 210)
par(mfrow = c(2, 2), mar = c(5.8, 4.6, 3.0, 1.2))
cores_barras <- c("#2B8CBE", "#1B9E77", "#7570B3", "#D95F02", "#E7298A", "#66A61E")
nomes_curtos <- c("BioGrid", "EuroRoad", "Facebook", "J.Bieber", "VirginAm.", "TweetEval")

barplot(sintese_integrada$Transitividade_global, names.arg = nomes_curtos,
        col = cores_barras, border = NA, las = 2, ylim = c(0, 0.60),
        ylab = "Transitividade global", main = "Agrupamento local (Transitividade)")
grid(nx = NA, ny = NULL, col = "#E0E0E0")

barplot(sintese_integrada$Assortatividade_grau, names.arg = nomes_curtos,
        col = cores_barras, border = NA, las = 2, ylim = c(-0.85, 0.65),
        ylab = "Assortatividade de grau", main = "Homofilia de grau (Assortatividade)")
abline(h = 0, col = "#333333", lwd = 1)
grid(nx = NA, ny = NULL, col = "#E0E0E0")

barplot(sintese_integrada$Modularidade_conectada, names.arg = nomes_curtos,
        col = cores_barras, border = NA, las = 2, ylim = c(0, 1.0),
        ylab = "Modularidade (Louvain)", main = "Separação comunitária (Modularidade)")
grid(nx = NA, ny = NULL, col = "#E0E0E0")

barplot(sintese_integrada$Perda_LCC_ataque_pct, names.arg = nomes_curtos,
        col = cores_barras, border = NA, las = 2, ylim = c(0, 105),
        ylab = "Perda da LCC após 10 ataques (%)",
        main = "Fragilidade a ataques direcionados")
grid(nx = NA, ny = NULL, col = "#E0E0E0")
dev.off()

cat("\nExecução concluída! Resultados salvos em:", pasta_saida, "\n")
