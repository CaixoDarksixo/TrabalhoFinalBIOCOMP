# João Pedro Nossol
# Exercício 4 - Similaridade de textos e redes de mensagens

library(nanoparquet)
library(stringdist)
library(igraph)

#-------------------------------------------------------------------------------
### Preparação dos arquivos

# Usa a mesma semente para que as posições dos gráficos possam ser
# reproduzidas em outra execução.
set.seed(2026)
pasta_saida <- file.path(getwd(), "resultados_ead4")
dir.create(pasta_saida, showWarnings = FALSE, recursive = TRUE)

# Salva todas as tabelas na mesma pasta, sem adicionar uma coluna de índices.
salvar_csv <- function(dados, nome_arquivo) {
  write.csv(dados, file.path(pasta_saida, nome_arquivo),
            row.names = FALSE, fileEncoding = "UTF-8")
}

################################################################################
### ETAPA 1 - IMPORTAÇÃO, LIMPEZA E CARACTERIZAÇÃO
################################################################################

#-------------------------------------------------------------------------------
### Carregamento das bases de tweets

# Lê a base Twitter US Airline Sentiment a partir do CSV local, do arquivo
# compactado ou do pacote fastNaiveBayes, conforme o que estiver disponível.
carregar_airline_tweets <- function(mencao) {
  if (file.exists("Tweets.csv")) {
    dados <- read.csv("Tweets.csv", stringsAsFactors = FALSE)
  } else if (file.exists("twitterairlinesentiment.zip")) {
    conexao <- unz("twitterairlinesentiment.zip", "Tweets.csv")
    dados <- read.csv(conexao, stringsAsFactors = FALSE)
  } else if (requireNamespace("fastNaiveBayes", quietly = TRUE)) {
    ambiente <- new.env()
    data("tweets", package = "fastNaiveBayes", envir = ambiente)
    dados <- ambiente$tweets
  } else {
    stop("Base de tweets não encontrada (Tweets.csv, twitterairlinesentiment.zip ou fastNaiveBayes).")
  }

  # Filtra apenas os tweets que mencionam a companhia escolhida.
  selecionados <- dados[grepl(mencao, tolower(as.character(dados$text)),
                              fixed = TRUE), , drop = FALSE]
  data.frame(
    texto = as.character(selecionados$text),
    sentimento = as.character(selecionados$airline_sentiment),
    stringsAsFactors = FALSE
  )
}

# Lê um subconjunto da base TweetEval (Hugging Face) em formato Parquet.
# Se o arquivo local não existir ou estiver indisponível, faz o download
# temporário direto do repositório oficial antes de ler com nanoparquet.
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
    arquivo_temp <- tempfile(fileext = ".parquet")
    on.exit(unlink(arquivo_temp), add = TRUE)
    download.file(url_hf, destfile = arquivo_temp, mode = "wb", quiet = TRUE)
    dados <- read_parquet(arquivo_temp)
  }

  # Converte os códigos numéricos da tarefa sentiment do TweetEval para os
  # mesmos rótulos usados na base de companhias aéreas.
  mapa_rotulos <- c("0" = "negative", "1" = "neutral", "2" = "positive")
  sentimentos <- unname(mapa_rotulos[as.character(dados$label)])

  data.frame(
    texto = as.character(dados$text),
    sentimento = sentimentos,
    stringsAsFactors = FALSE
  )
}

#-------------------------------------------------------------------------------
### Limpeza e caracterização de cada conjunto

# Padroniza o texto em minúsculas e remove links (incluindo os marcadores
# anonimizados do TweetEval), menções a usuários, códigos HTML e espaços extras.
limpar_textos <- function(textos) {
  limpos <- tolower(textos)
  limpos <- gsub("https?://\\S+|www\\.\\S+|\\{\\{url\\}\\}", "", limpos)
  limpos <- gsub("\\bhttps?\\b", "", limpos)
  limpos <- gsub("@\\w+", "", limpos)
  limpos <- gsub("&[a-z]+;|&#[0-9]+;", "", limpos)
  limpos <- gsub("\\s+", " ", limpos)
  trimws(limpos)
}

# Conta a quantidade de palavras de cada mensagem já limpa.
contar_palavras <- function(textos) {
  sapply(strsplit(textos, " "), function(x) sum(nzchar(x)))
}

# Aplica a limpeza aos tweets de um conjunto e calcula o resumo do tamanho
# das mensagens e da distribuição dos sentimentos.
preparar_conjunto <- function(nome, origem, tabela_bruta) {
  textos_limpos <- limpar_textos(tabela_bruta$texto)

  # Descarta mensagens que ficaram vazias após a remoção de links e menções,
  # evitando textos de tamanho zero no cálculo de similaridade.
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

  # Resume o volume de tweets e o comprimento médio dos textos limpos.
  caracterizacao <- data.frame(
    Conjunto = nome,
    Origem = origem,
    Numero_tweets = nrow(dados),
    Tamanho_medio_caracteres = mean(dados$Caracteres),
    Mediana_caracteres = median(dados$Caracteres),
    Desvio_padrao_caracteres = sd(dados$Caracteres),
    Tamanho_medio_palavras = mean(dados$Palavras)
  )

  # Contabiliza a quantidade e o percentual de cada classe de sentimento.
  contagem <- table(dados$Sentimento)
  rotulos <- data.frame(
    Conjunto = nome,
    Sentimento = names(contagem),
    Quantidade = as.integer(contagem),
    Percentual = 100 * as.numeric(contagem) / nrow(dados),
    stringsAsFactors = FALSE
  )

  cat("\nConjunto:", nome, "\n")
  print(caracterizacao, row.names = FALSE, digits = 6)
  print(rotulos, row.names = FALSE, digits = 5)

  list(dados = dados, caracterizacao = caracterizacao, rotulos = rotulos)
}

#-------------------------------------------------------------------------------
### Seleção dos dois conjuntos de tweets

# Virgin America: tweets sobre atendimento de uma companhia aérea dos EUA.
bruto_virgin <- carregar_airline_tweets("@virginamerica")
conjunto_virgin <- preparar_conjunto(
  "VirginAmerica", "Twitter US Airline Sentiment (@virginamerica)", bruto_virgin
)

# TweetEval (sentiment/validation): tweets de assuntos gerais do Twitter.
bruto_tweeteval <- carregar_tweeteval("sentiment", "validation")
conjunto_tweeteval <- preparar_conjunto(
  "TweetEval_Sentiment", "TweetEval Hugging Face (sentiment/validation)",
  bruto_tweeteval
)

conjuntos <- list(
  VirginAmerica = conjunto_virgin,
  TweetEval_Sentiment = conjunto_tweeteval
)
nomes_conjuntos <- names(conjuntos)

# Reúne as tabelas de caracterização e de rótulos dos dois conjuntos.
caracterizacao <- do.call(rbind, lapply(conjuntos, `[[`, "caracterizacao"))
distribuicao_rotulos <- do.call(rbind, lapply(conjuntos, `[[`, "rotulos"))

salvar_csv(caracterizacao, "etapa1_caracterizacao.csv")
salvar_csv(distribuicao_rotulos, "etapa1_distribuicao_rotulos.csv")

################################################################################
### ETAPA 2 - SIMILARIDADE POR ALINHAMENTO (LEVENSHTEIN)
################################################################################

#-------------------------------------------------------------------------------
### Verificação com o exemplo do enunciado

# Calcula a distância de Levenshtein entre "Elisabete" e "Elizabete" e
# compara a fórmula normalizada com o valor retornado por stringsim().
palavra_a <- "Elisabete"
palavra_b <- "Elizabete"
distancia_exemplo <- as.numeric(stringdist(palavra_a, palavra_b, method = "lv"))
similaridade_formula <- 1 - distancia_exemplo / max(nchar(palavra_a), nchar(palavra_b))
similaridade_stringsim <- as.numeric(stringsim(palavra_a, palavra_b, method = "lv"))

verificacao_exemplo <- data.frame(
  Texto_A = palavra_a,
  Texto_B = palavra_b,
  Distancia_Levenshtein = distancia_exemplo,
  Maior_comprimento = max(nchar(palavra_a), nchar(palavra_b)),
  Similaridade_formula = similaridade_formula,
  Similaridade_stringsim = similaridade_stringsim,
  Valores_iguais = isTRUE(all.equal(similaridade_formula, similaridade_stringsim))
)

cat("\nConferência do exemplo de similaridade:\n")
print(verificacao_exemplo, row.names = FALSE, digits = 7)
salvar_csv(verificacao_exemplo, "etapa2_exemplo_elisabete.csv")

#-------------------------------------------------------------------------------
### Histogramas de similaridade

# Plota a distribuição das similaridades entre todos os pares distintos de tweets.
plotar_histograma <- function(valores, nome) {
  mediana <- median(valores)
  media <- mean(valores)

  hist(valores, breaks = 40, xlim = c(0, 1),
       col = adjustcolor("#377EB8", alpha.f = 0.72), border = "white",
       xlab = "Similaridade de Levenshtein", ylab = "Frequência (pares de tweets)",
       main = paste(nome, "- Distribuição das similaridades"), cex.main = 0.95)
  abline(v = media, col = "#D95F02", lwd = 2, lty = 1)
  abline(v = mediana, col = "#1B9E77", lwd = 2, lty = 2)
  legend("topright",
         legend = c(sprintf("Média = %.3f", media),
                    sprintf("Mediana = %.3f", mediana)),
         col = c("#D95F02", "#1B9E77"), lty = c(1, 2), lwd = 2,
         cex = 0.8, bty = "n")
}

#-------------------------------------------------------------------------------
### Matriz de similaridade de cada conjunto

# Calcula a matriz completa de similaridade entre os tweets de um conjunto
# e extrai o triângulo superior para resumir os pares sem duplicidade.
calcular_similaridade <- function(nome, dados) {
  cat("\nCalculando matriz de similaridade:", nome, "\n")
  textos <- dados$Texto_limpo
  matriz <- stringsimmatrix(textos, textos, method = "lv")
  rownames(matriz) <- dados$ID_tweet
  colnames(matriz) <- dados$ID_tweet

  # Usa apenas o triângulo superior para ignorar a diagonal (sempre igual a 1)
  # e não contar o mesmo par duas vezes.
  pares <- matriz[upper.tri(matriz)]
  quantis <- quantile(pares, probs = c(0.25, 0.50, 0.75, 0.90, 0.95, 0.99))

  resumo <- data.frame(
    Conjunto = nome,
    Numero_pares = length(pares),
    Minimo = min(pares),
    Media = mean(pares),
    Desvio_padrao = sd(pares),
    Q1 = as.numeric(quantis["25%"]),
    Mediana = as.numeric(quantis["50%"]),
    Q3 = as.numeric(quantis["75%"]),
    P90 = as.numeric(quantis["90%"]),
    P95 = as.numeric(quantis["95%"]),
    P99 = as.numeric(quantis["99%"]),
    Maximo = max(pares)
  )

  print(resumo, row.names = FALSE, digits = 6)

  png(file.path(pasta_saida, paste0("etapa2_histograma_", nome, ".png")),
      width = 2200, height = 1500, res = 200)
  par(mar = c(4.5, 5, 4, 2))
  plotar_histograma(pares, nome)
  dev.off()

  list(matriz = matriz, pares = pares, resumo = resumo)
}

similaridades <- lapply(nomes_conjuntos, function(nome) {
  calcular_similaridade(nome, conjuntos[[nome]]$dados)
})
names(similaridades) <- nomes_conjuntos

resumo_similaridade <- do.call(rbind, lapply(similaridades, `[[`, "resumo"))
salvar_csv(resumo_similaridade, "etapa2_resumo_similaridade.csv")

# O mfrow coloca os dois histogramas lado a lado na mesma imagem.
png(file.path(pasta_saida, "etapa2_histogramas_comparativo.png"),
    width = 2800, height = 1400, res = 200)
par(mfrow = c(1, 2), mar = c(4.5, 4.8, 3.5, 1.5), cex = 0.9)
for (nome in nomes_conjuntos) {
  plotar_histograma(similaridades[[nome]]$pares, nome)
}
dev.off()

################################################################################
### ETAPA 3 - CONSTRUÇÃO E ANÁLISE DAS REDES
################################################################################

#-------------------------------------------------------------------------------
### Construção do grafo a partir de um limiar

# Mantém somente os pares com similaridade maior ou igual ao limiar,
# zera a diagonal para evitar loops e anexa os atributos dos tweets aos nós.
construir_rede <- function(matriz, dados, limiar) {
  adjacencia <- matriz
  adjacencia[adjacencia < limiar] <- 0
  diag(adjacencia) <- 0

  grafo <- graph_from_adjacency_matrix(
    adjacencia, mode = "undirected", weighted = TRUE, diag = FALSE
  )
  V(grafo)$sentimento <- dados$Sentimento
  V(grafo)$texto <- dados$Texto_original
  V(grafo)$texto_limpo <- dados$Texto_limpo
  grafo
}

#-------------------------------------------------------------------------------
### Teste de diferentes limiares

# Testa limiares tanto na faixa de transição observada nos tweets quanto na
# faixa mais restritiva sugerida no enunciado (0,4 a 0,8).
limiares_teste <- c(0.30, 0.33, 0.35, 0.40, 0.50, 0.60, 0.70, 0.80)

# Avalia o efeito de cada limiar sobre o número de arestas, tweets isolados,
# componentes conectadas e tamanho da maior componente (LCC).
testar_limiares <- function(nome, matriz, dados, limiares) {
  registros <- lapply(limiares, function(limiar) {
    grafo <- construir_rede(matriz, dados, limiar)
    graus <- degree(grafo)
    componentes <- components(grafo)
    n_isolados <- sum(graus == 0)
    tamanho_lcc <- max(componentes$csize)

    data.frame(
      Conjunto = nome,
      Limiar = limiar,
      Nos = vcount(grafo),
      Arestas = ecount(grafo),
      Tweets_isolados = n_isolados,
      Percentual_isolados = 100 * n_isolados / vcount(grafo),
      Numero_componentes = componentes$no,
      Componentes_com_2_ou_mais = sum(componentes$csize >= 2),
      Tamanho_LCC = tamanho_lcc,
      Fracao_LCC = tamanho_lcc / vcount(grafo)
    )
  })

  tabela <- do.call(rbind, registros)
  cat("\nTeste de limiares:", nome, "\n")
  print(tabela, row.names = FALSE, digits = 5)
  tabela
}

tabela_limiares <- do.call(rbind, lapply(nomes_conjuntos, function(nome) {
  testar_limiares(nome, similaridades[[nome]]$matriz,
                  conjuntos[[nome]]$dados, limiares_teste)
}))
salvar_csv(tabela_limiares, "etapa3_teste_limiares.csv")

#-------------------------------------------------------------------------------
### Gráfico da sensibilidade ao limiar

# Mostra como a proporção de tweets isolados e o tamanho relativo da LCC
# mudam conforme o limiar de similaridade aumenta.
plotar_limiares <- function(dados_limiar, nome) {
  x <- dados_limiar$Limiar
  y_isolados <- dados_limiar$Percentual_isolados
  y_lcc <- 100 * dados_limiar$Fracao_LCC

  plot(x, y_isolados, type = "n", xlim = range(x), ylim = c(0, 105),
       xaxt = "n", xlab = "Limiar de similaridade",
       ylab = "Percentual dos tweets (%)",
       main = paste(nome, "- Efeito do limiar na rede"), cex.main = 0.95)
  axis(1, at = x)
  grid(col = "#DDDDDD")

  lines(x, y_isolados, type = "o", lwd = 2.2, pch = 16, cex = 0.8, col = "#D95F02")
  lines(x, y_lcc, type = "o", lwd = 2.2, pch = 17, cex = 0.8, col = "#377EB8")
  legend("right",
         legend = c("Tweets isolados (%)", "Maior componente - LCC (%)"),
         col = c("#D95F02", "#377EB8"), lty = 1, lwd = 2.2, pch = c(16, 17),
         cex = 0.8, bty = "n")
}

png(file.path(pasta_saida, "etapa3_sensibilidade_limiares.png"),
    width = 2800, height = 1400, res = 200)
par(mfrow = c(1, 2), mar = c(4.5, 4.8, 3.5, 1.5), cex = 0.9)
for (nome in nomes_conjuntos) {
  sub <- tabela_limiares[tabela_limiares$Conjunto == nome, ]
  plotar_limiares(sub, nome)
}
dev.off()

#-------------------------------------------------------------------------------
### Rede final, métricas topológicas e comunidades

# Escolhe 0,35 como ponto intermediário: limiares menores conectam tweets
# pouco parecidos em excesso, enquanto valores a partir de 0,40 deixam quase
# toda a rede isolada.
limiar_escolhido <- 0.35

traducao_sentimento <- c(
  negative = "negativo",
  neutral = "neutro",
  positive = "positivo"
)

cores_sentimento <- c(
  negative = "#D95F02",
  neutral = "#7570B3",
  positive = "#1B9E77"
)

# Calcula o layout da rede conectada usando Fruchterman-Reingold para redes
# menores e DrL para redes com muitos nós, normalizando as coordenadas para
# posicionar os rótulos dos grupos no centro de cada comunidade.
calcular_layout <- function(grafo) {
  set.seed(2026)
  if (vcount(grafo) > 1000) {
    posicoes <- layout_with_drl(grafo)
  } else {
    posicoes <- layout_with_fr(grafo)
  }
  norm_coords(posicoes, ymin = -1, ymax = 1, xmin = -1, xmax = 1)
}

# Visualiza a rede conectada colorida pelas comunidades de Louvain,
# destacando o sentimento predominante nos grupos com pelo menos cinco tweets.
grafico_comunidades <- function(grafo, grupos, posicoes, nome, limiar) {
  membros <- membership(grupos)
  graus <- degree(grafo)
  n_grupos <- max(membros)
  paleta <- colorRampPalette(
    c("#1B9E77", "#D95F02", "#7570B3", "#E7298A", "#66A61E", "#E6AB02", "#A6761D")
  )(max(n_grupos, 2))
  cores <- paleta[membros]
  tamanhos <- pmin(9, 2.2 + 1.0 * log1p(graus))

  # Calcula o sentimento predominante e a posição média de cada comunidade.
  rotulos <- tapply(V(grafo)$sentimento, membros, function(s) {
    contagem <- table(s)
    principal <- names(which.max(contagem))
    paste0(traducao_sentimento[principal], " (",
           round(100 * max(contagem) / sum(contagem)), "%)")
  })
  cx <- tapply(posicoes[, 1], membros, mean)
  cy <- tapply(posicoes[, 2], membros, mean)
  grandes <- names(which(table(membros) >= 5))

  png(file.path(pasta_saida, paste0("etapa3_rede_comunidades_", nome, ".png")),
      width = 2400, height = 1800, res = 200)
  par(mar = c(2, 2, 4, 2))
  plot(grafo, layout = posicoes, rescale = FALSE, vertex.label = NA,
       vertex.size = tamanhos, vertex.color = cores, vertex.frame.color = NA,
       edge.color = adjustcolor("#777777", alpha.f = 0.25), edge.width = 0.5,
       main = paste0(nome, " | Comunidades (limiar = ", limiar, ")"),
       margin = 0.02)
  if (length(grandes) > 0) {
    text(cx[grandes], cy[grandes], rotulos[grandes], font = 2, cex = 0.75,
         col = "#111111")
  }
  dev.off()
}

# Reutiliza o mesmo layout para colorir os nós diretamente pelo sentimento,
# facilitando verificar se mensagens de mesmo sentimento ficam próximas.
grafico_sentimentos <- function(grafo, posicoes, nome, limiar) {
  graus <- degree(grafo)
  tamanhos <- pmin(9, 2.2 + 1.0 * log1p(graus))
  cores <- unname(cores_sentimento[V(grafo)$sentimento])

  png(file.path(pasta_saida, paste0("etapa3_rede_sentimentos_", nome, ".png")),
      width = 2400, height = 1800, res = 200)
  par(mar = c(2, 2, 4, 2))
  plot(grafo, layout = posicoes, rescale = FALSE, vertex.label = NA,
       vertex.size = tamanhos, vertex.color = cores, vertex.frame.color = NA,
       edge.color = adjustcolor("#777777", alpha.f = 0.25), edge.width = 0.5,
       main = paste0(nome, " | Sentimento dos tweets (limiar = ", limiar, ")"),
       margin = 0.02)
  legend("bottomleft",
         legend = c("Negativo", "Neutro", "Positivo"),
         pch = 21, pt.bg = unname(cores_sentimento), col = "grey40",
         pt.cex = 1.5, cex = 0.85, bty = "n")
  dev.off()
}

# Resume as métricas globais da rede final e identifica as comunidades
# formadas entre os tweets conectados.
analisar_rede_final <- function(nome, matriz, dados, limiar) {
  grafo <- construir_rede(matriz, dados, limiar)
  componentes <- components(grafo)
  maior_componente <- induced_subgraph(
    grafo, vids = which(componentes$membership == which.max(componentes$csize))
  )

  # Usa weights = NA para medir o diâmetro em número de arestas na LCC,
  # já que os pesos representam similaridade e não distância.
  diametro_lcc <- if (vcount(maior_componente) > 1) {
    diameter(maior_componente, directed = FALSE, weights = NA)
  } else {
    0
  }

  # Remove os tweets isolados apenas para a detecção de comunidades e
  # para a visualização dos agrupamentos formados.
  grafo_conectado <- delete_vertices(grafo, degree(grafo) == 0)
  n_conectados <- vcount(grafo_conectado)

  if (n_conectados > 1 && ecount(grafo_conectado) > 0) {
    grupos <- cluster_louvain(grafo_conectado)
    membros <- membership(grupos)
    modularidade <- modularity(grupos)
    n_comunidades <- max(membros)

    # Resume o tamanho e a composição de sentimentos de cada comunidade.
    ids_grupos <- sort(unique(membros))
    tabela_comunidades <- do.call(rbind, lapply(ids_grupos, function(id_g) {
      indices <- which(membros == id_g)
      s <- V(grafo_conectado)$sentimento[indices]
      contagem <- table(factor(s, levels = c("negative", "neutral", "positive")))
      principal <- names(which.max(contagem))
      data.frame(
        Conjunto = nome,
        Comunidade = as.integer(id_g),
        Tamanho = length(indices),
        Negativos = as.integer(contagem["negative"]),
        Neutros = as.integer(contagem["neutral"]),
        Positivos = as.integer(contagem["positive"]),
        Sentimento_predominante = unname(traducao_sentimento[principal]),
        Percentual_predominante = 100 * max(contagem) / length(indices),
        stringsAsFactors = FALSE
      )
    }))
    tabela_comunidades <- tabela_comunidades[order(-tabela_comunidades$Tamanho), ,
                                             drop = FALSE]
    rownames(tabela_comunidades) <- NULL
    salvar_csv(tabela_comunidades, paste0("etapa3_comunidades_", nome, ".csv"))

    # Guarda exemplos de tweets das cinco maiores comunidades para apoiar
    # a interpretação dos grupos no relatório.
    maiores_grupos <- head(tabela_comunidades$Comunidade, 5)
    exemplos <- do.call(rbind, lapply(maiores_grupos, function(id_g) {
      indices <- which(membros == id_g)
      graus_sub <- degree(grafo_conectado)[indices]
      selecao <- indices[head(order(-graus_sub), 5)]
      data.frame(
        Conjunto = nome,
        Comunidade = as.integer(id_g),
        ID_tweet = V(grafo_conectado)$name[selecao],
        Grau = as.integer(degree(grafo_conectado)[selecao]),
        Sentimento = V(grafo_conectado)$sentimento[selecao],
        Texto = V(grafo_conectado)$texto[selecao],
        stringsAsFactors = FALSE
      )
    }))
    salvar_csv(exemplos, paste0("etapa3_exemplos_comunidades_", nome, ".csv"))

    posicoes <- calcular_layout(grafo_conectado)
    grafico_comunidades(grafo_conectado, grupos, posicoes, nome, limiar)
    grafico_sentimentos(grafo_conectado, posicoes, nome, limiar)
  } else {
    modularidade <- NA_real_
    n_comunidades <- 0L
    tabela_comunidades <- NULL
  }

  # Calcula ordem, tamanho, densidade, diâmetro e transitividade da rede final.
  metricas <- data.frame(
    Conjunto = nome,
    Limiar = limiar,
    Ordem_nos = vcount(grafo),
    Nos_conectados = n_conectados,
    Tweets_isolados = vcount(grafo) - n_conectados,
    Arestas = ecount(grafo),
    Grau_medio = mean(degree(grafo)),
    Densidade = edge_density(grafo, loops = FALSE),
    Diametro_LCC = diametro_lcc,
    Transitividade_global = transitivity(grafo, type = "global"),
    Numero_componentes = componentes$no,
    Tamanho_LCC = max(componentes$csize),
    Fracao_LCC = max(componentes$csize) / vcount(grafo),
    Comunidades_Louvain = as.integer(n_comunidades),
    Modularidade_Louvain = as.numeric(modularidade)
  )

  cat("\nRede final:", nome, "(limiar =", limiar, ")\n")
  print(metricas, row.names = FALSE, digits = 6)

  list(grafo = grafo, grafo_conectado = grafo_conectado,
       metricas = metricas, comunidades = tabela_comunidades)
}

redes_finais <- lapply(nomes_conjuntos, function(nome) {
  analisar_rede_final(nome, similaridades[[nome]]$matriz,
                      conjuntos[[nome]]$dados, limiar_escolhido)
})
names(redes_finais) <- nomes_conjuntos

# Junta as métricas finais das duas redes para a comparação no relatório.
metricas_finais <- do.call(rbind, lapply(redes_finais, `[[`, "metricas"))
salvar_csv(metricas_finais, "etapa3_metricas_rede_final.csv")

cat("\nResumo final das redes:\n")
print(metricas_finais, row.names = FALSE, digits = 6)
cat("\nTabelas e gráficos salvos na pasta:", pasta_saida, "\n")
