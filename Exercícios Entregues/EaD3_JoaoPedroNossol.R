# João Pedro Nossol
# Exercício 3 - Robustez, resiliência e hierarquia em redes complexas

library(igraph)

#-------------------------------------------------------------------------------
### Preparação dos arquivos

# Usa a mesma semente para que os sorteios e as posições dos gráficos
# possam ser reproduzidos em outra execução.
set.seed(2026)
pasta_saida <- file.path(getwd(), "resultados_ead3")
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
### Carregamento e limpeza das redes

# Lê a tabela de arestas e transforma os dados em um objeto igraph.
# Os parâmetros variam conforme o formato de cada dataset.
carregar_rede <- function(nome, arquivo, separador, direcionada, n_colunas) {
  if (!file.exists(arquivo)) stop(paste("Arquivo não encontrado:", arquivo))

  # Importa os IDs como texto para não alterar a identificação dos nós.
  # As linhas iniciadas por % são comentários dos arquivos de origem.
  dados <- read.table(arquivo, header = FALSE, sep = separador,
                      comment.char = "%", quote = "",
                      stringsAsFactors = FALSE, colClasses = "character")

  # Confere se o arquivo tem a quantidade esperada de colunas.
  if (ncol(dados) != n_colunas) {
    stop(paste("Número de colunas inesperado na rede", nome))
  }

  # No arquivo de retweets, a terceira coluna contém o instante da interação.
  # Como o exercício analisa as conexões, usamos apenas origem e destino.
  arestas <- data.frame(origem = dados[[1]], destino = dados[[2]])
  if (anyNA(arestas) || any(arestas$origem == "") ||
      any(arestas$destino == "")) {
    stop(paste("IDs inválidos na rede", nome))
  }

  # Converte as arestas em um grafo, mantendo os IDs originais dos nós.
  # O simplify remove loops e arestas múltiplas.
  grafo <- graph_from_data_frame(arestas, directed = direcionada)
  grafo <- simplify(grafo, remove.multiple = TRUE, remove.loops = TRUE)

  # A rede de retweets é direcionada no arquivo original.
  # Para comparar as duas redes, transformamos suas conexões em não direcionadas;
  # as interações recíprocas passam a contar como uma única aresta.
  if (is_directed(grafo)) {
    grafo <- as_undirected(grafo, mode = "collapse")
    grafo <- simplify(grafo, remove.multiple = TRUE, remove.loops = TRUE)
  }

  # Identifica as componentes conectadas e separa a maior delas (LCC).
  # Isso permite calcular o diâmetro mesmo que existam partes desconectadas.
  componentes <- components(grafo)
  maior_componente <- induced_subgraph(
    grafo, vids = which(componentes$membership == which.max(componentes$csize))
  )

  #-------------------------------------------------------------------------------
  ### Caracterização topológica

  # Calcula ordem, tamanho, grau médio, densidade, diâmetro e transitividade.
  # A assortatividade indica se nós de graus parecidos tendem a se conectar.
  # Também registra o número de componentes e o tamanho da LCC.
  caracterizacao <- data.frame(
    Rede = nome,
    Direcionada_no_arquivo = direcionada,
    Nos = vcount(grafo),
    Arestas = ecount(grafo),
    Grau_medio = mean(degree(grafo)),
    Densidade = edge_density(grafo, loops = FALSE),
    Diametro_LCC = diameter(maior_componente, directed = FALSE, weights = NA),
    Transitividade_global = transitivity(grafo, type = "global"),
    Assortatividade_grau = assortativity_degree(grafo, directed = FALSE),
    Numero_componentes = componentes$no,
    Tamanho_LCC = max(componentes$csize),
    Fracao_LCC = max(componentes$csize) / vcount(grafo)
  )

  cat("\nRede:", nome, "\n")
  print(caracterizacao, row.names = FALSE, digits = 7)
  list(grafo = grafo, caracterizacao = caracterizacao)
}

#-------------------------------------------------------------------------------
### Importação dos dois datasets

# EuroRoad: rede não direcionada, com as duas colunas separadas por espaços.
rede_estradas <- carregar_rede(
  "EuroRoad", "road-euroroad.edges", "", FALSE, 2
)

# Justin Bieber: rede direcionada, com origem, destino e tempo separados por vírgulas.
rede_social <- carregar_rede(
  "JustinBieber", "rt_justinbieber.edges", ",", TRUE, 3
)

redes <- list(EuroRoad = rede_estradas, JustinBieber = rede_social)
nomes_redes <- names(redes)

# Reúne as duas caracterizações na mesma tabela.
# O lapply extrai o resultado de cada rede e o rbind junta as linhas.
caracterizacao <- do.call(rbind, lapply(redes, `[[`, "caracterizacao"))
salvar_csv(caracterizacao, "etapa1_caracterizacao.csv")

################################################################################
### ETAPA 2 - DECOMPOSIÇÃO K-CORE
################################################################################

#-------------------------------------------------------------------------------
### Visualização do coreness

# Mostra a rede completa: as cores representam o coreness e os tamanhos
# dos nós variam de acordo com seus graus.
grafico_coreness <- function(grafo, nome, valores_coreness) {
  graus <- degree(grafo)
  # Cria uma cor para cada valor de coreness presente na rede.
  valores <- seq.int(min(valores_coreness), max(valores_coreness))
  paleta <- colorRampPalette(c("#440154", "#21918C", "#FDE725"))(length(valores))
  cores <- paleta[match(valores_coreness, valores)]
  # O logaritmo reduz a diferença de tamanho entre nós comuns e hubs.
  # O pmin limita o tamanho máximo para não encobrir as conexões.
  tamanhos <- pmin(10, 1.8 + 1.1 * log1p(graus))

  # O layout posiciona os nós para a visualização; a semente fixa
  # evita mudanças aleatórias na figura entre execuções.
  set.seed(2026)
  posicoes <- layout_with_drl(grafo)
  png(file.path(pasta_saida, paste0("etapa2_coreness_", nome, ".png")),
      width = 2400, height = 1800, res = 200)
  par(mar = c(2, 2, 4, 2))
  plot(grafo, layout = posicoes, vertex.label = NA,
       vertex.size = tamanhos, vertex.color = cores, vertex.frame.color = NA,
       edge.color = adjustcolor("#777777", alpha.f = 0.22),
       edge.width = 0.45,
       main = paste0(nome, " | Decomposição K-core (k-max = ",
                     max(valores_coreness), ")"), margin = 0.02)
  # Legenda da escala de cores utilizada na rede.
  legend("bottomleft", legend = paste0("Coreness = ", valores),
         pch = 21, pt.bg = paleta, col = "grey40",
         pt.cex = 1.5, cex = 0.8, bty = "n")
  dev.off()
}

#-------------------------------------------------------------------------------
### Visualização do núcleo máximo

# Extrai a estrutura mais interna da rede e destaca os cinco nós
# com mais conexões dentro do próprio núcleo.
grafico_nucleo <- function(nucleo, nome, k_max, top5) {
  set.seed(2026)
  posicoes <- layout_with_fr(nucleo)
  graus <- degree(nucleo)
  # Marca os cinco nós escolhidos e deixa os demais sem rótulos,
  # para o gráfico não ficar poluído.
  destaques <- V(nucleo)$name %in% top5$ID_no
  rotulos <- ifelse(destaques, V(nucleo)$name, "")

  png(file.path(pasta_saida, paste0("etapa2_nucleo_maximo_", nome, ".png")),
      width = 2200, height = 1700, res = 200)
  par(mar = c(2, 2, 4, 2))
  plot(nucleo, layout = posicoes, vertex.label = rotulos,
       vertex.label.cex = 0.65, vertex.label.color = "#222222",
       vertex.size = pmin(11, 2 + 1.5 * sqrt(graus)),
       vertex.color = ifelse(destaques, "#FDB863", "#5AAEAC"),
       vertex.frame.color = NA,
       edge.color = adjustcolor("#525252", alpha.f = 0.35),
       edge.width = 0.55,
       main = paste0(nome, " | Núcleo máximo (k = ", k_max,
                     ", n = ", vcount(nucleo), ")"), margin = 0.02)
  legend("bottomleft", legend = c("Top-5 do núcleo", "Demais nós do núcleo"),
         pch = 21, pt.bg = c("#FDB863", "#5AAEAC"), col = "grey40",
         pt.cex = 1.4, cex = 0.8, bty = "n")
  dev.off()
}

#-------------------------------------------------------------------------------
### Cálculo do K-core

analisar_kcore <- function(nome, grafo) {
  # O coreness indica o maior valor de k ao qual cada nó pertence.
  # O k-max é a camada mais interna encontrada na decomposição.
  graus <- degree(grafo)
  valores_coreness <- coreness(grafo)
  k_max <- max(valores_coreness)
  nucleo <- induced_subgraph(grafo, vids = which(valores_coreness == k_max))
  n_nucleo <- vcount(nucleo)

  # Registra o coreness de cada nó, inclusive dos que estão na periferia.
  tabela_nos <- data.frame(
    Rede = nome,
    ID_no = V(grafo)$name,
    Grau_na_rede = as.integer(graus),
    Coreness = as.integer(valores_coreness),
    Pertence_ao_nucleo_maximo = valores_coreness == k_max
  )
  salvar_csv(tabela_nos, paste0("etapa2_coreness_nos_", nome, ".csv"))

  # Calcula o grau dos nós considerando somente as arestas do núcleo.
  # O grau relativo divide esse valor pelo máximo possível dentro do subgrafo.
  graus_internos <- degree(nucleo)
  graus_totais <- graus[match(V(nucleo)$name, V(grafo)$name)]
  tabela_nucleo <- data.frame(
    Rede = nome,
    ID_no = V(nucleo)$name,
    Coreness = as.integer(k_max),
    Grau_na_rede = as.integer(graus_totais),
    Grau_no_nucleo = as.integer(graus_internos),
    Grau_relativo_no_nucleo = graus_internos / (n_nucleo - 1)
  )
  # Ordena pelos graus internos em ordem decrescente.
  # Em caso de empate, usa o grau da rede toda e depois o ID do nó.
  ordem <- order(-tabela_nucleo$Grau_no_nucleo,
                 -tabela_nucleo$Grau_na_rede, tabela_nucleo$ID_no)
  tabela_nucleo <- tabela_nucleo[ordem, , drop = FALSE]
  rownames(tabela_nucleo) <- NULL
  top5 <- head(tabela_nucleo, 5)
  salvar_csv(tabela_nucleo, paste0("etapa2_todos_nos_nucleo_", nome, ".csv"))

  # Conta quantos nós pertencem a cada camada de coreness.
  frequencias <- table(valores_coreness)
  distribuicao <- data.frame(
    Rede = nome,
    Coreness = as.integer(names(frequencias)),
    Quantidade_nos = as.integer(frequencias),
    Percentual_nos = 100 * as.numeric(frequencias) / vcount(grafo)
  )

  # Resume o tamanho e a densidade do núcleo máximo.
  resumo <- data.frame(
    Rede = nome,
    Nos_rede = vcount(grafo),
    K_max = as.integer(k_max),
    Nos_nucleo_maximo = n_nucleo,
    Percentual_nos_no_nucleo = 100 * n_nucleo / vcount(grafo),
    Arestas_nucleo_maximo = ecount(nucleo),
    Densidade_nucleo_maximo = edge_density(nucleo, loops = FALSE)
  )

  cat("\nK-core da rede:", nome, "\n")
  print(resumo, row.names = FALSE, digits = 7)
  print(top5, row.names = FALSE, digits = 7)

  grafico_coreness(grafo, nome, valores_coreness)
  grafico_nucleo(nucleo, nome, k_max, top5)

  list(resumo = resumo, top5 = top5, distribuicao = distribuicao,
       coreness = valores_coreness)
}

# Aplica a análise às duas redes, reutilizando os grafos da Etapa 1.
kcore <- lapply(nomes_redes, function(nome) {
  analisar_kcore(nome, redes[[nome]]$grafo)
})
names(kcore) <- nomes_redes

# Junta os resultados correspondentes das duas redes para salvar em CSV.
resumo_kcore <- do.call(rbind, lapply(kcore, `[[`, "resumo"))
top5_nucleo <- do.call(rbind, lapply(kcore, `[[`, "top5"))
distribuicao_coreness <- do.call(rbind, lapply(kcore, `[[`, "distribuicao"))

salvar_csv(resumo_kcore, "etapa2_resumo_kcore.csv")
salvar_csv(top5_nucleo, "etapa2_top5_nucleo.csv")
salvar_csv(distribuicao_coreness, "etapa2_distribuicao_coreness.csv")

################################################################################
### ETAPA 3 - SIMULAÇÃO E ANÁLISE DE RESILIÊNCIA
################################################################################

#-------------------------------------------------------------------------------
### Monitoramento da conectividade

# Mede a LCC e o caminho médio depois de cada remoção.
# O caminho médio é calculado somente na maior componente conectada.
metricas_conectividade <- function(grafo, n_inicial, lcc_inicial) {
  # Trata o caso em que não sobrou nenhum nó na rede.
  if (vcount(grafo) == 0) {
    return(data.frame(Nos_restantes = 0L, Numero_componentes = 0L,
                      LCC_nos = 0L, LCC_pct_total_inicial = 0,
                      LCC_pct_LCC_inicial = 0, Caminho_medio_LCC = NA_real_))
  }

  componentes <- components(grafo)
  # Localiza os nós que pertencem à maior componente.
  membros <- which(componentes$membership == which.max(componentes$csize))
  n_lcc <- length(membros)
  # Calcula a média das menores distâncias entre os nós ainda conectados.
  # Se a componente tiver um único nó, não há caminho médio para calcular.
  caminho_medio <- if (n_lcc > 1) {
    mean_distance(induced_subgraph(grafo, vids = membros),
                  directed = FALSE, unconnected = FALSE, weights = NA)
  } else {
    NA_real_
  }

  # Guarda a LCC como quantidade de nós e em dois percentuais:
  # em relação à rede original e em relação à LCC antes dos ataques.
  data.frame(
    Nos_restantes = vcount(grafo),
    Numero_componentes = componentes$no,
    LCC_nos = n_lcc,
    LCC_pct_total_inicial = 100 * n_lcc / n_inicial,
    LCC_pct_LCC_inicial = 100 * n_lcc / lcc_inicial,
    Caminho_medio_LCC = as.numeric(caminho_medio)
  )
}

#-------------------------------------------------------------------------------
### Remoção progressiva dos nós

# Retira um nó por vez e registra a situação da rede após cada remoção.
simular_remocoes <- function(grafo, nome, tipo, ids_remocao, repeticao,
                             medidas_iniciais) {
  n_inicial <- vcount(grafo)
  lcc_inicial <- max(components(grafo)$csize)
  registros <- vector("list", length(ids_remocao) + 1L)
  # A primeira linha registra a rede intacta, antes das dez remoções.
  registros[[1]] <- cbind(
    data.frame(Rede = nome, Tipo = tipo, Repeticao = repeticao,
               Remocoes = 0L, ID_removido = NA_character_), medidas_iniciais
  )

  for (passo in seq_along(ids_remocao)) {
    id <- as.character(ids_remocao[passo])
    # Usa o ID original para localizar o nó, mesmo depois que os índices
    # internos do igraph mudam com as remoções anteriores.
    grafo <- delete_vertices(grafo, v = match(id, V(grafo)$name))
    medidas <- metricas_conectividade(grafo, n_inicial, lcc_inicial)
    registros[[passo + 1L]] <- cbind(
      data.frame(Rede = nome, Tipo = tipo, Repeticao = repeticao,
                 Remocoes = passo, ID_removido = id), medidas
    )
    cat(sprintf("  %s | repetição %d | remoção %2d | LCC = %5d\n",
                tipo, repeticao, passo, medidas$LCC_nos))
  }
  # Une os registros de todos os passos em uma só tabela.
  do.call(rbind, registros)
}

#-------------------------------------------------------------------------------
### Média das falhas aleatórias

# Ignora valores ausentes quando calcula a média e o desvio-padrão.
media_valida <- function(x) {
  x <- x[is.finite(x)]
  if (length(x) == 0) NA_real_ else mean(x)
}

dp_valido <- function(x) {
  x <- x[is.finite(x)]
  if (length(x) < 2) NA_real_ else sd(x)
}

# Para cada quantidade de remoções (de 0 a 10), resume os resultados
# obtidos nas cinco tentativas aleatórias.
resumir_aleatorias <- function(dados, nome) {
  do.call(rbind, lapply(0:10, function(passo) {
    d <- dados[dados$Remocoes == passo, , drop = FALSE]
    data.frame(
      Rede = nome, Remocoes = passo, Repeticoes = nrow(d),
      LCC_nos_media = media_valida(d$LCC_nos),
      LCC_nos_dp = dp_valido(d$LCC_nos),
      LCC_pct_total_media = media_valida(d$LCC_pct_total_inicial),
      LCC_pct_total_dp = dp_valido(d$LCC_pct_total_inicial),
      LCC_pct_LCC_media = media_valida(d$LCC_pct_LCC_inicial),
      LCC_pct_LCC_dp = dp_valido(d$LCC_pct_LCC_inicial),
      Caminho_medio_LCC_media = media_valida(d$Caminho_medio_LCC),
      Caminho_medio_LCC_dp = dp_valido(d$Caminho_medio_LCC),
      Componentes_media = media_valida(d$Numero_componentes),
      Componentes_dp = dp_valido(d$Numero_componentes)
    )
  }))
}

#-------------------------------------------------------------------------------
### Ataques direcionados e falhas aleatórias

# Fixa a semente antes dos sorteios das falhas aleatórias.
set.seed(2026)

analisar_ataques <- function(nome, grafo, dados_kcore) {
  cat("\nSimulando remoções na rede:", nome, "\n")
  ids <- V(grafo)$name
  graus <- degree(grafo)
  # A betweenness mede quantos caminhos mínimos passam por cada nó.
  # Ela será usada para escolher os alvos do ataque direcionado.
  intermediacao <- betweenness(grafo, directed = FALSE, weights = NA)

  # Seleciona os dez nós com maior betweenness na rede original.
  # Em caso de empate, considera o grau e o ID; não recalcula a ordem
  # após cada remoção.
  indices <- head(order(-intermediacao, -graus, ids), 10)
  ids_ataque <- ids[indices]
  valores_coreness <- dados_kcore$coreness
  k_max <- dados_kcore$resumo$K_max
  top5_ids <- dados_kcore$top5$ID_no

  # Confere se os dez alvos pertencem ao K-core máximo e se aparecem
  # entre os cinco nós de maior grau interno encontrados na Etapa 2.
  top10 <- data.frame(
    Rede = nome,
    Posicao = seq_along(indices),
    ID_no = ids_ataque,
    Grau_na_rede = as.integer(graus[indices]),
    Betweenness = as.numeric(intermediacao[indices]),
    Coreness = as.integer(valores_coreness[indices]),
    K_max_rede = as.integer(k_max),
    Pertence_ao_nucleo_maximo = valores_coreness[indices] == k_max,
    Tambem_esta_no_top5_do_nucleo = ids_ataque %in% top5_ids
  )

  # Calcula as medidas iniciais uma só vez para os dois tipos de remoção.
  lcc_inicial <- max(components(grafo)$csize)
  medidas_iniciais <- metricas_conectividade(grafo, vcount(grafo), lcc_inicial)

  # Aplica a sequência dos dez ataques direcionados.
  direcionado <- simular_remocoes(grafo, nome, "Direcionado", ids_ataque,
                                  1L, medidas_iniciais)

  # Faz cinco tentativas independentes de falhas aleatórias.
  # Em cada uma, sorteia dez nós sem repetição e parte da rede intacta.
  repeticoes <- lapply(1:5, function(rep) {
    ids_aleatorios <- sample(ids, 10L, replace = FALSE)
    simular_remocoes(grafo, nome, "Aleatorio", ids_aleatorios,
                     rep, medidas_iniciais)
  })
  aleatorias <- do.call(rbind, repeticoes)
  medias <- resumir_aleatorias(aleatorias, nome)

  # Separa os resultados depois das dez remoções e identifica
  # em que passo o caminho médio do ataque direcionado foi maior.
  ultimo_ataque <- direcionado[direcionado$Remocoes == 10, ]
  ultima_media <- medias[medias$Remocoes == 10, ]
  pico <- which.max(direcionado$Caminho_medio_LCC)

  # Calcula a perda percentual de conectividade em relação à LCC inicial
  # e registra a relação entre os alvos do ataque e o núcleo máximo.
  resumo <- data.frame(
    Rede = nome,
    Nos_iniciais = vcount(grafo),
    LCC_inicial = lcc_inicial,
    LCC_final_direcionado = ultimo_ataque$LCC_nos,
    LCC_final_aleatorio_media = ultima_media$LCC_nos_media,
    Perda_LCC_direcionado_pct = 100 * (1 - ultimo_ataque$LCC_nos / lcc_inicial),
    Perda_LCC_aleatorio_pct = 100 * (1 - ultima_media$LCC_nos_media / lcc_inicial),
    Caminho_medio_inicial = medidas_iniciais$Caminho_medio_LCC,
    Caminho_medio_final_direcionado = ultimo_ataque$Caminho_medio_LCC,
    Caminho_medio_final_aleatorio_media = ultima_media$Caminho_medio_LCC_media,
    Pico_caminho_medio_direcionado = direcionado$Caminho_medio_LCC[pico],
    Passo_do_pico_direcionado = direcionado$Remocoes[pico],
    Qtde_top10_dentro_do_kmax = sum(top10$Pertence_ao_nucleo_maximo),
    Qtde_top10_entre_top5_do_nucleo = sum(top10$Tambem_esta_no_top5_do_nucleo)
  )

  list(top10 = top10, direcionado = direcionado,
       aleatorias = aleatorias, medias = medias, resumo = resumo)
}

# Executa as duas simulações em cada rede e reúne os resultados.
ataques <- lapply(nomes_redes, function(nome) {
  analisar_ataques(nome, redes[[nome]]$grafo, kcore[[nome]])
})
names(ataques) <- nomes_redes

top10_ataques <- do.call(rbind, lapply(ataques, `[[`, "top10"))
remocoes_direcionadas <- do.call(rbind, lapply(ataques, `[[`, "direcionado"))
falhas_aleatorias <- do.call(rbind, lapply(ataques, `[[`, "aleatorias"))
medias_aleatorias <- do.call(rbind, lapply(ataques, `[[`, "medias"))
resumo_impacto <- do.call(rbind, lapply(ataques, `[[`, "resumo"))

#-------------------------------------------------------------------------------
### Tabelas comparativas

# Junta os ataques e as médias aleatórias usando a rede e a quantidade
# de remoções como referência, para comparar o mesmo passo do experimento.
comparacao <- merge(
  remocoes_direcionadas[, c("Rede", "Remocoes", "LCC_nos",
                            "LCC_pct_total_inicial", "LCC_pct_LCC_inicial",
                            "Caminho_medio_LCC")],
  medias_aleatorias[, c("Rede", "Remocoes", "LCC_nos_media",
                        "LCC_pct_total_media", "LCC_pct_LCC_media",
                        "Caminho_medio_LCC_media")],
  by = c("Rede", "Remocoes"), sort = TRUE
)
# Renomeia as medidas para identificar a qual tipo de remoção pertencem.
names(comparacao)[names(comparacao) == "LCC_nos"] <- "LCC_direcionado"
names(comparacao)[names(comparacao) == "LCC_nos_media"] <- "LCC_aleatorio_media"
names(comparacao)[names(comparacao) == "LCC_pct_total_inicial"] <- "LCC_pct_direcionado"
names(comparacao)[names(comparacao) == "LCC_pct_total_media"] <- "LCC_pct_aleatorio_media"
names(comparacao)[names(comparacao) == "Caminho_medio_LCC"] <- "Caminho_medio_direcionado"
names(comparacao)[names(comparacao) == "Caminho_medio_LCC_media"] <- "Caminho_medio_aleatorio_media"

# Salva as sequências de remoções, as médias e o resumo dos ataques.
salvar_csv(top10_ataques, "etapa3_top10_betweenness.csv")
salvar_csv(remocoes_direcionadas, "etapa3_remocoes_direcionadas.csv")
salvar_csv(falhas_aleatorias, "etapa3_falhas_aleatorias_repeticoes.csv")
salvar_csv(medias_aleatorias, "etapa3_medias_aleatorias.csv")
salvar_csv(comparacao, "etapa3_comparacao.csv")
salvar_csv(resumo_impacto, "etapa3_resumo_impacto.csv")

#-------------------------------------------------------------------------------
### Gráficos de resiliência

# Compara o ataque direcionado com a média das cinco falhas aleatórias.
# A função serve tanto para a LCC quanto para o caminho médio.
plotar_curvas <- function(nome, variavel = c("LCC", "CaminhoMedio")) {
  variavel <- match.arg(variavel)
  direcionado <- ataques[[nome]]$direcionado
  aleatorio <- ataques[[nome]]$medias
  x <- 0:10

  # Escolhe o indicador que aparece no eixo vertical do gráfico.
  if (variavel == "LCC") {
    y_direcionado <- direcionado$LCC_pct_LCC_inicial
    y_aleatorio <- aleatorio$LCC_pct_LCC_media
    dp <- aleatorio$LCC_pct_LCC_dp
    titulo <- paste(nome, "- Resiliência da maior componente (LCC)")
    rotulo_y <- "LCC (% da LCC inicial)"
    limites <- c(0, 105)
  } else {
    y_direcionado <- direcionado$Caminho_medio_LCC
    y_aleatorio <- aleatorio$Caminho_medio_LCC_media
    dp <- aleatorio$Caminho_medio_LCC_dp
    titulo <- paste(nome, "- Variação do caminho médio na LCC")
    rotulo_y <- "Caminho médio na LCC (arestas)"
    # Define os limites do gráfico considerando também o desvio-padrão.
    valores <- c(y_direcionado, y_aleatorio, y_aleatorio - dp, y_aleatorio + dp)
    limites <- range(valores[is.finite(valores)])
    margem <- max(0.1, diff(limites) * 0.12)
    limites <- c(max(0, limites[1] - margem), limites[2] + margem)
  }

  # Abre a área do gráfico sem desenhar os pontos ainda.
  # Assim, a faixa do desvio-padrão pode ficar atrás das duas curvas.
  plot(x, y_direcionado, type = "n", xlim = c(0, 10), ylim = limites,
       xaxt = "n", xlab = "Quantidade de nós removidos", ylab = rotulo_y,
       main = titulo, cex.main = 0.95)
  axis(1, at = x)
  grid(col = "#DDDDDD")

  # O polygon desenha a faixa azul entre a média menos um desvio-padrão
  # e a média mais um desvio-padrão; rev(x) fecha o contorno da área.
  inferior <- y_aleatorio - dp
  superior <- y_aleatorio + dp
  if (all(is.finite(inferior)) && all(is.finite(superior))) {
    polygon(c(x, rev(x)), c(inferior, rev(superior)),
            col = adjustcolor("#377EB8", alpha.f = 0.17), border = NA)
  }
  # Sobrepõe as duas curvas: azul para falhas aleatórias e
  # laranja para o ataque aos nós de maior intermediação.
  lines(x, y_aleatorio, type = "o", lwd = 2.2, pch = 16, cex = 0.7,
        col = "#377EB8")
  lines(x, y_direcionado, type = "o", lwd = 2.2, pch = 17, cex = 0.7,
        col = "#D95F02")
  legend("topright", legend = c("Ataque direcionado (betweenness)",
                                "Falha aleatória (média de 5)",
                                "Aleatório: +/- 1 desvio-padrão"),
         col = c("#D95F02", "#377EB8", adjustcolor("#377EB8", alpha.f = 0.3)),
         lty = 1, lwd = c(2.2, 2.2, 6), pch = c(17, 16, NA),
         cex = 0.70, bty = "n")
}

# Salva dois gráficos separados para cada rede.
for (nome in nomes_redes) {
  png(file.path(pasta_saida, paste0("etapa3_LCC_", nome, ".png")),
      width = 2300, height = 1600, res = 210)
  par(mar = c(4.5, 5, 4, 2))
  plotar_curvas(nome, "LCC")
  dev.off()

  png(file.path(pasta_saida, paste0("etapa3_CaminhoMedio_", nome, ".png")),
      width = 2300, height = 1600, res = 210)
  par(mar = c(4.5, 5, 4, 2))
  plotar_curvas(nome, "CaminhoMedio")
  dev.off()
}

# O mfrow organiza os quatro gráficos em duas linhas e duas colunas,
# permitindo comparar as redes na mesma imagem.
png(file.path(pasta_saida, "etapa3_resiliencia_comparativo.png"),
    width = 2800, height = 2100, res = 205)
par(mfrow = c(2, 2), mar = c(4.5, 4.5, 3.5, 1.5), cex = 0.9)
for (nome in nomes_redes) {
  plotar_curvas(nome, "LCC")
  plotar_curvas(nome, "CaminhoMedio")
}
dev.off()

################################################################################
### ETAPA 4 - COMPARAÇÃO E DIAGNÓSTICO ESTRUTURAL
################################################################################

#-------------------------------------------------------------------------------
### Comparação entre as redes

# Junta as métricas das etapas anteriores e destaca o efeito dos ataques
# sobre os nós do núcleo e sobre a maior componente conectada.
diagnosticar_rede <- function(nome) {
  # Recupera os resultados já calculados, sem repetir as análises.
  dados1 <- caracterizacao[caracterizacao$Rede == nome, ]
  dados2 <- resumo_kcore[resumo_kcore$Rede == nome, ]
  dados3 <- resumo_impacto[resumo_impacto$Rede == nome, ]
  removidos <- ataques[[nome]]$direcionado
  top10 <- ataques[[nome]]$top10

  # Procura a primeira remoção em que a LCC cai para 50% ou menos.
  # Se isso não acontecer, o passo é registrado como NA.
  metade <- removidos$Remocoes[removidos$LCC_pct_LCC_inicial <= 50]
  passo_metade <- if (length(metade)) min(metade) else NA_integer_

  # O diff mede a diferença entre duas remoções consecutivas.
  # A menor diferença indica a maior queda da LCC; somamos 1 porque
  # essa queda aparece na linha da remoção seguinte.
  quedas <- diff(removidos$LCC_nos)
  indice <- which.min(quedas) + 1L

  # Monta a tabela final com assortatividade, K-core, perdas da LCC
  # e a remoção que causou a maior fragmentação.
  data.frame(
    Rede = nome,
    Nos_totais = dados1$Nos,
    Fracao_removida_10_nos_pct = 100 * 10 / dados1$Nos,
    Assortatividade_grau = dados1$Assortatividade_grau,
    K_max = dados2$K_max,
    Percentual_nos_kmax = dados2$Percentual_nos_no_nucleo,
    Densidade_kmax = dados2$Densidade_nucleo_maximo,
    Top10_pertencem_ao_kmax = sum(top10$Pertence_ao_nucleo_maximo),
    Top10_coincidem_com_top5 = sum(top10$Tambem_esta_no_top5_do_nucleo),
    LCC_inicial = dados3$LCC_inicial,
    LCC_final_ataque = dados3$LCC_final_direcionado,
    LCC_final_aleatorio_media = dados3$LCC_final_aleatorio_media,
    Perda_LCC_ataque_pct = dados3$Perda_LCC_direcionado_pct,
    Perda_LCC_aleatorio_pct = dados3$Perda_LCC_aleatorio_pct,
    Passo_LCC_menor_igual_50_pct = passo_metade,
    Passo_maior_queda = removidos$Remocoes[indice],
    No_responsavel_maior_queda = removidos$ID_removido[indice],
    Tamanho_maior_queda_LCC = -quedas[indice - 1L]
  )
}

# Junta os diagnósticos das duas redes para a comparação final.
diagnostico <- do.call(rbind, lapply(nomes_redes, diagnosticar_rede))
salvar_csv(diagnostico, "etapa4_diagnostico_estrutural.csv")

cat("\nResumo final da comparação:\n")
print(diagnostico, row.names = FALSE, digits = 6)
cat("\nTabelas e gráficos salvos na pasta:", pasta_saida, "\n")
