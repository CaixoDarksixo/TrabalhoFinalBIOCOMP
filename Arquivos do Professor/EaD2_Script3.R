
#' Este script acompanha o "Exercício 2" e demonstra diferentes formas de
#' representar e analisar redes.

################################################################################
### Carregar pacotes
################################################################################
library(RGraphSpace)
library(igraph)
library(networkdata)
library(ggplot2)
library(ComplexHeatmap)
library(circlize)
library(TreeAndLeaf)

#-------------------------------------------------------------------------------
# Lista as redes disponíveis no pacote networkdata.
l <- data(package = "networkdata")
net_df <- as.data.frame(l$results)[,c("Item","Title")]

head(net_df)
#> Item                                Title
#> 1   adjnoun           Words in David Copperfield
#> 2  animal_1 Fishstickleback Proximity (weighted)
#> 3 animal_10                   Philetairus socius
#> 4 animal_11                           Wild birds
#> 5 animal_12            Ants Proximity (weighted)
#> 6 animal_13         Ants Trophallaxis (weighted)

#-------------------------------------------------------------------------------
# Selecione uma rede de interesse
net_df[ grep("Raiders",net_df$Title), ]
net_df[ grep("Jones",net_df$Title), ]
#> movie_367
#> movie_368
#> movie_369
#> movie_406

g <- movie_367

################################################################################
### Representação visual da rede
################################################################################

# Converte o objeto igraph em um objeto GraphSpace.
gs <- GraphSpace(g, layout = layout_with_kk(g))
plotGraphSpace(gs, add.label = TRUE)

################################################################################
### LISTA DE ARESTAS
################################################################################

# Cada linha representa uma aresta, definida pelo par de nodos conectados
head(as_edgelist(g))
#> [1,] "BRODY"   "INDY"   
#> [2,] "BRODY"   "SALLAH" 
#> [3,] "BRODY"   "VOGEL"  
#> [4,] "BRODY"   "DONOVAN"
#> [5,] "DONOVAN" "HENRY"  
#> [6,] "DONOVAN" "KAZIM" 

################################################################################
### LISTA DE ADJACÊNCIA
################################################################################

# Para cada nó, lista os nodos diretamente conectados a ele
as_adj_list(g)[1:3]
#> $BRODY
#> + 6/24 vertices, named, from fdb0caa:
#>     [1] DONOVAN ELSA    HENRY   INDY    SALLAH  VOGEL  


################################################################################
### ALGORITMOS DE DETECÇÃO DE COMUNIDADES
################################################################################

#-------------------------------------------------------------------------------
# Detecção da estrutura de comunidades com base na intermediação 
# das arestas da rede. A ideia é que arestas entre comunidades têm alta
# intermediação. O algoritmo remove sucessivamente essas arestas para 
# identificar as comunidades.
com <- cluster_edge_betweenness(g)
plot(com, g)

#-------------------------------------------------------------------------------
# Esta função implementa um algoritmo de otimização da modularidade para
# identificar a estrutura de comunidades. A ideia é maximizar a modularidade
# de forma hierárquica, de modo que cada nó fique na comunidade em que mais
# contribui para a modularidade. O processo se repete até que não seja possível
# melhorá-la.
com <- cluster_louvain(g)
plot(com, g)

#-------------------------------------------------------------------------------
# Esta função tenta encontrar subgrafos densamente conectados por meio de
# caminhadas aleatórias. A ideia é que caminhadas aleatórias curtas tendem 
# a permanecer dentro da mesma comunidade.
com <- cluster_walktrap(g)
plot(com, g)

#-------------------------------------------------------------------------------
# Detecta comunidades simulando a expansão e contração de fluidos no grafo.
com <- cluster_fluid_communities(g, 2)
plot(com, g)


################################################################################
### MATRIZ DE CONEXÃO
################################################################################

# Representa as conexões entre todos os pares de nodos
M <- as.matrix(as_adjacency_matrix(g))

M[1:4, 1:4]
#>         BRODY BUTLER DONOVAN ELSA
#> BRODY       0      0       1    1
#> BUTLER      0      0       0    0
#> DONOVAN     1      0       0    1
#> ELSA        1      0       1    0

#-------------------------------------------------------------------------------
# Visualiza a matriz de conexão como um heatmap
col_fun = colorRamp2(c(0, 1), c("grey", "red"))
Heatmap(M, col = col_fun,
    clustering_method_rows = "complete",
    clustering_method_columns = "complete", 
    show_heatmap_legend = FALSE)

# Altera o método de agrupamento das colunas.
ht <- Heatmap(M, col = col_fun, 
    clustering_method_rows = "complete",
    clustering_method_columns = "ward.D2",
    show_heatmap_legend = FALSE)
ht

#-------------------------------------------------------------------------------
# Extrai o dendrograma de linhas do heatmap
ht <- draw(ht)
row_hclust <- as.hclust(ComplexHeatmap::row_dend(ht))
plot(row_hclust)


################################################################################
### MATRIZ DE CONEXÃO COM ATRIBUTO DAS ARESTAS
################################################################################

# Calcula a intermediação de cada aresta e armazena o resultado como atributo
E(g)$betweenness <- edge_betweenness(g)

# Cria uma matriz de conexão usando a intermediação das arestas como valor
M <- as.matrix(as_adjacency_matrix(g, attr = "betweenness"))

# Visualiza a matriz de conexão como um heatmap.
ramp <- colorRamp2(range(M), c("#bcdff1", "#d00000")) 
Heatmap(M, col = ramp)


################################################################################
### TREEANDLEAF
################################################################################

#-------------------------------------------------------------------------------
# Converte o dendrograma em um objeto igraph
tal <- treeAndLeaf(row_hclust)

#-------------------------------------------------------------------------------
# Converte o novo objeto igraph em um GraphSpace
gs_tal <- GraphSpace(tal, layout = layout_with_kk(tal))

#-------------------------------------------------------------------------------
# Ajusta alguns atributos visuais

# Calcula o grau dos nodos da rede original
grau_nodos <- igraph::degree(g)

# Define um tamanho pequeno para os nodos internos
gs_tal$nodeSize <- 1

# Define um tamanho proporcional ao grau para os nodos folha
idx <- match(names(grau_nodos), gs_tal$name)
gs_tal$nodeSize[idx] <- grau_nodos/2

# Ajusta outros atributos visuais
gs_tal$nodeLineWidth <- 0.5
gs_tal$nodeLabelSize <- 3

# Usa rótulos menores para os nós internos
gs_tal$nodeLabelSize[!gs_tal$isLeaf] <- 1

#-------------------------------------------------------------------------------
# Visualiza o GraphSpace
plotGraphSpace(gs_tal, add.label = TRUE)

################################################################################
### MULTIPLICANDO A MATRIZ POR ELA MESMA
################################################################################

# Recria a matriz de conexão simples (1 = conectados, 0 = não conectados)
A <- as.matrix(as_adjacency_matrix(g))

# A %*% A é a multiplicação de matrizes
A2 <- A %*% A

# A2[i,j] conta os caminhos de 2 passos entre i e j, ou seja,
# quantos personagens i e j têm EM COMUM.
A2["INDY", "HENRY"]

# Conferindo pelo lado do grafo:
intersect(names(neighbors(g, "INDY")), names(neighbors(g, "HENRY")))

# E a diagonal? Ir de i até i em 2 passos = ir e voltar por cada vizinho.
# Por isso a diagonal de A2 é igual ao grau de cada nó.
all(diag(A2) == igraph::degree(g))

#-------------------------------------------------------------------------------
# Dá para mostrar isso fazendo a conta "à mão" no R:

# Linha de INDY e coluna de HENRY, lado a lado
cbind(INDY = A["INDY", ], HENRY = A[, "HENRY"])

# Multiplica posição por posição: só fica 1 onde os dois são 1
A["INDY", ] * A[, "HENRY"]

# Soma: é exatamente o valor calculado por %*%
sum(A["INDY", ] * A[, "HENRY"])
A2["INDY", "HENRY"]

################################################################################
### RECORTAR A MATRIZ
################################################################################

#-------------------------------------------------------------------------------
# Extrair um subgrafo
grupo <- c("INDY", "HENRY", "VOGEL", "IRENE")
A[grupo, grupo]
sum(A[grupo, grupo]) / 2   # arestas dentro do grupo (cada uma aparece 2 vezes)
ecount(induced_subgraph(g, grupo))
Heatmap(A[grupo, grupo], col = colorRamp2(c(0, 1), c("grey", "red")),
  cluster_rows = FALSE, cluster_columns = FALSE,
  row_names_gp = gpar(fontsize = 10),
  show_column_names = FALSE,
  show_heatmap_legend = FALSE)

#-------------------------------------------------------------------------------
# Reordenar linhas e colunas = mesmo grafo, outra "arrumação"
com <- cluster_louvain(g)
ordem <- order(membership(com))
Heatmap(A[ordem, ordem], col = colorRamp2(c(0, 1), c("grey", "red")),
  cluster_rows = FALSE, cluster_columns = FALSE,
  row_names_gp = gpar(fontsize = 10),
  show_column_names = FALSE,
  row_split = membership(com)[ordem], 
  column_split = membership(com)[ordem],
  show_heatmap_legend = FALSE)

################################################################################
### COMPLEMENTO (1 − A)
################################################################################

#-------------------------------------------------------------------------------
# Trocar 0 por 1 e 1 por 0 gera a rede das "ausências".
Ac <- 1 - A
diag(Ac) <- 0
g_comp <- graph_from_adjacency_matrix(Ac, mode = "undirected")
plot(g_comp)
sort(igraph::degree(g_comp))

################################################################################
### SOMA DE MATRIZES
################################################################################

#-------------------------------------------------------------------------------
# Somar matrizes = juntar redes. Se movie_368 e movie_369 forem os outros filmes 
# da série, somar as matrizes cria uma rede da trilogia em que o peso conta em 
# quantos filmes cada dupla contracenou. O único cuidado é alinhar os nomes, 
# porque os personagens mudam de um filme para outro.

#-------------------------------------------------------------------------------
todos <- sort(unique(c(V(movie_367)$name, V(movie_368)$name, V(movie_369)$name)))
todos[grep("IND",todos)] 
# [1] "INDIANA" "INDY"

#-------------------------------------------------------------------------------
# Renomear INDIANA para INDY
V(movie_367)$name[V(movie_367)$name == "INDIANA"] <- "INDY"
V(movie_368)$name[V(movie_368)$name == "INDIANA"] <- "INDY"
V(movie_369)$name[V(movie_369)$name == "INDIANA"] <- "INDY"

#-------------------------------------------------------------------------------
todos <- sort(unique(c(V(movie_367)$name, V(movie_368)$name, V(movie_369)$name)))
todos[grep("IND",todos)] 
expandir <- function(rede) {
  X <- as.matrix(as_adjacency_matrix(rede))
  B <- matrix(0, length(todos), length(todos), dimnames = list(todos, todos))
  B[rownames(X), colnames(X)] <- X
  B
}
S <- expandir(movie_367) + expandir(movie_368) + expandir(movie_369)
g_serie <- graph_from_adjacency_matrix(S, mode = "undirected", weighted = TRUE)
plot(g_serie, edge.width = E(g_serie)$weight * 2)

A <- as.matrix(as_adjacency_matrix(g_serie))

#-------------------------------------------------------------------------------
# Reordenar linhas e colunas = mesmo grafo, outra "arrumação"
com <- cluster_louvain(g_serie)
ordem <- order(membership(com))
Heatmap(A[ordem, ordem], col = colorRamp2(c(0, 1), c("grey", "red")),
  cluster_rows = FALSE, cluster_columns = FALSE, 
  row_names_gp = gpar(fontsize = 7),
  show_column_names = FALSE,
  row_split = membership(com)[ordem], 
  column_split = membership(com)[ordem],
  show_heatmap_legend = FALSE)

#-------------------------------------------------------------------------------
# Converte o objeto igraph em um objeto GraphSpace.
gs_serie <- GraphSpace(g_serie, layout = layout_with_kk(g_serie))
plotGraphSpace(gs_serie, add.label = TRUE)
