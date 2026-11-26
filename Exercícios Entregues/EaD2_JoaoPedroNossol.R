library(plyr)
library(dplyr)
library(ggplot2)
library(stringr)
library(RColorBrewer)
library(igraph)
library(RGraphSpace)

################################################################################
### 
### ETAPA 1
###
### Carregamento da tabela de dados "Bio-grid-mouse"
### https://networkrepository.com/bio-grid-mouse.php
################################################################################
mouse  <- read.table("C:/Users/JoãoPedroNossol/Desktop/Homework/bio-grid-mouse.edges", 
                        header = F, comment.char = "%",  sep = ",")

################################################################################
### Conversão dos dados em um objeto igraph
################################################################################
head(mouse)
network <- as.matrix(mouse [,1:2])
# O índice começa no 0 então tem que adicionar 1 para funcionar
network <- network + 1
# A rede é não direcionada 
network <- igraph::graph_from_edgelist(network, directed = FALSE)
class(network)
#[1] "igraph"

#-------------------------------------------------------------------------------
################################################################################
### Caracterização Topológica (Pré-filtragem)
################################################################################


# Verifica a ordem e o tamanho (número total de vértices e arestas)
vcount(network)
# [1] 1455
ecount(network)
# [1] 3272

#-------------------------------------------------------------------------------

# Análise do grau dos nós (nodos)
dg <- igraph::degree(network)
#--- Grau médio
mean(dg)
# [1] 4.497595
#--- Os 5 graus mais frequentes
table(dg)[1:5]
#  0   2   4   6   8 
#  5 879 266 123  70 

#-------------------------------------------------------------------------------
# Verifica a densidade (proporção entre conexões existentes e possíveis)
edge_density(network)
# [1] 0.003093256

#-------------------------------------------------------------------------------
# Verifica o diâmetro (maior distância geodésica entre dois nós)
diameter(network)
# [1] 30

#-------------------------------------------------------------------------------
# Verifica a transitividade (coeficiente de agrupamento/clustering coefficient)
# Define a probabilidade de que os vértices adjacentes de um nó estejam conectados
transitivity(network, type = "global")
# [1] 0.02012522

################################################################################
### Visualizando com o RGraphSpace
################################################################################
V(network)$nodeSize <- 1
V(network)$nodeColor <- "lightblue"
E(network)$edgeLineWidth <- 0.5
E(network)$edgeColor <- "darkblue"
gs <- GraphSpace(network, layout = layout_with_kk(network))
plotGraphSpace(gs)

#-------------------------------------------------------------------------------
################################################################################
### 
### ETAPA 2
###
################################################################################

# Remove nós de grau zero (isolados), limpa e refaz o grafo
network2 <- delete_vertices(network, v = igraph::degree(network)==0 )
# Remove loops
network2 <- igraph::simplify(network2)

V(network2)$nodeSize <- 1
V(network2)$nodeColor <- "lightblue"
E(network2)$edgeLineWidth <- 0.5
E(network2)$edgeColor <- "darkblue"

gs2 <- GraphSpace(network2, layout = layout_with_drl(network2))
plotGraphSpace(gs2)

#-------------------------------------------------------------------------------
# Extrai o subgrafo contendo o maior componente conexo
network3 <- largest_component(network)

# Simplifica a rede removendo loops
network3 <- igraph::simplify(network3)

V(network3)$nodeSize <- 1
V(network3)$nodeColor <- "lightblue"
E(network3)$edgeLineWidth <- 0.5
E(network3)$edgeColor <- "darkblue"

gs3 <- GraphSpace(network3, layout = layout_with_drl(network3))
plotGraphSpace(gs3)

################################################################################
### Caracterização Topológica (Pós-filtragem)
################################################################################

#-------------------------------------------------------------------------------
# Verifica nova ordem e tamanho
vcount(network3)
# [1] 791 #era 1455
ecount(network3)
# [1] 1098 #era 3272

#-------------------------------------------------------------------------------
# Reavalia o grau dos nós
dg <- igraph::degree(network3)
#--- Novo grau médio
mean(dg)
# [1] 2.776233 era 4.497595
#--- Novos 5 graus mais frequentes
table(dg)[1:5]
#      2   4   6   8  10 
#    409 151  86  53  28 

#-------------------------------------------------------------------------------
# Verifica a nova densidade
edge_density(network3)
# [1] 0.003514219 #era 0.003093256

#-------------------------------------------------------------------------------
# Verifica o diâmetro 
# que permanece o mesmo, pois o caminho mais longo está no componente principal
diameter(network3)
# [1] 30

#-------------------------------------------------------------------------------
# Verifica a nova transitividade
transitivity(network3, type = "global")
# [1] 0.01978768 #era 0.02012522

#-------------------------------------------------------------------------------
################################################################################
### 
### ETAPA 3
###
################################################################################
#-------------------------------------------------------------------------------
# Calcula o grau e a intermediação dos nodos da rede
grau_nodos   <- igraph::degree(network)
intermediacao <- igraph::betweenness(network, directed = FALSE)

# Vê os 5 maiores graus
head(grau_nodos)
#[1] 56 16  6  8 10 10

# Vê as 5 maiores intermediações
head(intermediacao)
#[1] 27910.9599  5333.0439   742.1176   762.2159  1729.1432  1418.4271

# Cria uma tabela com os nodos pelo grau e pela intermediação
tabela_importancia <- data.frame(
  Nodo_ID         = 1:vcount(network),
  Grau          = grau_nodos,
  Intermediacao = intermediacao
)

#Pega os 5 nodos com maior grau
top5_grau <- tabela_importancia %>%
  arrange(desc(Grau)) %>%
  head(5)
print(top5_grau)
#Nodo_ID Grau Intermediacao
#1    65  222      65383.13
#2   163  148      67909.02
#3   155   92      12004.03
#4    34   90      43026.52
#5  1362   88       1077.00

# Pega os 5 nodos com maior intermediação
top5_betweenness <- tabela_importancia %>%
  arrange(desc(Intermediacao)) %>%
  head(5)
print(top5_betweenness)
#Nodo_ID Grau Intermediacao
#1  1270   56     119857.46
#2    56   12      89099.74
#3   163  148      67909.02
#4   465   30      65564.45
#5    65  222      65383.13

#-------------------------------------------------------------------------------
################################################################################
### 
### ETAPA 4
###
################################################################################
#-------------------------------------------------------------------------------
################################################################################
### VISUALIZAÇÃO
################################################################################

# Calcula o grau dos nodos da rede original
grau_nodos <- igraph::degree(network)

# Define um tamanho proporcional ao grau para os nodos
V(network)$nodeSize <- sqrt(grau_nodos/2)

# Atribui uma cor para cada nodo com base no seu grau
max_grau <- max(grau_nodos)
# Soma +1 para que os nodos com grau 0 seja mapeados pra primeira cor
paleta <- colorRampPalette(brewer.pal(9, "Reds"))(max_grau + 1)
V(network)$nodeColor <- paleta[grau_nodos + 1]

gs <- GraphSpace(network, layout = layout_with_kk(network))
plotGraphSpace(gs)

################################################################################
### ALGORITMOS DE DETECÇÃO DE COMUNIDADES
################################################################################

#-------------------------------------------------------------------------------
# Detecção da estrutura de comunidades com base na intermediação 
# das arestas da rede.

# A network 3 é a única visualizável
com <- cluster_edge_betweenness(network3)
plot(com, network3, vertex.label = NA)


#-------------------------------------------------------------------------------
# Algoritmo Cluster-Louvain

com <- cluster_louvain(network3)
plot(com, network3, vertex.label = NA)

#-------------------------------------------------------------------------------
# Walktrap
com <- cluster_walktrap(network3)
plot(com, network3, vertex.label = NA)

#-------------------------------------------------------------------------------
# Detecta comunidades simulando a expansão e contração de fluidos no grafo.
com <- cluster_fluid_communities(network3, 2)
plot(com, network3, vertex.label = NA)

#-------------------------------------------------------------------------------
################################################################################
### VISUALIZAÇÃO COM COMUNIDADES
################################################################################

# Executa o algoritmo de louvain
comunidades_louvain <- igraph::cluster_louvain(network3)

# Extrai a comunidade de cada nodo
grupos <- igraph::membership(comunidades_louvain)

# Calcula o grau dos nodos da network3
grau_network3 <- igraph::degree(network3)

# Define cores para as comunidades automaticamente
num_comunidades <- max(grupos)
paleta_comunidades <- colorRampPalette(brewer.pal(min(num_comunidades, 9), "Set1"))(num_comunidades)

# Mapeia os tamanhos (proporcional ao grau) e as cores (comunidades)
tamanhos_nos <- sqrt(grau_network3) * 3  #
cores_nos    <- paleta_comunidades[grupos]

# Gera a plotagem
plot(
  network3, 
  layout       = layout_with_fr(network3), 
  vertex.size  = tamanhos_nos, 
  vertex.color = cores_nos,
  vertex.label = NA,             
  edge.color   = "lightblue",
  edge.width   = 0.5
)
