
#' Este script acompanha o "Exercício 4", carregando no RStudio 
#' sugestões de dados indicados na tarefa do Moodle, juntamente com 
#' sugestões de análise.

################################################################################
### Script Mínimo: similaridade entre tweets por alinhamento local
################################################################################
library(fastNaiveBayes)  # dados
library(stringdist)      # similaridade
library(igraph)          # rede

# Todos os tweets de uma companhia (texto + sentimento)
data(tweets)
d  <- tweets[grepl("@virginamerica", tolower(tweets$text)), ]
tw <- trimws(tolower(gsub("https?://\\S+|@\\w+", "", d$text)))

# Matriz de similaridade: 0 = nada em comum, 1 = idênticos
S <- stringsimmatrix(tw, tw, method = "lv")

# Poda: mantém só os pares acima do limiar
limiar <- 0.33
A <- S * (S >= limiar)
diag(A) <- 0

# Rede: nós = tweets, arestas = tweets semelhantes
g <- graph_from_adjacency_matrix(A, mode = "undirected", weighted = TRUE)
V(g)$sentimento <- d$airline_sentiment
g <- delete_vertices(g, degree(g) == 0)

# Grupos de tweets semelhantes
grupos <- cluster_louvain(g)
memb   <- membership(grupos)

# Sentimento predominante em cada grupo
traducao <- c(negative = "negativo", neutral = "neutro", positive = "positivo")
rotulo <- tapply(V(g)$sentimento, memb, function(s) {
  t <- table(s)
  paste0(traducao[names(which.max(t))], " (", round(100 * max(t) / sum(t)), "%)")
})

# Gráfico com o rótulo no centro de cada grupo
set.seed(879)
lay <- norm_coords(layout_with_fr(g))
plot(grupos, g, layout = lay, rescale = FALSE,
  vertex.size = 3, vertex.label = NA)

cx <- tapply(lay[, 1], memb, mean)
cy <- tapply(lay[, 2], memb, mean)
grandes <- names(which(table(memb) >= 5))   # só rotula grupos com 5+ tweets
text(cx[grandes], cy[grandes], rotulo[grandes], font = 2, cex = 0.9)


