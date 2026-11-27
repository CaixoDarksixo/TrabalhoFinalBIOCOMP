# -*- coding: utf-8 -*-
"""
Exercício 4 - Similaridade de Textos e Redes de Mensagens (DS879)

Analisa dois conjuntos de tweets dirigidos a companhias aéreas dos EUA
(@united e @virginamerica), retirados da base Twitter US Airline Sentiment.

Etapa 1: importação, limpeza e caracterização dos textos e dos rótulos.
Etapa 2: similaridade de Levenshtein normalizada entre todos os pares de tweets.
Etapa 3: construção das redes por limiar, escolha do limiar, métricas
         topológicas e detecção de comunidades (Louvain).

Saídas: tabelas CSV e figuras PNG na pasta "resultados".

Requisitos: pandas, numpy, matplotlib, rapidfuzz e igraph.
Execução: python scripts/analise_similaridade_tweets.py
"""

from pathlib import Path
import random
import re
import urllib.request

import numpy as np
import pandas as pd

import matplotlib
matplotlib.use("Agg")                      # gera figuras sem abrir janela
import matplotlib.pyplot as plt
from matplotlib.collections import LineCollection
from matplotlib.ticker import FuncFormatter

from rapidfuzz import process
from rapidfuzz.distance import Levenshtein
import igraph as ig

# --------------------------------------------------------------------------- #
# Configuração geral
# --------------------------------------------------------------------------- #

RAIZ = Path(__file__).resolve().parents[1]
PASTA_DADOS = RAIZ / "dados"
PASTA_SAIDA = RAIZ / "resultados"
PASTA_SAIDA.mkdir(exist_ok=True)

# Semente única para layouts e detecção de comunidades reproduzíveis.
SEMENTE = 42
random.seed(SEMENTE)
np.random.seed(SEMENTE)
try:
    ig.set_random_number_generator(random.Random(SEMENTE))
except AttributeError:
    pass

# Base Twitter US Airline Sentiment (Crowdflower/Kaggle). O espelho público
# evita depender de autenticação no Kaggle; o arquivo local tem prioridade.
URL_BASE = (
    "https://raw.githubusercontent.com/ruchitgandhi/"
    "Twitter-Airline-Sentiment-Analysis/master/Tweets.csv"
)

CONJUNTOS = {
    "United": "@united",
    "VirginAmerica": "@virginamerica",
}

# Malha de limiares: cobre a faixa pedida no enunciado (0,4 a 0,8) e também a
# zona de transição observada nos tweets (0,30 a 0,36).
LIMIARES = [0.30, 0.32, 0.34, 0.36, 0.40, 0.50, 0.60, 0.70, 0.80]
LIMIAR_FINAL = 0.32

CORES_SENTIMENTO = {
    "negative": "#d95f02",   # laranja
    "neutral": "#7570b3",    # roxo
    "positive": "#1b9e77",   # verde
}
TRADUCAO_SENTIMENTO = {
    "negative": "negativo",
    "neutral": "neutro",
    "positive": "positivo",
}


# --------------------------------------------------------------------------- #
# Funções auxiliares
# --------------------------------------------------------------------------- #

def salvar_csv(tabela, nome_arquivo):
    """Grava a tabela em UTF-8 na pasta de resultados, sem coluna de índices."""
    tabela.to_csv(PASTA_SAIDA / nome_arquivo, index=False, encoding="utf-8")


def carregar_base():
    """Lê Tweets.csv; se não existir, baixa o espelho público uma única vez."""
    caminho = PASTA_DADOS / "Tweets.csv"
    if not caminho.exists():
        PASTA_DADOS.mkdir(exist_ok=True)
        print("Baixando a base Twitter US Airline Sentiment...")
        urllib.request.urlretrieve(URL_BASE, caminho)
    return pd.read_csv(caminho)


def limpar_texto(texto):
    """Minúsculas, sem links, menções, códigos HTML e espaços repetidos."""
    texto = str(texto).lower()
    texto = re.sub(r"https?://\S+|www\.\S+|\{\{url\}\}", " ", texto)
    texto = re.sub(r"@\w+", " ", texto)
    texto = re.sub(r"&[a-z]+;|&#\d+;", " ", texto)
    texto = re.sub(r"\s+", " ", texto)
    return texto.strip()


def preparar_conjunto(base, nome, mencao):
    """Filtra os tweets da companhia, limpa os textos e caracteriza o conjunto."""
    selecao = base[base["text"].str.lower().str.contains(mencao, regex=False)].copy()
    selecao["texto_limpo"] = selecao["text"].map(limpar_texto)

    # Mensagens que ficaram vazias após a limpeza não entram na similaridade.
    selecao = selecao[selecao["texto_limpo"].str.len() > 0].copy()
    selecao["caracteres"] = selecao["texto_limpo"].str.len()
    selecao["palavras"] = selecao["texto_limpo"].str.split().map(len)

    caracterizacao = pd.DataFrame([{
        "Conjunto": nome,
        "Mencao": mencao,
        "Numero_tweets": len(selecao),
        "Tamanho_medio_caracteres": selecao["caracteres"].mean(),
        "Mediana_caracteres": selecao["caracteres"].median(),
        "Desvio_padrao_caracteres": selecao["caracteres"].std(),
        "Tamanho_medio_palavras": selecao["palavras"].mean(),
    }])

    contagem = selecao["airline_sentiment"].value_counts()
    rotulos = pd.DataFrame({
        "Conjunto": nome,
        "Sentimento": contagem.index,
        "Quantidade": contagem.values,
        "Percentual": 100 * contagem.values / len(selecao),
    })

    return {
        "nome": nome,
        "dados": selecao.reset_index(drop=True),
        "caracterizacao": caracterizacao,
        "rotulos": rotulos,
    }


# --------------------------------------------------------------------------- #
# ETAPA 1 - Importação, limpeza e caracterização
# --------------------------------------------------------------------------- #

def etapa1(base):
    print("\n" + "=" * 70)
    print("ETAPA 1 - IMPORTACAO, LIMPEZA E CARACTERIZACAO")
    print("=" * 70)

    conjuntos = {}
    for nome, mencao in CONJUNTOS.items():
        conjuntos[nome] = preparar_conjunto(base, nome, mencao)
        print(f"\nConjunto: {nome} ({mencao})")
        print(conjuntos[nome]["caracterizacao"].to_string(index=False))
        print(conjuntos[nome]["rotulos"].to_string(index=False))

    caracterizacao = pd.concat(
        [c["caracterizacao"] for c in conjuntos.values()], ignore_index=True
    )
    rotulos = pd.concat([c["rotulos"] for c in conjuntos.values()], ignore_index=True)
    salvar_csv(caracterizacao, "etapa1_caracterizacao.csv")
    salvar_csv(rotulos, "etapa1_distribuicao_rotulos.csv")
    return conjuntos


# --------------------------------------------------------------------------- #
# ETAPA 2 - Similaridade de Levenshtein
# --------------------------------------------------------------------------- #

def conferir_exemplo():
    """Confere a fórmula 1 - d/max(|a|,|b|) contra a biblioteca."""
    a, b = "Elisabete", "Elizabete"
    distancia = Levenshtein.distance(a, b)
    formula = 1 - distancia / max(len(a), len(b))
    biblioteca = Levenshtein.normalized_similarity(a, b)

    tabela = pd.DataFrame([{
        "Texto_A": a,
        "Texto_B": b,
        "Distancia_Levenshtein": distancia,
        "Maior_comprimento": max(len(a), len(b)),
        "Similaridade_formula": formula,
        "Similaridade_biblioteca": biblioteca,
        "Valores_iguais": np.isclose(formula, biblioteca),
    }])
    print("\nConferência do exemplo do enunciado:")
    print(tabela.to_string(index=False))
    salvar_csv(tabela, "etapa2_exemplo_elisabete.csv")


def plotar_histograma(valores, nome, eixo=None):
    """Histograma das similaridades, com média, mediana e limiar final."""
    eixo = eixo or plt.gca()
    eixo.hist(valores, bins=60, range=(0, 1), color="#377eb8",
              edgecolor="white", linewidth=0.4, alpha=0.85)
    media, mediana = valores.mean(), np.median(valores)
    eixo.axvline(media, color="#d95f02", lw=1.8, label=f"Média = {media:.3f}")
    eixo.axvline(mediana, color="#1b9e77", lw=1.8, ls="--",
                 label=f"Mediana = {mediana:.3f}")
    eixo.axvline(LIMIAR_FINAL, color="#e7298a", lw=1.5, ls=":",
                 label=f"Limiar final = {LIMIAR_FINAL:.2f}")
    eixo.set_xlim(0, 1)
    eixo.set_xlabel("Similaridade de Levenshtein normalizada")
    eixo.set_ylabel("Frequência (pares de tweets)")
    eixo.yaxis.set_major_formatter(FuncFormatter(
        lambda y, _: f"{y:,.0f}".replace(",", ".")
    ))
    eixo.set_title(nome, fontsize=11, fontweight="bold")
    eixo.legend(fontsize=8, frameon=False)
    eixo.grid(axis="y", color="#e5e5e5", linewidth=0.6)
    eixo.set_axisbelow(True)


def etapa2(conjuntos):
    print("\n" + "=" * 70)
    print("ETAPA 2 - SIMILARIDADE POR ALINHAMENTO (LEVENSHTEIN)")
    print("=" * 70)
    conferir_exemplo()

    resumos = []
    for nome, conjunto in conjuntos.items():
        textos = conjunto["dados"]["texto_limpo"].tolist()
        n = len(textos)

        # process.cdist calcula a matriz n x n de similaridade normalizada.
        S = process.cdist(textos, textos,
                          scorer=Levenshtein.normalized_similarity,
                          workers=-1)
        np.fill_diagonal(S, 0.0)

        pares = S[np.triu_indices(n, 1)]
        conjunto["matriz"] = S

        resumos.append({
            "Conjunto": nome,
            "Numero_tweets": n,
            "Numero_pares": len(pares),
            "Minimo": pares.min(),
            "Media": pares.mean(),
            "Desvio_padrao": pares.std(),
            "Q1": np.percentile(pares, 25),
            "Mediana": np.median(pares),
            "Q3": np.percentile(pares, 75),
            "P90": np.percentile(pares, 90),
            "P95": np.percentile(pares, 95),
            "P99": np.percentile(pares, 99),
            "Maximo": pares.max(),
            "Percentual_pares_0.32": 100 * (pares >= 0.32).mean(),
            "Percentual_pares_0.40": 100 * (pares >= 0.40).mean(),
        })

        fig, ax = plt.subplots(figsize=(7.5, 4.5), dpi=200)
        plotar_histograma(pares, f"{nome} - Distribuição das similaridades", ax)
        fig.tight_layout()
        fig.savefig(PASTA_SAIDA / f"etapa2_histograma_{nome}.png",
                    bbox_inches="tight")
        plt.close(fig)

        print(f"\n{nome}: {n} tweets, {len(pares)} pares")
        print(pd.DataFrame([resumos[-1]]).round(4).to_string(index=False))

    resumo = pd.DataFrame(resumos)
    salvar_csv(resumo, "etapa2_resumo_similaridade.csv")

    # Comparação lado a lado dos dois histogramas.
    fig, eixos = plt.subplots(1, 2, figsize=(13, 4.6), dpi=200)
    for ax, (nome, conjunto) in zip(eixos, conjuntos.items()):
        S = conjunto["matriz"]
        pares = S[np.triu_indices(len(S), 1)]
        plotar_histograma(pares, nome, ax)
    fig.suptitle("Distribuição das similaridades entre pares de tweets",
                 fontsize=12, fontweight="bold")
    fig.tight_layout()
    fig.savefig(PASTA_SAIDA / "etapa2_histogramas_comparativo.png",
                bbox_inches="tight")
    plt.close(fig)

    print("\nResumo da similaridade:")
    print(resumo.round(4).to_string(index=False))
    return resumo


# --------------------------------------------------------------------------- #
# ETAPA 3 - Redes
# --------------------------------------------------------------------------- #

def construir_rede(S, limiar):
    """Grafo não direcionado com aresta onde a similaridade atinge o limiar."""
    linhas, colunas = np.nonzero(np.triu(S >= limiar, 1))
    grafo = ig.Graph(n=S.shape[0],
                     edges=list(zip(linhas.tolist(), colunas.tolist())),
                     directed=False)
    grafo.es["weight"] = S[linhas, colunas].tolist()
    return grafo


def testar_limiares(conjuntos):
    """Avalia arestas, isolados, componentes e LCC em cada limiar."""
    print("\n" + "=" * 70)
    print("ETAPA 3 - CONSTRUCAO E ANALISE DAS REDES")
    print("=" * 70)

    registros = []
    for nome, conjunto in conjuntos.items():
        for limiar in LIMIARES:
            grafo = construir_rede(conjunto["matriz"], limiar)
            componentes = grafo.components()
            isolados = sum(1 for d in grafo.degree() if d == 0)
            tamanho_lcc = max(componentes.sizes())
            registros.append({
                "Conjunto": nome,
                "Limiar": limiar,
                "Nos": grafo.vcount(),
                "Arestas": grafo.ecount(),
                "Grau_medio": 2 * grafo.ecount() / grafo.vcount(),
                "Densidade": grafo.density(),
                "Tweets_isolados": isolados,
                "Percentual_isolados": 100 * isolados / grafo.vcount(),
                "Componentes": len(componentes),
                "Tamanho_LCC": tamanho_lcc,
                "Fracao_LCC": tamanho_lcc / grafo.vcount(),
            })

    tabela = pd.DataFrame(registros)
    salvar_csv(tabela, "etapa3_teste_limiares.csv")

    for nome in conjuntos:
        print(f"\nTeste de limiares - {nome}")
        sub = tabela[tabela["Conjunto"] == nome]
        print(sub.round(4).to_string(index=False))

    # Figura: proporção de tweets isolados e cobertura da LCC por limiar.
    fig, eixos = plt.subplots(1, 2, figsize=(13, 4.6), dpi=200, sharey=True)
    for ax, nome in zip(eixos, conjuntos):
        sub = tabela[tabela["Conjunto"] == nome]
        ax.plot(sub["Limiar"], sub["Percentual_isolados"], "o-",
                color="#d95f02", lw=2, label="Tweets isolados")
        ax.plot(sub["Limiar"], 100 * sub["Fracao_LCC"], "s-",
                color="#377eb8", lw=2, label="Maior componente (LCC)")
        ax.axvline(LIMIAR_FINAL, color="#e7298a", ls=":", lw=1.6,
                   label=f"Limiar final = {LIMIAR_FINAL:.2f}")
        ax.set_title(nome, fontsize=11, fontweight="bold")
        ax.set_xlabel("Limiar de similaridade")
        ax.set_xticks([0.30, 0.35, 0.40, 0.50, 0.60, 0.70, 0.80])
        ax.tick_params(axis="x", rotation=45)
        ax.set_ylim(0, 105)
        ax.grid(color="#e5e5e5", linewidth=0.6)
        ax.set_axisbelow(True)
    eixos[0].set_ylabel("Percentual dos tweets (%)")
    eixos[0].legend(fontsize=8, frameon=False, loc="center right")
    fig.tight_layout()
    fig.savefig(PASTA_SAIDA / "etapa3_sensibilidade_limiares.png",
                bbox_inches="tight")
    plt.close(fig)

    return tabela


def posicionar_rotulos(posicoes, candidatos):
    """Desloca rótulos verticalmente para evitar sobreposição entre eles."""
    xmin, ymin = posicoes.min(axis=0)
    xmax, ymax = posicoes.max(axis=0)
    dx, dy = xmax - xmin, ymax - ymin
    meia_largura, meia_altura = 0.16 * dx, 0.035 * dy
    deslocamentos = [0] + [sinal * passo * 0.055 * dy
                           for passo in range(1, 14)
                           for sinal in (1, -1)]

    colocados, resultado = [], []
    for x, y, texto in candidatos:
        for deslocamento in deslocamentos:
            y_teste = y + deslocamento
            caixa = (x - meia_largura, y_teste - meia_altura,
                     x + meia_largura, y_teste + meia_altura)
            sobrepoe = any(not (caixa[2] < outra[0] or caixa[0] > outra[2] or
                                caixa[3] < outra[1] or caixa[1] > outra[3])
                           for outra in colocados)
            if not sobrepoe:
                colocados.append(caixa)
                resultado.append((x, y_teste, texto))
                break
    return resultado


def desenhar_rede(grafo, posicoes, cores, tamanhos, titulo, caminho,
                  rotulos=None, legenda=None):
    """Desenha a rede com matplotlib, sem depender de Cairo."""
    fig, ax = plt.subplots(figsize=(11, 9), dpi=200)

    arestas = [[posicoes[a], posicoes[b]] for a, b in grafo.get_edgelist()]
    ax.add_collection(LineCollection(arestas, colors="#8c8c8c",
                                     linewidths=0.3, alpha=0.35, zorder=1))
    ax.scatter(posicoes[:, 0], posicoes[:, 1], s=tamanhos, c=cores,
               linewidths=0, zorder=2)

    if rotulos:
        for x, y, texto in rotulos:
            ax.text(x, y, texto, fontsize=8.5, fontweight="bold",
                    ha="center", va="center", zorder=3,
                    bbox=dict(boxstyle="round,pad=0.2", fc="white",
                              ec="#cccccc", alpha=0.85))

    if legenda:
        handles = [plt.Line2D([], [], marker="o", linestyle="", markersize=7,
                              markerfacecolor=cor, markeredgecolor="none",
                              label=rotulo)
                   for rotulo, cor in legenda]
        ax.legend(handles=handles, fontsize=9, frameon=False, loc="lower left")

    ax.set_title(titulo, fontsize=12, fontweight="bold")
    ax.set_aspect("equal")
    ax.axis("off")
    ax.margins(0.03)
    fig.tight_layout()
    fig.savefig(caminho, facecolor="white", bbox_inches="tight",
                pad_inches=0.05)
    plt.close(fig)


def calcular_layout(grafo):
    """Fruchterman-Reingold, com leve alongamento horizontal para o relatório."""
    pos = np.array(grafo.layout_fruchterman_reingold(niter=500).coords)
    pos = pos - pos.mean(axis=0)
    escala = pos.std(axis=0)
    escala[escala == 0] = 1
    pos = pos / escala
    pos[:, 0] *= 1.3
    return pos


def analisar_rede_final(conjuntos):
    """Métricas, comunidades e figuras da rede escolhida em LIMIAR_FINAL."""
    metricas = []
    comunidades_todas = []
    exemplos_todos = []

    for nome, conjunto in conjuntos.items():
        grafo = construir_rede(conjunto["matriz"], LIMIAR_FINAL)
        dados = conjunto["dados"]
        grafo.vs["sentimento"] = dados["airline_sentiment"].tolist()
        grafo.vs["texto"] = dados["text"].tolist()

        componentes = grafo.components()
        # A análise de comunidades e as figuras usam a maior componente, que
        # concentra a estrutura interpretável; as métricas globais continuam
        # sendo calculadas sobre a rede completa, com os tweets isolados.
        lcc = grafo.induced_subgraph(max(componentes, key=len))
        diametro = lcc.diameter() if lcc.vcount() > 1 else 0

        grupos = lcc.community_multilevel()   # Louvain
        membros = np.array(grupos.membership)
        sentimentos = np.array(lcc.vs["sentimento"])

        # Tabela de comunidades com composição de sentimento.
        linhas = []
        for cid in range(max(membros) + 1):
            indices = np.where(membros == cid)[0]
            contagem = pd.Series(sentimentos[indices]).value_counts()
            principal = contagem.index[0]
            linhas.append({
                "Conjunto": nome,
                "Comunidade": cid,
                "Tamanho": len(indices),
                "Negativos": int(contagem.get("negative", 0)),
                "Neutros": int(contagem.get("neutral", 0)),
                "Positivos": int(contagem.get("positive", 0)),
                "Sentimento_predominante": TRADUCAO_SENTIMENTO[principal],
                "Percentual_predominante": 100 * contagem.iloc[0] / len(indices),
            })
        tabela_com = pd.DataFrame(linhas).sort_values(
            "Tamanho", ascending=False
        ).reset_index(drop=True)
        comunidades_todas.append(tabela_com)
        salvar_csv(tabela_com, f"etapa3_comunidades_{nome}.csv")

        # Exemplos: tweets de maior grau nas cinco maiores comunidades.
        graus = np.array(lcc.degree())
        for _, linha in tabela_com.head(5).iterrows():
            indices = np.where(membros == linha["Comunidade"])[0]
            escolhidos = indices[np.argsort(-graus[indices])][:5]
            for v in escolhidos:
                exemplos_todos.append({
                    "Conjunto": nome,
                    "Comunidade": int(linha["Comunidade"]),
                    "Grau": int(graus[v]),
                    "Sentimento": lcc.vs[v]["sentimento"],
                    "Texto": lcc.vs[v]["texto"],
                })

        # Layout único, reutilizado nas duas figuras.
        posicoes = calcular_layout(lcc)
        graus_vis = np.array(lcc.degree())
        tamanhos = 18 + 22 * np.log1p(graus_vis)

        # Figura 1: cor por comunidade, rótulo com identificador e sentimento.
        k = membros.max() + 1
        paleta_tab = np.array(plt.get_cmap("tab20").colors)
        # Começa pelos tons escuros do tab20, mais distinguíveis entre si.
        ordem = list(range(0, 20, 2)) + list(range(1, 20, 2))
        paleta_com = paleta_tab[ordem][:k] if k <= 20 else plt.get_cmap("hsv")(
            np.linspace(0, 1, k)
        )
        cores_com = paleta_com[membros]

        candidatos = []
        for _, linha in tabela_com.head(6).iterrows():
            indices = np.where(membros == linha["Comunidade"])[0]
            x, y = posicoes[indices].mean(axis=0)
            texto = (f"C{int(linha['Comunidade'])} - {int(linha['Tamanho'])} "
                     f"tweets, {linha['Sentimento_predominante']}")
            candidatos.append((x, y, texto))
        rotulos = posicionar_rotulos(posicoes, candidatos)

        desenhar_rede(
            lcc, posicoes, cores_com, tamanhos,
            f"{nome} - comunidades na maior componente (limiar = {LIMIAR_FINAL:.2f})",
            PASTA_SAIDA / f"etapa3_rede_comunidades_{nome}.png",
            rotulos=rotulos,
        )

        # Figura 2: cor pelo sentimento do tweet.
        cores_sent = [CORES_SENTIMENTO[s] for s in lcc.vs["sentimento"]]
        desenhar_rede(
            lcc, posicoes, cores_sent, tamanhos,
            f"{nome} - sentimento dos tweets na maior componente "
            f"(limiar = {LIMIAR_FINAL:.2f})",
            PASTA_SAIDA / f"etapa3_rede_sentimentos_{nome}.png",
            legenda=[("Negativo", CORES_SENTIMENTO["negative"]),
                     ("Neutro", CORES_SENTIMENTO["neutral"]),
                     ("Positivo", CORES_SENTIMENTO["positive"])],
        )

        metricas.append({
            "Conjunto": nome,
            "Limiar": LIMIAR_FINAL,
            "Ordem": grafo.vcount(),
            "Arestas": grafo.ecount(),
            "Grau_medio": 2 * grafo.ecount() / grafo.vcount(),
            "Densidade": grafo.density(),
            "Diametro_LCC": diametro,
            "Transitividade": grafo.transitivity_undirected(),
            "Componentes": len(componentes),
            "Tamanho_LCC": lcc.vcount(),
            "Fracao_LCC": lcc.vcount() / grafo.vcount(),
            "Tweets_isolados": sum(1 for d in grafo.degree() if d == 0),
            "Fora_da_LCC": grafo.vcount() - lcc.vcount(),
            "Comunidades_Louvain": int(membros.max()) + 1,
            "Modularidade": grupos.modularity,
        })

        print(f"\nRede final - {nome} (limiar = {LIMIAR_FINAL:.2f})")
        print(pd.DataFrame([metricas[-1]]).round(4).to_string(index=False))
        print("\nCinco maiores comunidades:")
        print(tabela_com.head(5).round(1).to_string(index=False))

    metricas = pd.DataFrame(metricas)
    salvar_csv(metricas, "etapa3_metricas_rede_final.csv")
    salvar_csv(pd.concat(comunidades_todas, ignore_index=True),
               "etapa3_comunidades_todas.csv")
    salvar_csv(pd.DataFrame(exemplos_todos),
               "etapa3_exemplos_comunidades.csv")
    return metricas


# --------------------------------------------------------------------------- #
# Execução
# --------------------------------------------------------------------------- #

def main():
    base = carregar_base()
    conjuntos = etapa1(base)
    etapa2(conjuntos)
    testar_limiares(conjuntos)
    metricas = analisar_rede_final(conjuntos)

    print("\n" + "=" * 70)
    print("RESUMO FINAL")
    print("=" * 70)
    print(metricas.round(4).to_string(index=False))
    print(f"\nTabelas e figuras gravadas em: {PASTA_SAIDA}")


if __name__ == "__main__":
    main()
