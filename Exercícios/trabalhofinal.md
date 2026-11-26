PROJETO FINAL – DS879

O objetivo deste projeto é integrar os conceitos e as técnicas desenvolvidos ao longo da disciplina, reunindo os quatro exercícios realizados em um único trabalho. A proposta é revisitar as atividades anteriores, revisar os procedimentos, aprimorar as análises e consolidar os resultados em um projeto integrado.

O trabalho deve representar uma evolução do que foi desenvolvido em aula. O processo é semelhante ao desenvolvimento de um software ou script de análise: uma construção iterativa, na qual cada etapa é revisitada e aperfeiçoada até se chegar a um resultado final. Espera-se que cada grupo retome suas análises, incorpore os conhecimentos adquiridos ao longo da disciplina e produza um resultado final consistente.

O projeto deve ser realizado em grupos de até três alunos.

Cada grupo deverá utilizar as redes trabalhadas nos exercícios anteriores, sendo permitido substituir ou acrescentar datasets, desde que a mudança seja justificada no relatório. Recomendação: antes de começar, releiam os quatro enunciados e os relatórios entregues, anotando o que funcionou, o que ficou incompleto e o que poderia ser feito de outra forma.

# O DESAFIO: DOS EXERCÍCIOS AO PROJETO

Os quatro exercícios formam uma sequência: primeiro representamos uma rede (Exercício 1), depois a caracterizamos (Exercício 2), em seguida testamos sua estrutura sob estresse (Exercício 3) e, por fim, construímos uma rede a partir de dados não estruturados (Exercício 4). O projeto final deve preservar essa sequência, seguindo as etapas abaixo:

Etapa 1. Revisão dos Exercícios

Revisitem cada exercício e identifiquem as lacunas e decisões que merecem ser revistas (por exemplo, a escolha do dataset, a limpeza dos dados, a interpretação de uma métrica ou o limiar de similaridade). Corrijam e aprimorem o que for necessário e registrem as principais alterações, que farão parte do relatório.

Etapa 2. Integração do Script

Reúnam os códigos dos quatro exercícios em um único script (ou conjunto organizado de scripts), comentado e reprodutível. Etapas que se repetem nos exercícios, como importação, limpeza e caracterização (Ordem, Tamanho, Densidade, Diâmetro e Transitividade), devem ser escritas uma única vez, na forma de funções, e aplicadas a todas as redes. O script deve gerar todas as tabelas e figuras apresentadas no relatório.

Etapa 3. Articulação das Análises

Organizem os resultados na sequência dos exercícios, mostrando como cada análise se apoia na anterior:

– Representação (Exercício 1): para cada rede, o que representam os nós, as arestas e seus atributos.

– Caracterização (Exercício 2): métricas globais, identificação de hubs (grau e Betweenness) e detecção de comunidades.

– Robustez e hierarquia (Exercício 3): decomposição em K-core, assortatividade e simulação de ataque direcionado e falha aleatória.

– Redes de mensagens (Exercício 4): construção da rede de similaridade entre tweets e escolha do limiar. A rede final deve ser submetida, ao menos, à caracterização, à identificação de hubs e à detecção de comunidades, permitindo compará-la com as demais redes.

Etapa 4. Síntese e Comparação

Comparem todas as redes analisadas. Quais propriedades elas compartilham e em que diferem? Como o domínio de origem (social, biológico, tecnológico, mensagens) influencia a estrutura, os hubs, as comunidades e a resiliência? Os resultados de um exercício ajudam a explicar os de outro?

Dica: uma tabela comparativa com as métricas de todas as redes (Ordem, Densidade, Diâmetro, Transitividade, k-max e assortatividade) é um bom ponto de partida para a síntese.

# RELATÓRIO DE ENTREGA

O relatório (8 a 12 páginas) deve ser organizado obrigatoriamente nas seguintes seções:

    Identificação do Grupo

    Introdução

    Materiais e Métodos (datasets, ferramentas e estrutura do script)

    Resultados (na sequência dos Exercícios 1 a 4)

    Discussão Integrada

    Conclusão
    Declaração de Uso de Inteligência Artificial (IA)

    Referências Bibliográficas

Pontos fundamentais para observar no relatório:

    Integração: o documento deve ser lido como um único trabalho, com um fio condutor, e não como quatro relatórios colocados lado a lado.

    Evolução: na seção Registro de Revisões, indiquem de forma objetiva o que foi alterado em relação às versões entregues e por quê.

    Reprodutibilidade: os resultados apresentados devem corresponder ao script entregue.

# CRITÉRIOS DE AVALIAÇÃO:

O projeto será avaliado considerando a integração e a coerência entre os quatro exercícios, as melhorias realizadas em relação às versões entregues, a organização e a reprodutibilidade do script e a clareza do relatório.

# FORMA DE ENVIO:

    Relatório em PDF e o Script contendo o código (comentado). Submeta todos os arquivos solicitados, separadamente ou zipado. Em caso de projeto em grupo, apenas um integrante do grupo deve submeter em nome dos demais, garantido que todos os integrantes do grupo estejam devidamente identificados.

# REFERÊNCIAS

CSARDI, Gabor; NEPUSZ, Tamas. The igraph software package for complex network research. InterJournal, Complex Systems, v. 1695, n. 5, p. 1-9, 2006. Disponível em: < https://igraph.org >

Enunciados dos Exercícios 1 a 4 da disciplina (Material de Apoio).
