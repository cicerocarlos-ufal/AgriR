# AgriR: guia do aplicativo Shiny

O aplicativo do AgriR faz, sem programação, o sorteio do delineamento, a estatística descritiva e a ANOVA com desdobramento, comparação de médias e regressão. Este guia mostra as telas principais com os dados de exemplo do pacote.

## Abrir o aplicativo

O aplicativo abre no navegador com um comando no R. É preciso ter o pacote shiny instalado.

```r
install.packages("shiny")   # apenas na primeira vez
library(AgriR)
run_app()
```

A barra superior tem quatro menus:

| Menu | Telas | Para que serve |
| --- | --- | --- |
| Simulation | About, Histogram, Confidence Interval, Mean test | Simulações para aula: intervalo de confiança e comparação de duas médias |
| Experimental Design | (uma tela) | Sorteio do delineamento, croqui e caderno de campo |
| Basic Statistics | Descriptive, Histogram, Means, Pairwise Test Means | Estatística descritiva, distribuição de frequências e médias |
| Anova | (uma tela, com abas) | Análise de variância, desdobramento, comparação de médias e regressão |

**Regra principal:** toda tela tem o botão **Update View**. Nenhuma mudança (arquivo, opção, coluna) tem efeito até você clicar nele.

## Formato dos dados

Os dados entram como arquivo CSV, uma linha por parcela e uma coluna por fator, bloco e variável resposta. O caderno de campo gerado na tela Experimental Design já tem esse formato.

```csv
bloco,irrigacao,cultivar,resp
1,I1,V1,49.30
1,I1,V2,48.89
1,I1,V3,47.10
```

Ao carregar o arquivo, informe o **separador de colunas** e o **separador decimal**. O padrão do aplicativo é ponto e vírgula e vírgula decimal, como no Excel em português. Os dois não podem ser iguais.

Os arquivos de exemplo ficam na pasta do pacote; para ver onde, rode `system.file("extdata", package = "AgriR")`. As telas deste guia usam `crd.csv`, `split.csv` e `dose.csv`, separados por vírgula e com ponto decimal.

## Simulações para aula

O menu **Simulation** gera amostras aleatórias e mostra, em gráfico, o efeito do tamanho da amostra e da variabilidade. Não precisa de arquivo.

A tela inicial (**About**) mostra duas populações com médias diferentes e o resultado do teste.

![Tela inicial](img/01_welcome.png)

*Figura 1. Tela inicial do aplicativo.*

Em **Confidence Interval**, escolha média, desvio-padrão e tamanho da amostra de duas populações (A e B), a distribuição (normal ou t) e o nível de significância. Cada gráfico mostra o histograma da amostra e o intervalo de confiança da média. Compare A e B: com amostra maior, o intervalo fica mais estreito.

![Intervalo de confiança](img/02_confidence_interval.png)

*Figura 2. Intervalos de confiança: amostra de 10 (A) e de 30 (B), com o mesmo desvio-padrão.*

Em **Mean test**, as mesmas opções valem para duas amostras. O gráfico mostra as duas distribuições, a diferença mínima significativa (LSD) e se a diferença entre as médias é significativa.

![Teste de médias](img/03_mean_test.png)

*Figura 3. Teste de médias: diferença de 10 unidades, não significativa com 10 observações por amostra.*

## Delineamento experimental: croqui e caderno de campo

A tela **Experimental Design** sorteia o experimento antes de ir ao campo.

1. Ajuste o número de níveis de cada fator e o número de repetições ou blocos.
2. Escolha o delineamento: inteiramente casualizado (CRD) ou blocos casualizados (RBD).
3. Escolha o número de fatores (um, dois ou três) e se o esquema é em parcelas subdivididas (dois fatores) ou subsubdivididas (três fatores).
4. Clique em **Update View**.

O croqui mostra a posição de cada tratamento no campo. Cada clique em Update View faz um novo sorteio.

![Croqui](img/04_design_splitplot.png)

*Figura 4. Croqui de parcelas subdivididas em blocos casualizados: 4 níveis do fator 1 nas parcelas, 2 do fator 2 nas subparcelas, 3 blocos.*

Abaixo do croqui fica o **caderno de campo**: uma linha por unidade experimental, com bloco, parcela, subparcela e tratamento. Copie a tabela para uma planilha, acrescente a coluna da variável medida e salve como CSV para a análise.

![Caderno de campo](img/05_field_book.png)

*Figura 5. Caderno de campo do sorteio da Figura 4.*

## Estatística descritiva

No menu **Basic Statistics → Descriptive**:

1. Carregue o CSV em **Choose CSV File** e marque os separadores.
2. Clique em **Update View** para o aplicativo ler as colunas.
3. Escolha a variável em **Variable**. Para resumir por tratamento, marque **By Groups: yes** e escolha a coluna em **Groups**.
4. Clique em **Update View** e abra a aba **Statistics**.

A tabela traz número de observações, média, mediana, desvio-padrão, erro-padrão, coeficiente de variação e intervalo de confiança de 95% de cada grupo, com o box plot abaixo. A aba **Show Data** mostra o arquivo lido, para conferir se os separadores estão certos.

![Estatística descritiva](img/06_descriptive.png)

*Figura 6. Estatística descritiva por tratamento (arquivo crd.csv).*

## ANOVA passo a passo

O exemplo usa `split.csv`: parcelas subdivididas em quatro blocos casualizados, com três níveis de irrigação nas parcelas e quatro cultivares nas subparcelas.

### 1. Carregar e configurar

1. Carregue o arquivo, marque os separadores e clique em **Update View**.
2. Escolha o delineamento (**CRD** ou **RBD**), o número de fatores e, se for o caso, **Split-plot: Yes**. Com dois fatores e Split-plot, o Factor 1 vai nas parcelas e o Factor 2 nas subparcelas.
3. Indique as colunas: **Factor 1**, **Factor 2** (e **Factor 3**, com três fatores), **Variable** (resposta) e **Block / Repetition**. Campos de fatores não usados podem ficar como estão.
4. Desmarque **Qualitative Factor** quando o fator for quantitativo (doses, idades): ele será analisado por regressão.
5. Escolha o teste de comparação de médias em **Mcomp** (Tukey, LSD, Duncan, SNK, Scheffé ou Scott-Knott), o tipo de gráfico e a direção do desdobramento, usada se a interação for significativa.
6. Clique em **Update View**.

![Configuração da ANOVA](img/07_anova_input.png)

*Figura 7. Painel de configuração da ANOVA para parcelas subdivididas em blocos.*

### 2. Conferir a normalidade

A aba **Normality** traz o teste de Shapiro-Wilk em cada nível dos fatores. A aba **Box Plot** mostra a dispersão dos dados, útil para ver valores discrepantes antes de interpretar a ANOVA.

![Normalidade](img/08_normality.png)

*Figura 8. Teste de Shapiro-Wilk por nível de irrigação e de cultivar.*

### 3. Ler a tabela da ANOVA

A aba **ANOVA Table** mostra, em sequência: a legenda dos fatores; a tabela da ANOVA com o erro a (parcelas) e o erro b (subparcelas); os coeficientes de variação de cada estrato; o teste de normalidade dos resíduos; a decisão sobre a interação; e a comparação de médias.

No exemplo, a interação irrigação × cultivar não foi significativa (p = 0,213). Por isso o aplicativo analisou os efeitos principais: as irrigações I3 e I2 não diferiram entre si e superaram I1, e as quatro cultivares diferiram entre si pelo teste de Tukey. Se a interação fosse significativa, a tabela traria o desdobramento, com o erro adequado a cada comparação.

![Tabela da ANOVA](img/09_anova_table.png)

*Figura 9. Saída da ANOVA: tabela, coeficientes de variação, normalidade e teste de Tukey.*

### 4. Gráfico

A aba **Graph Output** desenha as médias com as letras do teste escolhido: um gráfico por fator quando não há interação, ou um por nível do outro fator quando há desdobramento. Para salvar, clique com o botão direito no gráfico e escolha salvar imagem.

![Gráfico de médias](img/10_graph.png)

*Figura 10. Médias de irrigação e de cultivares com as letras do teste de Tukey.*

## ANOVA com fator quantitativo: regressão

Quando o fator é uma dose, uma idade ou outra quantidade, compare as médias por regressão, não por teste de médias. Basta desmarcar **Qualitative Factor** sob o fator e clicar em **Update View**.

O exemplo usa `dose.csv`: cinco doses (0 a 200) em delineamento inteiramente casualizado com quatro repetições (CRD, um fator, Split-plot: No).

A aba **ANOVA Table** traz a ANOVA e, em seguida, os modelos linear, quadrático e cúbico, cada um com equação, R² e o teste de cada termo e da falta de ajuste. No fim, a linha **Best model** indica o modelo escolhido: o de maior grau cujo termo de maior grau é significativo. No exemplo, o linear tem falta de ajuste significativa, o quadrático é significativo (R² = 0,996) e o termo cúbico não é (p = 0,133). O modelo escolhido é o quadrático.

![Regressão](img/11_regression_table.png)

*Figura 11. Saída da regressão polinomial, com a escolha do melhor modelo.*

A aba **Graph Output** desenha as médias observadas e a curva do modelo escolhido, com a equação e o R² no topo.

![Curva de regressão](img/12_regression_graph.png)

*Figura 12. Curva do modelo quadrático: Y = 20,5114 + 0,2955X − 0,00097X².*
