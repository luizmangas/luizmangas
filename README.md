---
title: "Estimação e Modelagem da Volatilidade"
author: "Luiz Mangas^[Trabalho como analista sênior de gestão de risco na Icatu Seguros e, anteriormente, fiz carreira em fundo de pensão no setor de investimentos e na gestão de riscos. Atualmente, meu grande desafio, que se enquadra no tema de estudo desse curso, é o desenvolvimento de novas medidas para riscos quantitativos na seguradora que são: risco de subscrição, risco operacional, risco de mercado e risco de solvência. Além disso, quero desenvolver cenários de stress para os riscos mencionados acima e, por fim, a integração desses indicadores com a solvência da empresa.]"
date: "22/06/2024"
output:
  html_document: default
  pdf_document: default
subtitle: 'MBA em Finanças: Investimentos e Riscos --- FGV IDE e FGV EPGE'
editor_options: 
  markdown: 
    wrap: 72
---

```{r setup, include=FALSE, echo = FALSE}
chooseCRANmirror(graphics=FALSE, ind=1)
knitr::opts_chunk$set(echo = FALSE)
```

```{r opcionais, include=FALSE, echo = FALSE}
## Defição dos opcionais
#Alguns comandos são opcionais. Podemos escolhê-los usando usando o comando. Não precisa mexer também.
options(digits = 2, OutDec = ",")
```

```{r pacotes, include=FALSE}
## Instalação de pacotes
#Os comandos abaixo verificam se os pacotes escolhidos já estão instalados. Se não estão #instalados, a instalação é feita. Em ambos os casos os pacotes são abertos para serem #usados durante a sessão corrente.

#Pacote para pegar dados financeiros na Web
#Rafael falou que está tudo bem
#if(!require(BatchGetSymbols)) {install.packages("BatchGetSymbols")}
#require(BatchGetSymbols)

if(!require(quantmod)) {install.packages("quantmod")}
require(quantmod)

#Pacote para trabalhar com séries temporais
if(!require(xts)) {install.packages("xts")}
require(xts)

#Pacote para trabalhar com séries temporais
if(!require(dygraphs)) {install.packages("dygraphs")}
require(dygraphs)

#Pacote para fazer análise de raiz unitária e cointegração
if(!require(urca)) {install.packages("urca")}
require(urca)

#Pacote para trabalhar com a média móvel
if(!require(pracma)) {install.packages("pracma")} #PACOTE COM A MÉDIA MÓVEL
require(pracma)

#Pacote para trabalhar com raiz unitária e modelos garch
#if(!require(rugarch)) {install.packages("rugarch")}
#require(rugarch)

### Estima Modelos GARCH
if(!require(fGarch)) {install.packages("fGarch")}
require(fGarch)

#Pacote conjunto de técnicas para análise de séries temporais multivairadas
#if(!require(MTS)) {install.packages("MTS")}
# require(MTS)

## Pacote para cálculo de estatísticas descritivas
if(!require(fBasics)) {install.packages("fBasics")}
require(fBasics)

### Deflaciona séries financeiras
if(!require(deflateBR)) {install.packages("deflateBR")}
require(deflateBR)

### Pacote para trabalhar com gráficos dinâmicos de séries temporais
if(!require(plotly)) {install.packages("plotly")}
require(plotly)
```

# **Introdução**

[O objetivo deste trabalho é analisar a volatilidade de ativos financeiros e definir o melhor método para mensurar e estimar sua volatilidade.]{style="color:black;"}

## **Motivação Para a Escolha Da Empresa**

<span style="color:black;"> O Bradesco é um banco tradicional brasileiro, talvez o mais ameaçado dos bancões com os novos entrantes no mercado (Fintechs), que vem passando por um processo de perda de lucratividade e margem. Atualmente, passa por um processo de turn around com escolha de novo CEO e modernização do banco trazendo maior lucratividade nas linhas de negócio e menor inadimplência nos canais  de empréstimo. Dessa forma, a ação do banco passou por um período de forte volatilidade ultimamente, sofrendo mais que todos os bancos, portanto, considero que deva ser interessante escolher a empresa para o estudo, mensuração e estimação da volatilidade.

## **Implementação**

<span style="color:black;"> Nesta subseção são escolhidos o período de análise e a ação a ser analisada. Depois disso, baixamos os dados referentes às séries históricas de preços transformando-as em dados do tipo série de tempo, além de tratá-las omitindo os dados (NA) faltantes.

```{r anos, echo = FALSE}
#Neste notebook serão analisadas séries temporais de retornos de ativos financeiros. Um dos #parâmetros que usaremos aqui é o número (aproximado) de anos a serem analisados.A escolha para o período de análise foi de 5 anos para a empresa TAESA.

anos <-  5  #####
first.date <- Sys.Date() - 365*anos
last.date <- Sys.Date()
```

```{r ativo, echo = FALSE}
#Neste chunck você deverá escolher o ativo que você quer analisar. Neste exemplo estamos usando a BBDC4.SA. 
ATIVO_input <-'BBDC4.SA'
```

```{r coletan , results  = 'hide'}
# 4 - FAZER DOWNLOAD DOS DADOS DE COTACAO DE FECHAMENTO
  #Baixa o ativo
#  ativo_ticker.out <- BatchGetSymbols(tickers = ATIVO_input,first.date = #first.date,last.date = last.date,cache.folder = #file.path(tempdir(),'BGS_Cache'),do.complete.data = TRUE)

ativo_ticker.out <- getSymbols(ATIVO_input, src = "yahoo", from = first.date, to = last.date, auto.assign = FALSE)
```

```{r dadosstr, echo = FALSE}
str(ativo_ticker.out)
```

```{r dadosnames, echo = FALSE}
names(ativo_ticker.out)
```

```{r dadoshead, echo = FALSE}
head(ativo_ticker.out)
```

<span style="color:black;"> As séries que mais nos interessam estão em ativo_ticker.out. Os preços de fechamento ajustados podem ser
visualizados abaixo (`r 9*3`):

```{r timeseries, echo = FALSE}
ATIVO <- na.omit(xts(ativo_ticker.out[,6],order.by= index(ativo_ticker.out)))
```

```{r dadoshead2, echo = FALSE}
head(ATIVO)
```

# **Introdução à Análise dos dados**

<span style="color:black;"> A forma como este trabalho está estruturado daqui em diante é: primeiramente analisaremos as principais
características comuns de séries financeiras; e num segundo momento o objetivo será a estimação de volatilidade dos retornos.

<span style="color:black;"> Apresentaremos, testaremos e compararemos modelos para estimação da volatilidade das séries de retornos,
calculando o VAR (value at risk), medida de risco muito conhecida e utilizada na indústria, ao longo do desenvolvimento dos modelos.

## **Fatos Estilizados de Séries Financeiras**

<span style="color:black;"> Nas próximas seções observaremos alguns fatos estilizados de séries financeiras ao analisarmos as séries históricas de preços e retornos da ação BBDC4.

<span style="color:black;"> Fatos estilizados em séries financeiras, são, dito de forma simples, propriedades estatísticas que parecem ser comuns aos dados de séries de retornos (e preços) empíricos de aparentemente quaisquer ativos financeiros (para diversos períodos de tempo e em diferentes mercados).

<span style="color:black;"> Segundo as teorias de finanças e de econometria financeira, onde supoe-se a E.M.H. (hipótese de eficiência
dos mercados) sendo válida, não conseguimos fazer boas previsões para os preços (ou mesmo para os retornos) dos ativos financeiros, uma vez que os preços já refletem toda a informação relevante disponível. Dessa forma, torna-se impossível prever movimentos nos preços de forma a superar o mercado consistentemente, visto que os preços de mercado reagiriam apenas à nova informação, que é desconhecida ex-ante.

# **Análise dos preços**

<span style="color:black;"> O primeiro exercício que pode ser realizado é a construção dos gráficos da série temporal dos preços do ativo selecionado. Abaixo é feito o gráfico mais simples que pode ser feito usando o R.

<span style="color:black;"> O gráfico abaixo mostra o preço de fechamento das ações da BBDC4 S.A dentro de um período de 5 anos (Junho 2019 - 2024). Nesse gráfico podemos analisar as oscilações do preço no período.

```{r grafico, echo = FALSE}
  plot(ATIVO, type = "l")
  title(ATIVO_input, line = 2)
  title("Preco de fechamento do dia", line = 1)
```

<span style="color:black;"> Com o (dygraph) conseguimos obter gráficos mais elaborados.

<span style="color:black;"> Esse gráfico nos permite verificar a variação de preços dentro de 5 anos, bem como entre intervalos menores dentro deste período.

```{r graficody}
    grafico <-cbind(ATIVO)
      dygraph(grafico, ylab="Retorno Logaritmo X Estimativa de volatilidade",main=ATIVO_input) %>%
        dySeries(label = "ATIVO") %>%
        dyOptions(colors = c("green")) %>%
        dyAxis("y", label = "Preço de fechamento do ativo selecionado", #valueRange = c(5, 70)
               ) %>%
        dyRangeSelector()  
```

```{r grafico2}
  plot(log(ATIVO))
  title(ATIVO_input, line = +1)
  title("Preco de fechamento do dia", line = +2)
```

```{r grafico2dy}
    grafico2 <-cbind(log(ATIVO))
      dygraph(grafico2, ylab="Retorno Logaritmo X Estimativa de volatilidade",main=ATIVO_input) %>%
        dySeries(label = "ATIVO") %>%
        dyOptions(colors = c("green")) %>%
        dyAxis("y", label = " Log do Preço de fechamento", #valueRange = c(2, 5)
               ) %>%
        dyRangeSelector()  
```

<span style="color:black;"> Há alguns fatos estilizados sobre séries temporais de ativos de financeiros que podem ser apontados nos gráficos acima.

<span style="color:black;"> A série de preços apresenta tendência, sem reversão à média, com características de ser um passeio aleatório, não apresentando trajetória paramétrica. Este comportamento se mantém quando é analisado o gráfico do logaritmo dos preços.

<span style="color:black;"> Séries dessa natureza, não estacionárias, quando modeladas através de ferramental estatístico, apresentam grandes erros de previsão nas projeções devido às suas medidas de média e variância mudarem com o tempo (e também devido à sua autocorrelação depender do instante de tempo em que a série se encontra e não apenas do período de tempo entre as duas observações), tornando-se pouco representativas. Ou seja, o comportamento t-1 da série tem total influência sobre sua trajetória futura implicando que podemos inferir que a melhor previsão  para o retorno futuro de uma ação é o preço do dia anterior.

<span style="color:black;"> Sendo assim, não conseguimos utilizar os dados de preços passados para fazer boas previsões para os preços futuros, em conformidade com a EMH. A melhor previsão que temos é o preço do dia exatamente anterior, como podemos ver pelo gráfico abaixo onde a variável do preço defasada em 1 período é praticamente igual ao preço corrente. Isso será analisado mais profundamente posteriormente nos gráficos de autocorrelação e autocorrelação parcial da série de preços da ação BBDC4.

```{r}
plot(as.vector(lag(ATIVO, 1)), as.vector(ATIVO), type = "p")
abline(coef = c(0,1))
```

# **Análise dos retornos**

<span style="color:black;"> Muito embora as séries em nível de preços sejam não estacionárias, quando tomamos as diferenças e trabalhamos com os retornos (ou logretornos) dos ativos, a série se torna estacionária, com média zero.

## **Retorno percentual**

```{r retornos}
#Há duas formas de obtermos os retornos percentuais. Podemos obtê-los usando o comando head(100*(ATIVO - lag(ATIVO, 1))/lag(ATIVO, 1)) ou usando o comando diff.

rATIVO = na.omit(100* diff(ATIVO, lag = 1, differences = 1, arithmetic = TRUE, log = FALSE, na.pad = TRUE)/lag(ATIVO, 1))
head(rATIVO)
```

<span style="color:black;"> O gráfico abaixo permite observar outro fato estilizado.

<span style="color:black;"> Há formação de clusters de volatilidade, ou seja, períodos de alta volatilidade seguem essa mesma tendência e vice-versa. Nos gráficos abaixo, conseguimos verificar períodos em que ocorreu maior volatilidade nos preços.

```{r retornosgrafico}
  plot(rATIVO)
  title(ATIVO_input, line = -1)
  title("Retorno Percentual", line = -2)
```

<span style="color:black;"> Analisando o Bradesco, pode-se destacar alguns períodos onde ocorreram mais volatilidade dentro desses 5 anos. Ao longo do ano de 2020, epoca da pandemia, a ação sofreu muito, como todo o mercado acionário. Ademais, o banco vem sofrendo com resultados aquém do esperado associado a nova competição que os bancos tradicionais tem de fintechs aliado a desempenho abaixo do espero pelo mercado e com perspectivas negativas nas linhas de negócio. O Bradesco não conseguiu se modernizar na velocidade que o mercado esperava e isso vem impactando  fortemente o preço da ação com altos períodos de volatilidade em 2022 e 2023. Os números do quarto trimeste refletem isso: o lucro veio abaixo do esperado do mercado (R$ 2,878 bilhões vs R$ 4,647 bilhões de expectativa), provisão mais altas do que o esperado no atacado ofuscando a melhora na inadimplência de pessoa física - algo que vem impactando o Banco nos últimos dois anos -, por fim, apresentou despesas operacionais elevadas. Destaco, também, que a rentabilidade do banco é a menor entre os grandes. Por fim, o banco provisionou um elevado valor para a sua reestruturação, ao redor de R$ 570 milhões focado no aumento da eficiência.

## **Log retorno**

<span style="color:black;"> Para trabalhar com séries financeiras, os log retornos são muito próximos aos retornos percentuais mantendo todas as características da série de retornos, e apresentam propriedades que facilitam o estudo e análise dos retornos para diferentes períodos. A facilidade se traduz no fato de que podemos transitar entre retorno diário, mensal e anual sem 
ter que revisitar a série histórica, ou seja, calculando apenas uma vez eu possuo todos os períodos de análise.

```{r logretornos}
  rlogATIVO = na.omit(100*(log(ATIVO) - log(lag(ATIVO, 1))))
```

<span style="color:black;"> Os clusters de volatilidade também são observados com os log retornos.

```{r graficologretornos}
  plot(rlogATIVO)
  title(ATIVO_input, line = -1)
  title("Retorno Logaritmo", line = -2)
```

### **Estatísticas resumo**

<span style="color:black;"> Além dos gráficos, as estatísticas descritivas ajudam a compreender outros fatos estilizados de séries de retornos
financeiros.

<span style="color:black;"> A tabela abaixo apresenta estatísticas descritivas da série de interesse.

| Medida        | Estimativa                                 |
|---------------|--------------------------------------------|
| Percentil 1%  | `r quantile(rlogATIVO, 0.01)`              |
| Percentil 5%  | `r quantile(rlogATIVO, 0.05)`              |
| Percentil 10% | `r quantile(rlogATIVO, 0.10)`              |
| Média         | `r mean(rlogATIVO)`                        |
| Mediana       | `r median(rlogATIVO)`                      |
| Percentil 90% | `r quantile(rlogATIVO, 0.90)`              |
| Percentil 95% | `r quantile(rlogATIVO, 0.95)`              |
| Percentil 99% | `r quantile(rlogATIVO, 0.99)`              |
| Desvio-padrão | `r sd(rlogATIVO)`                          |
| Variância     | `r var(rlogATIVO)`                         |
| Assimetria    | `r skewness(rlogATIVO)`                    |
| Curtose       | `r kurtosis(rlogATIVO, method = "excess")` |

<span style="color:black;"> Com base nas estatísticas acima podemos observar mais alguns fatos estilizados. A distribuição de retornos não é normal, apresentando excesso de curtose elevada, fato estilizado conhecido como "fat tails" (caudas grossas, ou seja, os retornos estão mais distribuidos nos extremos da distribuição) ocasionando que a distribuição dos retornos possua caudas grossas e distribuição (leptocúrtica) alongada com pico.

<span style="color:black;"> Geralmente nas séries de retornos de ativos financeiros há assimetria negativa, onde valores grandes e negativos ocorrem mais vezes do que grandes valores positivos, ou seja, complementando com o descrito acima há maior probabilidade ocorrer retornos negativos que podemos considerar, estatisticamente, como outliers. No caso do Bradesco, parece não haver assimetria relevante, ela é negativa e pequena, igual a 0,83. Porém, seu excesso de curtose é 11,42 indicando curtose elevada, sendo assim, muitos dados estão nas caudas da distribuição dos dados e com maior probabilidade de serem encontrados no lado esquerdo da distribuição.

<span style="color:black;"> Além disso, podemos identificar na tabela acima o VAR (Value At Risk), essas porcentagens nos dão uma ideia de até aonde uma perda poderá ocorrer (na média em relação a série histórica) com base nas medidas de posição dos quantis de 1%, 5% e 10% mais utilizados na indústria, que indicam que pelos dados passados, respectivamente, só 1%, 5% e 10% das vezes ocorreram valores menores que esses. Esse dado é importante para podermos identificar qual é o risco de um investimento e sabermos se o investimento na ação dessa empresa estaria de acordo com o tipo de perfil do investidor. A curiosidade é que o percentil 10% e 90% são o mesmo valor, 
o de 5% e 95% o retorno é superior no lado direito da distribuição enquanto que entre 1% e 99% o retorno é "superior" no lado esquerdo da distribuição. Isso foi evidenciado pela assimetria pequena, indicando que há perdas maiores que retornos elevados.

<span style="color:black;"> Abaixo realizamos o teste de normalidade Jarque-Bera para nos certificarmos da não normalidade da distribuição dos retornos, além do gráfico do histograma da série de retornos comparado à normal padrão.

```{r}
#### Análise opcional
jarqueberaTest(rlogATIVO[,1], title = NULL, description = NULL)
```

<span style="color:black;"> P valor \<0,05, rejeitamos a hipótese nula de que a distribuição de retornos é normal.

<span style="color:black;"> Abaixo fica ainda mais visível ao analisarmos a distribuição de retornos da BBDC4.

```{r}
#### Análise opcional
ret_hist <- hist(rlogATIVO[,1], breaks=50,col='red', main = "Distribuição dos Retornos Logaritmos de BBDC4", xlab = "Log retornos", ylab = "Frequência")
g = rlogATIVO
m<-mean(rlogATIVO)
std<-sqrt(var(rlogATIVO))
hist(g, density=5, breaks=50, prob=TRUE, 
     xlab="Log retornos", ylab = "Densidade", 
     main="Distribuição dos Retornos Logaritmos de TAEE11")
curve(dnorm(x, mean=m, sd=std), 
      col="darkblue", lwd=2, add=TRUE, yaxt="n")
lines(density(rlogATIVO,adjust=1.5), col="darkred", lwd=2)
```

```{r}
### Análise opcional
      qqnorm(rlogATIVO, main="QQ-plot dos Retornos Logaritmos de BBDC4")
      qqline(rlogATIVO, col = "steelblue")
```

<span style="color:black;"> Pelo Q-Q plot também vemos a ocorrência das caudas pesadas.

<span style="color:black;"> OBS: Em estatística, um gráfico Q-Q ("Q" significa quantil) é um gráfico de probabilidades, que é um método gráfico para comparar duas distribuições de probabilidade, traçando seus quantis uns contra os outros, sendo que, caso a distribuição analisada siga normalidade os plots dos retorno logaritimos deveriam estar alinhado em 45º. Podemos ver que os quantis extremos dados pela distribuição normal diferem bastante dos quantis da distribuição de dados dos log retornos evidenciando a ocorrência do fato estilizado de caudas pesadas da distribuição de retorno. Podemos ver que a cauda da normal vai de -3 a 3 e da BBDC4 vai de 15 a -20.

## **Quadrado do log retorno**

<span style="color:black;"> O gráfico dos quadrados dos retornos logaritmos (simplesmente retornos a partir de agora) também evidencia a existência de clusters de volatilidade. Isso quer dizer que, no gráfico, linhas que de retorno altos estão agrupadas nas de mesma tendência e vice-versa.

```{r logretronos2}
plot(rlogATIVO^2)
title(ATIVO_input, line = -1)
title("Retorno Logaritmo ao Quadrado", line = -2)
```

## **Análise de autocorrelação Serial**

### **Autocorrelação serial do preço de fechamento do ativo**

<span style="color:black;"> O gráfico da função de autocorrelação serial simples indica que, conforme o tempo vai passando, menos o retorno é explicado por observações anteriores. Ou seja, com essa medida queremos entender como as defasagens da série podem impactar o valor atual do preço do ativo.

```{r acf}
acf(ATIVO)
title(ATIVO_input, line = -1)
```

Por outro lado, o gráfico da função de autocorrelação serial parcial evidencia ainda mais essa característicca. Nesse gráfico podemos ver que apenas a última observação explica o comportamento da variável. Devemos destacar que as duas linhas horizontais representam os limites do teste de significância sendo que valores acima ou abaixo da linha são estatisticamente significantes. Concluímos, então, que apenas o retorno imediatamente anterior influência o comportamento atual da variável de análise.

```{r acf2}
  acf(ATIVO, type="partial")
  title(ATIVO_input, line = -1)
```

### **Autocorrelação serial do retorno do ativo**

Por outro lado, os gráficos de autocorrelação simples e parcial informam que a maior parte explicativa está na última observação, no entanto, informações mais antigas tem capacidade de influenciar o comportamento atual do ativo apesar de que em menor magnitude.

```{r acf3}
acf(rlogATIVO)
title(paste("ACF simples do log retorno do", ATIVO_input), line = +1)
```

Resumidamente, podemos inferir que as ACFs do retorno de BBDC4 indicam que não há dependência temporal e apenas a última observação tem significância estatística para explicar o valor atual do preço do ativo.  

```{r acf4}
  acf(rlogATIVO, type="partial")
  title(paste("ACF parcial do log retorno do", ATIVO_input), line = +1)
```

### **Autocorrelação serial do retornos ao quadrado do ativo**

Ao modelar retornos, levar em conta a volatilidade pode ser muito relevante para o processo de tomada de decisão (compra/venda).

```{r acf5}
acf(rlogATIVO^2)
title(paste("ACF simples do log retorno quadrado do", ATIVO_input), line = +1)
```

```{r acf6}
  acf(rlogATIVO^2, type="partial")
  title(paste("ACF parcial do log retorno quadrado do", ATIVO_input), line = +1)
```

<span style="color:black;"> Podemos notar pelos gráficos de ACF (e PACF) acima que para a volatilidade (desvios em relação à média dos retornos), medida acima como o quadrado dos log retornos, a correlação é significante (há mais pontos fora da área azul, que indica o intervalo de confiança de 95%, quando comparado com os gráficos para os log retornos). Além disso, notamos também que há um pequeno e lento declínio da autocorrelação, indicando haver certa persistência de aumentos de volatilidade.

<span style="color:black;"> Dessa forma, isso nos leva a crer que podemos utilizar essa estrutura de autocorrelação presente nos retornos quadrados para realizarmos a estimação da volatilidade dos retornos.

## **Testes de Raiz unitária**

<span style="color:black;"> Abaixo são realizados os testes de raiz
unitária para as séries de preço e de retornos.

```{r}
#Funcao a ser utilizada (da Library URCA)
#  - ur.df(ATIVO, type= c("none", "drift", "trend"), #lags=1, selectlags = c("Fixed", "AIC", #"BIC")
#  - Realizar três testes: com "none" (pagina 63 da apresentacao ???), "drift" (com alfa #ncluso), e "trend" (modelo com tendencia deterministica, ou seja, beta*t ???)
#  - Criterio a ser adotado
#  - Ho = hipotese nula = serie NAO eh estacionaria
#  - H1 = hipotese alternatia = serie eh estacionaria
#  - Se valor de teste (value of test-statistic) estiver na regiao critica, rejeito a #hipotese nula e aceito que serie eh estacionaria
#  - A regiao critica eh: 
#  -    a) regiao entre os critical values 1pct 5pct 10pct e +infinito, se valores de teste #forem positivos
#  -    b) regiao entre os critical values 1pct 5pct 10pct e -infinito, se valores de teste #forem negativos
```

### **Séries de preço**

```{r}
  summary(ur.df(ATIVO, type = "none",  selectlags = "BIC"))
  summary(ur.df(ATIVO, type = "drift",  selectlags = "BIC"))
  summary(ur.df(ATIVO, type = "trend", selectlags = "BIC"))
```

### **Séries de retorno**

```{r}
  summary(ur.df(rlogATIVO, type = "none", selectlags = "BIC"))
  summary(ur.df(rlogATIVO, type = "drift", selectlags = "BIC"))
  summary(ur.df(rlogATIVO, type = "trend", selectlags = "BIC"))
```

<span style="color:black;"> Como era esperado, e de acordo com o que já tínhamos notado pelos gráficos das séries, os testes acima para a série dos preços (normal, com drift, com drift e com tendência) todos não rejeitaram a hipótese nula de que há raiz unitária, indicando a não estacionariedade da série de preços.

<span style="color:black;"> Já para a série de retornos, os resultados foram o oposto, todos os testes rejeitaram a hipótese nula de raiz unitária, indicando a estacionariedade da série de retornos.

### **Conclusões acerca da análise dos dados**

<span style="color:black;"> Concluindo essa primeira parte, antes de
iniciarmos a modelagem de volatilidade, as evidências são que para os
retornos, apesar da série ser estacionária, não parece haver estrutura relevante de autocorrelação para que possamos nos basear para tentar estimar os retornos futuros, em conformidade com o que diz a EMH. Retornos passados não nos auxiliam significativamente para prever os retornos futuros, a melhor previsão que temos é o retorno do dia anterior (e talvez de dois dias atrás para o nosso caso da BBDC4).

# **Estimando a volatilidade**

<span style="color:black;"> Abaixo veremos vários métodos para estimar a volatilidade dos retornos.

## **Volatilidade histórica**

<span style="color:black;"> A volatilidade histórica é uma média simples da volatilidade (dada pelos desvios padrão) dos retornos para o período de 5 anos. Vemos que existem duas perguntas óbvias a fazer antes mesmo de calculá-la, qual o período de tempo deve ser utilizado? Não há uma resposta óbvia para quanto tempo para trás deveríamos considerar para o cálculo da volatilidade histórica média.

<span style="color:black;"> Fora isso, temos outro problema que veremos abaixo.

```{r vol}
#A volatilidade histórica é estimada por meio do desvio-padrão dos retornos dos ativos. Na operação abaixo foi feita uma operação neutra da adição apenas para que a nova variável gerada pudesse ter o formato de dados mais conveniente para plotagem. Ou seja, somar rlogATIVO*0 ao desvio padrão é uma forma  de passar para VOL_historica a estrutura de dados presente em rlogATIVO.

VOL_historica <- sd(rlogATIVO)+0*rlogATIVO
  str(rlogATIVO)
```

<span style="color:black;"> Os Gráficos abaixo evidenciam que a
volatilidade histórica, apesar se ser uma medida que pode ser calculada facilmente, não é capaz de capturar corretamente o fato estilizado de que as séries de tempo dos retornos têm clusters de volatilidade. Ela apenas indica um ponto constante na série histórica sobre a volatilidade dos retornos do ativo enquanto que queremos calcular como a volatilidade se comporta ao longo do tempo com as tendências de alta e baixa de acordo com os retornos.

```{r volgraf}
  plot(rlogATIVO, col = "darkgreen")
  title(ATIVO_input, line = -1)
  title("Retorno Logaritmo ao Quadrado", line = -2)
  #lines(1.96*VOL_historica, col = "darkred", lwd= 3)
  lines(qnorm(0.05)*VOL_historica, col = "darkred", lwd= 3)
```

```{r graficovolhist}
volhist <- qnorm(0.05)*VOL_historica
    graficovolhist <-cbind(rlogATIVO,volhist)
      dygraph(graficovolhist, ylab="Retorno Logaritmo ao Quadrado",main=ATIVO_input) %>%
        dySeries(label = "logretorno TAEE11") %>%
        dySeries(label = "vol histórica_5y") %>%
        dyOptions(colors = c("green","darkred")) %>%
        dyAxis("y", label = "Retorno Logaritmo de TAEE11", valueRange = c(-20, 30)) %>%
        dyRangeSelector()  
```

<span style="color:black;"> Sendo assim, podemos ter muitas surpresas ao utilizarmos a volatilidade histórica para nos dar uma ideia do grau de volatilidade que os mercados estão passando no momento (e também para a possível perda que podemos incorrer), não sendo então uma boa medida para esse objetivo. Ela subestima a volatilidade que o investidor estaria incorrendo em momento de ocorrências de clusters de volatilidade.

<span style="color:black;"> OBS: Um evento muito conhecido pelos
operadores do mercado financeiro foi a quebra/falência do fundo dos
gênios e ganhadores de prêmios Nobel Long Term Capital Management (em
1998) que utilizavam modelos matemáticos estatísticos para prever
retornos e volatilidades dos retornos. Eles quebraram por operarem muito alavancados e por terem subestimado a volatilidade dos preços dos ativos em que investiam. Outro evento que não teve um cálculo eficiente de volatilidade e exposição de risco foi quando a Sadia quebrou. A empresa fechou se expôs no mercado de câmbio via derivativos e não mediu corretamente sua exposição e se equivicou quanto a volatilidade no mercado levando a prejuízos enormes que resultaram na quebra da empresa.

### **Volatilidade histórica com janela de n dias**

<span style="color:black;"> A média móvel melhora a estimação ao
acompanhar os movimentos gerados pelas mudanças de volatilidade e
capturar melhor a ocorrência dos clusters de volatilidade, porém ainda gera fantasmas de volatilidade por considerar a persistência da ocorrência de volatilidade por mais tempo do que de fato ocorre (devido a dar o mesmo peso para todos os dias dentro da janela).

<span style="color:black;"> Além disso, também nos deparamos com o mesmo problema de saber quanto tempo (janela de tempo) deveríamos considerar para calcular a média móvel. As janelas de períodos mais curtos parecem acompanhar os movimentos melhor, visto que dão maior peso (porém o mesmo peso para todos os dados dentro da janela) para os dados mais recentes.

```{r volmediamovel}
rlogATIVO_square <- rlogATIVO^2
VOL_MediaMovelSimples_30 <- rlogATIVO_square*0+sqrt(movavg(rlogATIVO_square, 30, "s"))
VOL_MediaMovelSimples_100 <- rlogATIVO_square*0+sqrt(movavg(rlogATIVO_square, 100, "s"))
VOL_MediaMovelSimples_252 <- rlogATIVO_square*0+sqrt(movavg(rlogATIVO_square, 252, "s"))
```

```{r volmediamovelgraf}
plot(rlogATIVO, col = "gray", ylim = c(-20, 30))
title(ATIVO_input, line = -1)
title("Retorno Logaritmo ao Quadrado", line = -2)
# -1.96 representa o zezinho da normal
lines(qnorm(0.05)*VOL_MediaMovelSimples_30, col = "darkgreen", lwd= 2)
lines(qnorm(0.05)*VOL_MediaMovelSimples_100, col = "blue", lwd= 2)
lines(qnorm(0.05)*VOL_MediaMovelSimples_252, col = "orange", lwd= 2)
lines(qnorm(0.05)*VOL_historica, col = "darkred", lwd= 3)
```

<span style="color:black;"> Nos gráficos acima são plotadas as médias
móveis da volatilidade, dada a janela (de 30 - verde, 100 - azul e 252 dias - laranja). Podemos notar as características discutidas
anteriormente. Quanto menor a janela, mais sensível o comportamento da volatilidade.

<span style="color:black;"> E de fato, apesar de representar melhor a
volatilidade em relação à volatilidade histórica, essa abordagem tem
problemas, pois o tamanho das janelas é totalmente arbitrário, além de que o peso das volatilidades dentro da janela tem igual peso, podendo gerar outra característica, conhecida como “fantasma da volatilidade”, onde choques de volatilidade afetam a média móvel durante todo o período em que ela faz parte da média persintindo ao longo do tempo enquanto que os movimentos de mercado são mais voláteis, ou seja, não captando movimentos de mercado. De forma resumida, por dar o mesmo peso as volatilidades dentro da janela analisada, isso cria uma persistência nesse método de cálculo fazendo com que as mudanças de mercado demorem a ser capturadas. 

<span style="color:black;"> OBS: Podemos ver pelos gráficos acima que a média móvel num primeiro momento subestima a volatilidade quando existem choques de volatilidade, levando mais tempo para reagir a essa tendência, porém superestima quando o cenário de mercado é suavizado. Ou seja, conseguem prever melhor o comportamento da volatilidade, no entanto, não consegue prever exatamente a tendências e as mudanças de mercado.

<span style="color:black;"> Como uma melhoria da abordagem de médias
móveis, foi estabelecida a média móvel exponencialmente ponderada
(EWMA).

## **EWMA**

O EWMA (média móvel ponderada exponencialmente) melhora a estimação dada pela MA (média móvel) simples ao dar pesos maiores para os dados mais recentes (menores de acordo com a distância no tempo ao dia de hoje), resolvendo o problema da ocorrência dos fantasmas de volatilidade.

OBS: Cada retorno quadrado passado é ponderado por um fator lambda (entre 0 e 1) elevado ao expoente igual ao (número de lags em relação ao dado de retorno quadrado atual -1) dividido por (soma de todos os coeficientes de ponderação) com exceção ao dado imediatamente anterior que é ponderado pelo valor 1/ (soma de todos os coeficientes de ponderação).

Os problemas desta implementação são que o valor que usamos para a ponderação também é arbitrário, e mesmo que possamos calcular o que melhor se ajusta aos dados, esta abordagem não nos permite realizar cálculos estatísticos, visto que não faz ponderações em relação a distribuição teórica dos dados a fim de realizar inferências sobre a amostra. A inovação desse método de cálculo é que ele introduz o decaimento exponencial e consegue trazer mais importância para os dados recentes - fato estatístico evidenciado anteriormente -, no entanto, como falado é apenas um método de cálculo, ou seja, não traz definições sobre a distribuição dos dados e não é claro se a volatilidade é a variação no tempo ou constante com variabilidade amostral.

```{r ewma, eval= TRUE}
source("ewma.R")
#VOL_EWMA_10 <- rlogATIVO_square*0+sqrt(EWMAvol(rlogATIVO, lambda = 0.1)[1]$Sigma.t) 
#VOL_EWMA_94 <- rlogATIVO_square*0+sqrt(ewma(rlogATIVO, lambda = 0.94)[1]$Sigma.t)
VOL_EWMA_94 <- rlogATIVO_square*0+sqrt(ewma(rlogATIVO, lambda = 0.94))
#VOL_EWMA_96 <- rlogATIVO_square*0+sqrt(EWMAvol(rlogATIVO)[1]$Sigma.t)
VOL_EWMA_96 <- rlogATIVO_square*0+sqrt(ewma(rlogATIVO))
VOL_EWMA_98 <- rlogATIVO_square*0+sqrt(ewma(rlogATIVO, lambda = 0.98))
#VOL_EWMA_98 <- rlogATIVO_square*0+sqrt(ewma(rlogATIVO, lambda = 0.98)[1]$Sigma.t)
      ### acima novamente aquele truque de usar pela série original multiplicada por zero para carregar o formato
```

```{r, echo = FALSE, warning = FALSE}
var1 = qnorm(0.05)*VOL_EWMA_94
dados = merge(rlogATIVO, var1)
dados = data.frame(dia=index(dados), valor=dados[,,drop=T])
names(dados) = c("dia", "retorno", "var")
fig  = plot_ly(
  data = dados,
  x = ~dia,
  y =  ~retorno,
  type = 'scatter', mode = 'lines', name = 'Retorno',
  xaxis = list(title = "Retorno"),
  yaxis = list(title = "Tempo"))
fig = fig %>% add_trace(y = ~var, name = 'V@R EWMA94', mode = 'lines')
fig
```

A implementação do EWMA no lugar da média móvel simples retira o efeito fantasma da série (visto que considera todos os dados ponderados de acordo com a proximidade da data atual), dá mais peso para variações de curto prazo.

Dentre os parâmetros desta modelagem, que inclui o lambda como um fator que representa a persistência da série, e o complemento (1-lambda) como o fator que representa a sensibilidade ao choque, estudos apontam que este valor gira em torno de 0.96 (Tsay,2002) como fator ideal. Ademais, o departamento de risco do banco J.P Morgan Chase conhecido como RiskMetrics estimou o lambda ideal para séries de retornos de ativos financeiros como 0,94) e esse é o que usamos no gráfico acima. Este valor pode ser calculado também, implementando o cálculo de lambda com o objetivo de atender, por exemplo, o mínimo erro médio quadrático (minimum SQE).

As críticas em relação a esse modelo é que ele não tem fundamento
estatístico, e portanto, não pode contar com a utilização de ferramental estatístico para testar intervalos de confiança, por exemplo.

A melhoria em relação a esta abordagem foi a generalização do modelo ARCH para variância, onde a volatilidade do instante t-1 guarda uma relação com a volatilidade no instante t, por um modelo autorregressivo.

Abaixo podemos ver o gráfico (VaR de 5%) que compara as diversas abordagens vistas até agora.

### **Comparação entre as estimativas de volatilidade**

```{r, echo = FALSE, warning = FALSE}
var1 = qnorm(0.05)*VOL_EWMA_94
var2 = qnorm(0.05)*VOL_historica
var3 = qnorm(0.05)*VOL_MediaMovelSimples_30
dados = merge(rlogATIVO, var1, var2, var3)
dados = data.frame(dia=index(dados), valor=dados[,,drop=T])
names(dados) = c("dia", "retorno", "var1", "var2", "var3")
fig  = plot_ly(
  data = dados,
  x = ~dia,
  y =  ~retorno,
  type = 'scatter', mode = 'lines', name = 'Retorno',
  xaxis = list(title = "Retorno"),
  yaxis = list(title = "Tempo"))
fig = fig %>% add_trace(y = ~var1, name = 'V@R EWMA96', mode = 'lines')
fig = fig %>% add_trace(y = ~var2, name = 'V@R Histórica', mode = 'lines')
fig = fig %>% add_trace(y = ~var3, name = 'V@R MA30', mode = 'lines')
fig
```

## **Modelagem GARCH**

O modelo garch é utilizado para capturar a heterocedasticidade da série de retornos, assume-se que a variância de longo prazo (não condicional aos dados passados) é constante, porém a variância condicional aos dados passados não apresenta estrutura de autocorrelação. O modelo garch utiliza essa estrutura de autocorrelação da volatilidade para modelá-la.

Um dos principais problemas do modelo EWMA desenvolvido na seção
anterior é a existência do parâmetro lâmbda determinado de forma
exógena. Assim, com o objetivo de fornecer melhores estimativas e
previsões para a volatilidade, Engle (1982) propôs o modelo ARCH
(Autoregressive Conditional Hetercedasticity) que deu origem a uma nova classe de modelos – os modelos de heterocedasticidade condicional, ou seja, de variância não constante ao longo do tempo e condicional ao passado.

Engle (1982) se preocupou em modelar os chamados clusters de
volatilidade, ou seja, a tendência dos períodos de alta volatilidade
serem acompanhados por períodos de alta volatilidade e vice-versa. Para isto, ele incorporou no seu modelo o fato da variância condicional poder mudar ao longo do tempo. Além disto, neste modelo há flexibilidade quanto à função de distribuição de probabilidade do termo de erro.

Tsay (2005) destacou que devido à alta persistência da volatilidade, o valor da ordem no modelo ARCH costuma ser elevado. Isto torna o modelo pouco parcimonioso já que a descrição da volatilidade condicional requer a estimação de um grande número de parâmetros.

Bollerslev (1986) expandiu o modelo proposto por Engle e desenvolveu o modelo GARCH (Generalized Autoregressive Conditional Hetercedasticity). Neste, são incluídas variâncias passadas no estimador da variância a fim de representar a forte dependência temporal desta variável. Daí originou-se o modelo GARCH (p, q), onde p e q representam a ordem de dependência da variância condicional e dos choques passados.

Para motivar o uso do modelo garch, podemos ver novamente nos gráficos abaixo que existe estrutura relevante de autocorrelação para a volatilidade dos retornos.

### **Análise das autocorrelações dos quadrados dos retornos**

```{r acfq1}
acf(rlogATIVO^2)
title(ATIVO_input, line = -1)
```

```{r acfq2}
acf(rlogATIVO^2, type="partial")
title(ATIVO_input, line = -1)
```

Abaixo iremos testar diversos modelos tentando levar em conta fatos
estilizados conhecidos de séries financeiras e iremos compará-los com
base no critério de informação Bayesiano (BIC).

OBS: Critérios de informação são funções que penalizam a complexidade na parametrização dos modelos. São fundamentados na teoria da informação.
Quando um modelo estatístico é usado para representar um determinado
processo, a representação nunca será exata, ou seja, o modelo nunca será perfeito e certamente algumas informações serão perdidas. O AIC(Akaike Infomation Criterion) e BIC(Bayesian Information Criterion) estimam a quantidade relativa de informações perdidas por um determinado modelo: quanto menos informações um modelo perde, maior a qualidade desse modelo e menor a pontuação AIC e BIC. Quanto menor o valor da medida do critério de informação, melhor é o modelo.

Além disso, a base lógica do AIC e o BIC se encaixam no princípio da
Navalha de Occam. Segundo este princípio, dadas duas hipóteses (modelos estatísticos) de mesmo poder explicativo para determinado fenômeno, a hipótese mais simples têm maior chance de estar correta. O AIC e BIC levam em conta e penalizam a complexidade dos modelos e tendem a favorecer a escolha de modelos mais simples.

### **Modelo mais simples**

Garch(1,1) com distribuição normal.

OBS: Garch(1,1)

$$\sigma_{t}^2 = \omega + \alpha_1\epsilon_{t-1}^2 + \beta_1\sigma_{t-1}^2 $$
O parâmetro $\alpha_1$ representa a sensibilidade ao choque, e o
parâmetro ($\alpha_1$ + $\beta_1$) a persistência da volatilidade
passada.

OBS: A soma de $\alpha_1$ + $\beta_1$ deve ser menor que 1. Se a soma é maior que 1, então as volatilidades preditas se tornam explosivas — o que é difícil de acreditar que ocorra para as séries de retorno (como visto nos gráficos). Se a soma é igual a 1, temos um modelo de
decaimento exponencial (como o EWMA apresentado anteriormente). É
possível expressar a persistência como uma meia-vida, dada por
log(0.5)/log(alpha1 + beta1).

```{r}
gfit <- garchFit(data=rlogATIVO)
```

#### **Método de estimação**

```{r}
gfit@method
```

#### **Informações sobre o ajuste**

```{r}
gfit@fit 
```

### **Modelo mais simples com distribuição t**

<span style="color:red;"> Garch(1,1) com distribuição t-student para
levar em conta as caudas pesadas da distribuição dos retornos.

```{r}
gfit.std <- garchFit(data=rlogATIVO, cond.dist="std")
```

### **Modelo mais simples com distribuição t assimétrica**

<span style="color:black;"> Garch(1,1)t-Student Assimétrica

```{r}
gfit.sstd <- garchFit(data=rlogATIVO, cond.dist="sstd")
```

#### **Coeficientes ajustados**

```{r}
coef(gfit.std)
```

#### **Sumário dos modelos**

```{r}
summary(gfit)
```

```{r}
summary(gfit.std)
```

```{r}
summary(gfit.sstd)
```

### **Modelo mais simples com distribuição t assimétrica e alavancagem**

<span style="color:black;"> Aparch(1,1) t-Student

<span style="color:black;"> O efeito alavancagem em séries financeiras pode ser definido da seguinte forma: choques positivos ou negativos em um momento t na série podem gerar, posteriormente, intensa volatilidade, com ganhos ou perdas consideráveis. Entretanto, os choques negativos tendem a provocar maior volatilidade na série vis-à-vis aos positivos. Esse fenômeno conhecido na literatura como efeito alavancagem pode ser explicado pela característica de aversão ao risco que é, em maior ou menor grau, inerente aos agentes econômicos de modo geral.

```{r}
gfit.aparch.std <- garchFit(data=rlogATIVO, formula = ~aparch(1,1), cond.dist="sstd")
coef(gfit.aparch.std)
summary(gfit.aparch.std)
```

<span style="color:black;"> O valor positivo de 0,589369 obtido para o coeficiente gamma1 significa que choques negativos passados têm um
impacto mais forte na volatilidade condicional corrente do que choques positivos passados.

### **Modelo contemplando um GARCH(3,3)**

```{r}
gfit33 <- garchFit(data=rlogATIVO, formula = ~garch(3,3))
```

```{r}
summary(gfit33)
```

### **Modelo contemplando uma ARMA(2,2) + GARCH(2,2)**

```{r}
gfit22.22 <- garchFit(data=rlogATIVO, formula = ~arma(2,2)+garch(2,2))
```

```{r}
summary(gfit22.22)
```

### **Modelo contemplando uma ARMA(1,1) + GARCH(3,3)**

```{r}
gfit11.22 <- garchFit(data=rlogATIVO, formula = ~arma(1,1)+garch(3,3))
```

```{r}
summary(gfit11.22)
```

Foi realizado um estudo ( do Prof° Joao Victor Issler,1999) sobre qual seria a ordem do modelo GARCH que melhor se aplicava aos ativos da bolsa brasileira, para diversos períodos, onde concluiu-se que a parametrização GARCH(1,1) foi o modelo mais adequado para cobrir a maioria dos casos.

Para a nossa série da BBDC4 no período dos últimos 5 anos, analisando o melhor ajuste aos dados, todos os modelos mais simples (garch(1,1) normal, t de student e t com assimetria) e o modelo aparch(1,1)t-Student apresentaram todos coeficientes significantes.

Além disso, a análise dos resíduos de todos os modelos citados acima confirmaram a não normalidade dos resíduos (testes de Jarque-Bera e Shapiro-Wilk), e os testes de Ljung-Box (com 10, 15 e 20 defasagens) e LM ARCH confirmaram que os resíduos são “ruído branco” e não apresentaram dependência serial, evidenciando um ajuste apropriado.

Segundo o Critério de Informação Bayesiano (BIC), os modelso mais adequados entre os testados são: Garch (1,1) t student e t student assimétrico e aparch t student pois apresentaram o menor valor segundo este critério.


```{r}
coef(gfit)
```

```{r}
coef(gfit.std)
```

```{r}
coef(gfit.aparch.std)
```

```{r}
# plot in-sample volatility estimates
length(gfit.std@sigma.t)
str(gfit.std@sigma.t)
length(rlogATIVO)
str(rlogATIVO)
vol_garch.std = rlogATIVO*0 + gfit.std@sigma.t
vol_garch.norm = rlogATIVO*0 + gfit@sigma.t
vol_aparch.std = rlogATIVO*0 + gfit.aparch.std@sigma.t

plot(rlogATIVO, col = "gray",ylim=c(-50,30))
lines(qnorm(0.05)*VOL_historica, col = "black", lwd= 2)
lines(qnorm(0.05)*VOL_MediaMovelSimples_30, col = "yellow", lwd= 1)
lines(qnorm(0.05)*VOL_EWMA_96, col = "darkred", lwd= 1)
lines(qnorm(0.05)*vol_garch.norm, col = "orange", lwd= 2)
lines(qt(0.05, coef(gfit.std)[5])*vol_garch.std, col = "darkblue", lwd= 2)
lines(qt(0.05, coef(gfit.aparch.std)[8])*vol_garch.std, col = "purple", lwd= 2)
```

Nos gráficos acima, comparamos o VaR de 5% previsto pelas abordagens vistas até o momento: vol histórica (na cor
preta), média móvel de 30 dias (amarelo), EWMA (vermelho), garch(1,1) normal (em laranja), garch(1,1)t-Student (azul escuro) e aparch(1,1)t-Student (roxo).

```{r}
plot(rlogATIVO, col = "gray",
ylim=c(-90,40))
lines(qnorm(0.01)*vol_garch.norm, col = "orange", lwd= 2)
lines(qt(0.01, coef(gfit.std)[5])*vol_garch.std, col = "darkblue", lwd= 2)
lines(qt(0.01, coef(gfit.aparch.std)[8])*vol_aparch.std, col = "purple", lwd= 2)
```

Acima podemos ver o VAR de 1% dado pelos principais modelos com referencial teórico estatístico para o processo gerador de dados vistos até agora (garch(1,1) normal - laranja, garch(1,1) t-Student - azul, aparch(1,1) t-Student - roxo).

### **Comparação dos modelos**

```{r, echo = FALSE, warning = FALSE}
vol1 = VOL_historica
vol2 = VOL_MediaMovelSimples_30
vol3 = VOL_EWMA_96
vol4 = vol_garch.norm
vol5 = vol_garch.std
vol6 = vol_aparch.std
dados = merge(rlogATIVO, vol1, vol2, vol3, vol4, vol5, vol6)
dados = data.frame(dia=index(dados), valor=dados[,,drop=T])
names(dados) = c("dia", "retorno", "vol1", "vol2", "vol3", "vol4", "vol5","vol6")
fig  = plot_ly(
  data = dados,
  x = ~dia,
  y =  ~retorno,
  type = 'scatter', mode = 'lines', name = 'Retorno',
  xaxis = list(title = "Retorno"),
  yaxis = list(title = "Tempo"),
  title="Estimativas de Volatilidade")
fig = fig %>% add_trace(y = ~vol1, name = 'Histórica', mode = 'lines')
fig = fig %>% add_trace(y = ~vol2, name = 'MA30', mode = 'lines')
fig = fig %>% add_trace(y = ~vol3, name = 'EWMA96', mode = 'lines')
fig = fig %>% add_trace(y = ~vol4, name = 'Garch Norm', mode = 'lines')
fig = fig %>% add_trace(y = ~vol5, name = 'Garch t', mode = 'lines')
fig = fig %>% add_trace(y = ~vol5, name = 'Aparch t', mode = 'lines')
fig
```

Como podemos verificar acima na comparação de todos os modelos vistos, os modelos aparch(1,1) Garch Norm e garch(1,1) t-Student parecem ter os melhores ajustes aos dados de volatilidade dos retornos.

Dados os melhores modelos para estimação da volatilidade, abaixo apresentamos as medidas de VaR (Value at Risk) de 5% previstas por cada um deles.

Para termos uma ideia se as medidas abaixo de risco são boas ou não podemos avaliar da seguinte forma: Se estou calculando um VaR 5%, por exemplo, os seguintes critérios devem ocorrer: em torno de 5% das observações ultrapassam a linha, e as ultrapassagens devem acontecer de forma independente (espaçadas no tempo).

```{r, echo = FALSE, warning = FALSE}
var1 = qnorm(0.05)*VOL_historica
var2 = qnorm(0.05)*VOL_MediaMovelSimples_30
var3 = qnorm(0.05)*VOL_EWMA_96
var4 = qnorm(0.05)*vol_garch.norm
var5 = qt(0.05, coef(gfit.std)[5])*vol_garch.std
var6 = qt(0.05, coef(gfit.aparch.std)[8])*vol_aparch.std
dados = merge(rlogATIVO, var1, var2, var3, var4, var5,var6)
dados = data.frame(dia=index(dados), valor=dados[,,drop=T])
names(dados) = c("dia", "retorno", "var1", "var2", "var3", "var4", "var5","var6")
fig  = plot_ly(
  data = dados,
  x = ~dia,
  y =  ~retorno,
  type = 'scatter', mode = 'lines', name = 'Retorno',
  xaxis = list(title = "Retorno"),
  yaxis = list(title = "Tempo") #, layout(title="Estimativas de Valores em Risco (V@R)")
  )
fig = fig %>% add_trace(y = ~var1, name = 'V@R Histórico', mode = 'lines')
fig = fig %>% add_trace(y = ~var2, name = 'V@R MA30', mode = 'lines')
fig = fig %>% add_trace(y = ~var3, name = 'V@R EWMA96', mode = 'lines')
fig = fig %>% add_trace(y = ~var4, name = 'Garch Norm', mode = 'lines')
fig = fig %>% add_trace(y = ~var5, name = 'Garch t', mode = 'lines')
fig = fig %>% add_trace(y = ~var6, name = 'Aparch t', mode = 'lines')
#fig = fig + layout(title="Estimativas de Valores em Risco (V@R)")
fig
```

Se quisermos estimar diferentes modelos e comparar de maneira rápida qual possui o melhor ajuste, basta tomar a
diferença entre os BICs dos diferentes modelos. O modelo de menor BIC (ou qualquer outro critério de informação) é o preferível.

Abaixo, fazemos isso para os melhores modelos encontrados em termos de aderência aos dados, e que estão de acordo com o encontrado pelo Prof° Joao Victor Issler em sua análise de séries de ativos financeiros no Brasil, que são o modelo mais simples garch(1,1) com distribuição normal, garch(1,1) com distribuição t, e um modelo garch (1,1) ajustado para alavancagem, como o aparch(1,1) que testamos.
No seu estudo, ao invés do aparch(1,1), o egarch(1,1) que também leva esse fator da alavancagem em conta foi o melhor modelo encontrado para previsão e o garch(1,1) t-Student o que melhor se ajustou aos dados de forma geral.

```{r}
gfit@fit$ics[2] - gfit.std@fit$ics[2]
```

Garch(1,1)t-Student apresentou menor BIC em relação ao garch(1,1) normal.

```{r}
gfit.std@fit$ics[2] - gfit.sstd@fit$ics[2]
```

<sUm fato curioso é que o modelo garch(1,1) t-Student com fator de ajuste para assimetria nos deu um critério de
informação Bayesiano um pouco maior que o do garch(1,1)t-Student sem o ajuste de assimetria, indicando que não há um grande ganho ao controlarmos para a assimetria da distribuição dos logretornos ao quadrado para esta série. Esse resultado faz sentido se lembrarmos que para a nossa série de retornos o coeficiente de assimetria foi insignificante, positivo e próximo de zero.

```{r}
#gfit33@fit$ics[2] - gfit.std@fit$ics[2]
```

```{r}
gfit.std@fit$ics[2] - gfit.aparch.std@fit$ics[2]
```

De fato,se formos criteriosos, podemos observar que o melhor modelo segundo o critério de informação Bayesiano
(BIC) é o garch(1,1) t-Student que não considera o efeito alavancagem. Não há um grande ganho do aparch(1,1)t-Student em relação ao modelo mais simples que usa a distribução t-student (que apenas leva em conta as caudas grossas da distribuição) sem considerar o efeito alavancagem.

# **Conclusão**

Como pudemos ver, a modelagem de volatilidade através de modelos garch nos dão um referencial estatístico para o processo gerador de dados da volatilidade dos retornos. Tais modelos mostraram-se melhores na estimação e previsão de volatilidade em relação às metodologias empíricas de vol histórica, média móvel com intervalo de tempo curto, e média móvel ponderada exponencialmente (EWMA), porém os ganhos não são tão significativos, fazendo-nos entender melhor o porquê da metodologia do EWMA e MA ainda ser amplamente utilizada na indústria para o cálculo do Value at Risk, já que têm a vantagem de serem muito mais fáceis de construir e também de serem entendidos pelos operadores de mercado. Pudemos ver também que, para a previsão, todas as metodologias e os modelos estatísticos apresentados ainda são muito incipientes. Em relação à série de preços e retornos vimos que não faz sentido tentarmos prever o futuro com base nos dados passados, visto que a série em nível de preços é não estacionária e a de retornos, apesar de ser estacionária, quase não apresenta estrutura de autocorrelação, o que está em perfeita sintonia com o que diz a EMH, só nova informação e não informação passada nos daria alguma vantagem na previsão futura dos dados. Entretanto, vimos que para a volatilidade medida pelos retornos ao quadrado existe alguma estrutura de autocorrelação significante que decai com o tempo. Basicamente há certa persistência da volatilidade passada nos períodos seguintes, mas pelo que parece, em relação à previsão dos dados futuros, isso é tudo que conseguimos ao utilizarmos os modelos mais elaborados garch apresentados. O modelo não nos ajuda em prever a ocorrência de grandes impactos de aumentos de volatilidade, os chamados clusters de volatilidade, um ou mais passos a frente, apenas nos ajuda em prever a duração e o grau de persistência dos mesmos, uma vez já ocorridos.

Para a continuação e possível melhora do trabalho aqui apresentado ficam as ideias de: realizarmos o backtesting
dos modelos de previsão; investigar o uso de expectativas futuras nos modelos de previsão (e não apenas informação passada já conhecida), como por exemplo através da vol implícita nos contratos futuros de derivativos negociados em relação aos preços dos ativos financeiros; e analisar modelos de cointegração, considerando as correlações entre diferentes variáveis (diferentes séries de tempo) para explicar as alterações de preços, retornos e vol nas séries dos ativos financeiros em questão.

# **Referências**


[fGarch](https://cran.r-project.org/web/packages/fGarch/)


[Plotly](https://plotly.com/r/line-and-scatter/)


[Markdown](https://rstudio.com/wp-content/uploads/2015/02/rmarkdown-cheatsheet.pdf)


[Torres-Reyna](https://www.princeton.edu/~otorres/sessions/s2r.pdf)

[PERLIN, M. S. et al. A GARCH Tutorial with R.
Rev. adm. contemp., Curitiba , v. 25, n. 1, e200088,
2021.](http://www.scielo.br/scielo.php?script=sci_arttext&pid=S1415-65552021000100503&lng=en&nrm=iso)

[Emiliano, P. C., Veiga, E. P., Vivanco, M. J. F., Menezes, F. S. de](http://www.ime.unicamp.br/sinape/sites/default/files/Paulo%20C%C3%A9sar%20Emiliano.pdf)

[Issler, João Victor, Rio de Janeiro, Revista de Econometria, v. 19, n° 1, pp. 5-56, Maio
1999](http://bibliotecadigital.fgv.br/ojs/index.php/bre/article/viewFile/2792/1705)


[Power in the 21st century, Is It the End Of the Oil Age?, New Energy Order, Leaders Section. The Economist, United
Kingdom, Sep. 17th 2020
edition](https://www.economist.com/leaders/2020/09/17/is-it-the-end-of-the-oil-age)

[PINHO, F. M.; CAMARGOS, M. A.; FIGUEIREDO, J.
M. Uma Revisão da Literatura sobre Modelos de Volatilidade em Estudos
Brasileiros. Revista de Administração FACES Journal, v. 16, n. 1, p.
9-28,
2017.](http://www.spell.org.br/documentos/ver/44970/uma-revisao-da-literatura-sobre-modelos-de-volatilidade-em-estudos-brasileiros)

ENGLE, R. F. Autoregressive conditional
heteroskedasticity with estimates of the variance of United Kingdom
inflation. Econometrica, v. 50, n. 4, p. 987-1007, Jul. 1982

BOLLERSLEV, T. Generalized autoregressive
conditional heteroskedasticity. Journal of Econometrics, v. 31, n. 3,
p.307-327, Sep. 1986.

TSAY, R. S. Analysis of financial times
series. New York, Wiley, 2002.

LOWENSTEIN, R. When Genius Failed: The Rise and Fall of Long-Term Capital Management, Harper Collins,2001.
