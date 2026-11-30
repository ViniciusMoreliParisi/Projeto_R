# =============================================================================
# Questão 5 — Medidas de posição dos salários
# Atividade Avaliativa — Estatística Descritiva no R (UFG)
#
# Como usar: abra o projeto Projeto_R.Rproj no RStudio, abra este arquivo e
# rode tudo com Ctrl+Shift+Enter (Source). Os resultados aparecem no Console.
# =============================================================================

# -----------------------------------------------------------------------------
# Preparação dos dados (Questão 1)
# -----------------------------------------------------------------------------
dados_brutos <- read.table("Dados/dados-bussab.txt")

funcionarios <- data.frame(
  id = dados_brutos$V1,
  estado_civil = dados_brutos$V2,
  grau_instrucao = factor(
    c("1oGrau" = "fundamental", "2oGrau" = "médio", "Superior" = "superior")[dados_brutos$V3],
    levels = c("fundamental", "médio", "superior")
  ),
  n_filhos = dados_brutos$V4,
  salario = dados_brutos$V5,
  idade_anos = dados_brutos$V6,
  idade_meses = dados_brutos$V7,
  regiao = dados_brutos$V8
)

print(head(funcionarios))

# Função de apresentação das tabelas (mesma ideia da usada nas Questões 3 e 4):
# no Console, apenas imprime o data.frame.
exibir_tabela_q34 <- function(dados, ...) {
  print(dados, row.names = FALSE)
  invisible(dados)
}

# -----------------------------------------------------------------------------
# Tabela de classes dos salários (Questão 3), usada no item 5(d)
# -----------------------------------------------------------------------------
salario <- funcionarios$salario

n_salarios <- length(salario)
salario_minimo <- min(salario)
salario_maximo <- max(salario)
amplitude_total <- salario_maximo - salario_minimo

numero_classes <- round(1 + 3.3 * log10(n_salarios))   # regra de Sturges: 6
largura_classe <- 3.5

limites_classes <- seq(from = salario_minimo, by = largura_classe,
                       length.out = numero_classes + 1)

rotulos_classes <- c("[4,0; 7,5)", "[7,5; 11,0)", "[11,0; 14,5)",
                     "[14,5; 18,0)", "[18,0; 21,5)", "[21,5; 25,0]")

classe_salario <- cut(salario, breaks = limites_classes, right = FALSE,
                      include.lowest = TRUE, labels = rotulos_classes)

frequencia_absoluta <- as.vector(table(classe_salario))
limite_inferior <- limites_classes[1:numero_classes]
limite_superior <- limites_classes[2:(numero_classes + 1)]
ponto_medio <- (limite_inferior + limite_superior) / 2

tabela_salarios <- data.frame(
  Classe = rotulos_classes,
  Ponto_medio = ponto_medio,
  fi = frequencia_absoluta,
  Fi = cumsum(frequencia_absoluta)
)
print(tabela_salarios, row.names = FALSE)

# =============================================================================
# QUESTÃO 5
# =============================================================================
## ----preparar-variaveis-q5, include=FALSE-------------------------------------
# A Questão 5 reutiliza a base 'funcionarios' (Questão 1) e a tabela
# de classes construída na Questão 3.
objetos_necessarios <- c(
  "funcionarios", "salario", "limites_classes", "rotulos_classes",
  "ponto_medio", "frequencia_absoluta", "exibir_tabela_q34"
)
objetos_ausentes <- objetos_necessarios[!sapply(objetos_necessarios, exists)]

if (length(objetos_ausentes) > 0) {
  stop(paste(
    "Execute antes as Questões 1 e 3. Objetos não encontrados:",
    paste(objetos_ausentes, collapse = ", ")
  ))
}


## ----q5a----------------------------------------------------------------------
# Média e mediana
media_salario <- mean(salario)
mediana_salario <- median(salario)

# Conferência da mediana pelas observações centrais ordenadas
salario_ordenado <- sort(salario)
salario_ordenado[c(18, 19)]

# Moda: frequência de cada valor de salário
frequencia_valores <- table(salario)
maior_repeticao <- max(frequencia_valores)
maior_repeticao

if (maior_repeticao == 1) {
  moda_salario <- "Não existe (amodal)"
} else {
  moda_salario <- paste(
    names(frequencia_valores)[frequencia_valores == maior_repeticao],
    collapse = "; "
  )
}

resumo_centrais <- data.frame(
  Media = media_salario,
  Mediana = mediana_salario,
  Moda = moda_salario
)

exibir_tabela_q34(
  resumo_centrais,
  caption = "Medidas de tendência central dos salários",
  digits = 3,
  booktabs = TRUE,
  col.names = c("Média", "Mediana", "Moda"),
  format.args = list(decimal.mark = ",", big.mark = ".")
)


## ----q5b----------------------------------------------------------------------
probabilidades <- c(0.10, 0.25, 0.75, 0.90)

# Quantis pelo método padrão do R (type = 7)
quantis_salario <- quantile(salario, probs = probabilidades, type = 7)
quantis_salario

# Conferência manual: posição h e interpolação linear
n_salarios <- length(salario)
posicao_h <- (n_salarios - 1) * probabilidades + 1
parte_inteira <- floor(posicao_h)
parte_fracionaria <- posicao_h - parte_inteira

quantis_manual <- salario_ordenado[parte_inteira] +
  parte_fracionaria * (salario_ordenado[parte_inteira + 1] - salario_ordenado[parte_inteira])

tabela_quantis <- data.frame(
  Medida = c("P10", "Q1 (P25)", "Q3 (P75)", "P90"),
  Posicao = posicao_h,
  Valor_quantile = as.numeric(quantis_salario),
  Valor_manual = quantis_manual
)

exibir_tabela_q34(
  tabela_quantis,
  caption = "Quartis e percentis dos salários (método type = 7)",
  digits = 4,
  booktabs = TRUE,
  col.names = c("Medida", "Posição h", "quantile()", "Cálculo manual"),
  format.args = list(decimal.mark = ",", big.mark = ".")
)


## ----q5b-metodos--------------------------------------------------------------
# Comparação com outros métodos de cálculo disponíveis em quantile()
quantis_type7 <- quantile(salario, probs = probabilidades, type = 7)
quantis_type6 <- quantile(salario, probs = probabilidades, type = 6)
quantis_type2 <- quantile(salario, probs = probabilidades, type = 2)

comparacao_metodos <- data.frame(
  Metodo = c("type = 7 (padrão do R)", "type = 6", "type = 2"),
  rbind(quantis_type7, quantis_type6, quantis_type2),
  row.names = NULL
)
names(comparacao_metodos) <- c("Metodo", "P10", "Q1", "Q3", "P90")

exibir_tabela_q34(
  comparacao_metodos,
  caption = "Quantis dos salários segundo diferentes métodos",
  digits = 4,
  booktabs = TRUE,
  col.names = c("Método", "P10", "Q1", "Q3", "P90"),
  format.args = list(decimal.mark = ",", big.mark = ".")
)


## ----q5c----------------------------------------------------------------------
ponto_medio_extremos <- (min(salario) + max(salario)) / 2

resultado_extremos <- data.frame(
  Menor_salario = min(salario),
  Maior_salario = max(salario),
  Ponto_medio = ponto_medio_extremos
)

exibir_tabela_q34(
  resultado_extremos,
  caption = "Ponto médio entre os salários extremos",
  digits = 2,
  booktabs = TRUE,
  col.names = c("Menor salário", "Maior salário", "Ponto médio"),
  format.args = list(decimal.mark = ",", big.mark = ".")
)


## ----q5d----------------------------------------------------------------------
# Produto entre ponto médio e frequência absoluta de cada classe
produto_classe <- ponto_medio * frequencia_absoluta

tabela_media_agrupada <- data.frame(
  Classe = rotulos_classes,
  Ponto_medio = ponto_medio,
  fi = frequencia_absoluta,
  Produto = produto_classe
)

exibir_tabela_q34(
  tabela_media_agrupada,
  caption = "Cálculo da média ponderada pelos pontos médios das classes",
  digits = 2,
  booktabs = TRUE,
  col.names = c("Classe", "Ponto médio ($x_i^*$)", "$f_i$", "$x_i^* \\cdot f_i$"),
  escape = FALSE,
  format.args = list(decimal.mark = ",", big.mark = ".")
)

# Média ponderada pela fórmula
media_agrupada <- sum(produto_classe) / sum(frequencia_absoluta)
media_agrupada

# Conferência com a função weighted.mean()
weighted.mean(ponto_medio, frequencia_absoluta)


## ----q5e----------------------------------------------------------------------
diferenca_medias <- media_agrupada - media_salario
diferenca_percentual <- diferenca_medias / media_salario * 100

comparacao_medias <- data.frame(
  Media_original = media_salario,
  Media_agrupada = media_agrupada,
  Diferenca = diferenca_medias,
  Diferenca_percentual = diferenca_percentual
)

exibir_tabela_q34(
  comparacao_medias,
  caption = "Comparação entre a média dos dados originais e a média agrupada",
  digits = 4,
  booktabs = TRUE,
  col.names = c("Média original", "Média agrupada", "Diferença", "Diferença (%)"),
  format.args = list(decimal.mark = ",", big.mark = ".")
)

# Média real dos salários dentro de cada classe x ponto médio da classe
media_real_classe <- tapply(
  salario,
  cut(salario, breaks = limites_classes, right = FALSE,
      include.lowest = TRUE, labels = rotulos_classes),
  mean
)

desvio_classes <- data.frame(
  Classe = rotulos_classes,
  Ponto_medio = ponto_medio,
  Media_real = as.numeric(media_real_classe),
  Diferenca = ponto_medio - as.numeric(media_real_classe)
)

exibir_tabela_q34(
  desvio_classes,
  caption = "Ponto médio de cada classe e média real dos salários da classe",
  digits = 3,
  booktabs = TRUE,
  col.names = c("Classe", "Ponto médio", "Média real na classe", "Diferença"),
  format.args = list(decimal.mark = ",", big.mark = ".")
)


## ----q5f----------------------------------------------------------------------
# Quantos funcionários recebem acima da média e acima da mediana
acima_media <- sum(salario > media_salario)
acima_mediana <- sum(salario > mediana_salario)

# Distância de cada quartil à mediana (indicador de assimetria)
distancia_q1_mediana <- mediana_salario - quantile(salario, 0.25)
distancia_q3_mediana <- quantile(salario, 0.75) - mediana_salario

resumo_posicao <- data.frame(
  Media = media_salario,
  Mediana = mediana_salario,
  Acima_da_media = acima_media,
  Mediana_menos_Q1 = as.numeric(distancia_q1_mediana),
  Q3_menos_mediana = as.numeric(distancia_q3_mediana)
)

exibir_tabela_q34(
  resumo_posicao,
  caption = "Média, mediana e indícios de assimetria dos salários",
  digits = 4,
  booktabs = TRUE,
  col.names = c(
    "Média", "Mediana", "\\shortstack{Funcionários\\\\acima da média}",
    "\\shortstack{Mediana\\\\$-$ Q1}", "\\shortstack{Q3\\\\$-$ Mediana}"
  ),
  escape = FALSE,
  format.args = list(decimal.mark = ",", big.mark = ".")
)

