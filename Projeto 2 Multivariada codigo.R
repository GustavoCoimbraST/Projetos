# cran: learningtower
# ==============================================================================
# UNIVERSIDADE ESTADUAL DE CAMPINAS (UNICAMP) - IMECC
# ME731 - Análise Multivariada (2º Semestre de 2026) - Projeto 2 (P2)
# Tema: Tecnologia, Cognição, Inteligência Artificial, Zeitgeist e Weltgeist
# Recorte: Infraestrutura Digital, Fatores Socioeconômicos e Desempenho Cognitivo
#          nas Escolas Brasileiras (Dados Reais: OCDE / PISA 2022)
# ==============================================================================

# ==============================================================================
# COMO RODAR ESTE SCRIPT (PASSO A PASSO)
# ==============================================================================
#
# O QUE VOCE PRECISA
#   - R e RStudio instalados.
#   - Internet na primeira execucao (instala 'learningtower' e baixa PISA 2022).
#   - Nenhum arquivo de dados externo: o script baixa tudo automaticamente.
#
# PASSO 1 - Salvar o script
#   - Salve este arquivo em UTF-8 (ex.: "Projeto_2_Multivariada.R").
#
# PASSO 2 - Rodar o script COMPLETO
#   - No RStudio: Ctrl + Shift + F10 (reinicia sessao) e depois Ctrl + Shift + Enter.
#   - Na plataforma de submissao: Rscript codigo.R (usa apenas "# cran: learningtower").
#
# REPRODUTIBILIDADE (Ementa, item III.f.6)
#   - O script usa set.seed(2026): rodando varias vezes, k-means e demais
#     passos aleatorios dao os mesmos resultados.
# ==============================================================================

# 0. CARREGAMENTO DE PACOTES -----------------------------------------------------
suppressPackageStartupMessages({
  library(learningtower)
  library(MASS)
  library(psych)
  library(cluster)
})

# Semente para reprodutibilidade integral (Item III.f.6 da Ementa)
set.seed(2026)

dir_saida <- "figuras_P2"
if (!dir.exists(dir_saida)) dir.create(dir_saida, recursive = TRUE)
cat("Diretório de trabalho atual:", getwd(), "\n")
cat("Pasta de gráficos criada em:", file.path(getwd(), dir_saida), "\n")

# 1. COLETA E PREPARAÇÃO DOS DADOS REAIS (PISA 2022 - BRASIL) ------------------
dados_pisa22 <- as.data.frame(load_student(2022))

# Filtra Brasil (garantindo maiúsculas/minúsculas) e prepara indicadores em R base
bra_estudantes <- subset(dados_pisa22, toupper(as.character(country)) == "BRA")

comp_str <- tolower(as.character(bra_estudantes$computer))
inte_str <- tolower(as.character(bra_estudantes$internet))
quar_str <- tolower(as.character(bra_estudantes$room))
book_str <- as.character(bra_estudantes$book)

bra_estudantes$tem_computador <- ifelse(comp_str == "yes", 1, ifelse(comp_str == "no", 0, NA))
bra_estudantes$tem_internet   <- ifelse(inte_str == "yes", 1, ifelse(inte_str == "no", 0, NA))
bra_estudantes$tem_quarto     <- ifelse(quar_str == "yes", 1, ifelse(quar_str == "no", 0, NA))
bra_estudantes$muitos_livros  <- ifelse(book_str %in% c("101-200", "201-500", "more than 500"), 1,
                                        ifelse(!is.na(book_str), 0, NA))

# Agregação por escola (mantendo escolas com n_j >= 10 estudantes)
lista_escolas <- split(bra_estudantes, bra_estudantes$school_id)
lista_escolas <- Filter(function(df) nrow(df) >= 10, lista_escolas)

dados_escolas <- do.call(rbind, lapply(lista_escolas, function(df) {
  data.frame(
    school_id       = df$school_id[1],
    n_alunos        = nrow(df),
    # Bloco Y: Desempenho Cognitivo Médio da Escola
    Matematica      = mean(df$math, na.rm = TRUE),
    Leitura         = mean(df$read, na.rm = TRUE),
    Ciencias        = mean(df$science, na.rm = TRUE),
    # Bloco X: Infraestrutura Digital e Capital Socioeconômico/Cultural
    Prop_Computador = mean(df$tem_computador, na.rm = TRUE),
    Prop_Internet   = mean(df$tem_internet, na.rm = TRUE),
    Prop_QuartoInd  = mean(df$tem_quarto, na.rm = TRUE),
    Prop_Livros     = mean(df$muitos_livros, na.rm = TRUE),
    Indice_ESCS     = mean(df$escs, na.rm = TRUE),
    stringsAsFactors = FALSE
  )
}))
rownames(dados_escolas) <- NULL
dados_escolas <- na.omit(dados_escolas)

vars_analise <- c("Matematica", "Leitura", "Ciencias",
                  "Prop_Computador", "Prop_Internet", 
                  "Prop_QuartoInd", "Prop_Livros", "Indice_ESCS")

X <- dados_escolas[, vars_analise]
n <- nrow(X)
p <- ncol(X)

cat("\n==============================================================\n")
cat(sprintf("VERIFICAÇÃO DA EMENTA: n = %d escolas, p = %d variáveis (n > p: %s)\n", 
            n, p, n > p))
cat("==============================================================\n")

# ==============================================================================
# TÓPICO 1 E 2 DA EMENTA: VETORES ALEATÓRIOS, NORMAL MULTIVARIADA E DESCRITIVA
# ==============================================================================
cat("\n--- 1. VETOR DE MÉDIAS AMOSTRAIS (x_barra) ---\n")
vetor_medias <- colMeans(X)
print(round(vetor_medias, 3))

cat("\n--- 1B. DESVIOS-PADRÃO AMOSTRAIS (s) ---\n")
desvios_padrao <- apply(X, 2, sd)
print(round(desvios_padrao, 3))

cat("\n--- 2. MATRIZ DE CORRELAÇÕES (R) ---\n")
S <- cov(X)
R <- cor(X)
print(round(R, 3))

# Medidas globais de dispersão multivariada
var_total <- sum(diag(S))
var_gen   <- det(S)
cat(sprintf("\nVariância Total tr(S): %.4f | Variância Generalizada |S|: %.4e\n", 
            var_total, var_gen))

# Distância de Mahalanobis ao quadrado e detecção de outliers multivariados
d2_mahal <- mahalanobis(X, center = vetor_medias, cov = S)
limiar_chi2 <- qchisq(0.99, df = p)
outliers_idx <- which(d2_mahal > limiar_chi2)
cat(sprintf("Outliers multivariados (D^2 > Qui-quadrado_0.99, df=%d): %d escolas (%.2f%%)\n",
            p, length(outliers_idx), 100 * length(outliers_idx) / n))

# Teste de Normalidade Multivariada (Mardia: Assimetria e Curtose)
cat("\n--- 3. DIAGNÓSTICO DE NORMALIDADE MULTIVARIADA (TESTE DE MARDIA) ---\n")
teste_mvn <- psych::mardia(X, plot = FALSE)
print(teste_mvn)

# Gráfico Q-Q Qui-Quadrado para Normalidade Multivariada
png(file.path(dir_saida, "fig1_qqplot_mahalanobis.png"), width = 1800, height = 1300, res = 250)
qqplot(qchisq(ppoints(n), df = p), sort(d2_mahal),
       main = "Gráfico Q-Q Qui-Quadrado (Distância de Mahalanobis)",
       xlab = expression(paste("Quantis Teóricos ", chi[8]^2)),
       ylab = expression(paste("Distâncias de Mahalanobis Ordenadas ", D^2)),
       pch = 19, col = rgb(0.1, 0.3, 0.6, 0.6))
abline(0, 1, col = "red", lwd = 2, lty = 2)
grid()
dev.off()

# ==============================================================================
# TÓPICO 3 DA EMENTA: MODELO DE REGRESSÃO LINEAR MULTIVARIADA
# ==============================================================================
cat("\n--- 4. REGRESSÃO LINEAR MULTIVARIADA ---\n")
mod_multiv <- lm(cbind(Matematica, Leitura, Ciencias) ~ 
                   Prop_Computador + Prop_Internet + Prop_QuartoInd + 
                   Prop_Livros + Indice_ESCS, data = X)

print(summary(mod_multiv))

cat("\n--- Testes Multivariados de Significância (Pillai e Wilks) ---\n")
manova_reg <- manova(mod_multiv)
print(summary(manova_reg, test = "Pillai"))
print(summary(manova_reg, test = "Wilks"))

# Diagnóstico de Resíduos Multivariados
residuos <- resid(mod_multiv)
d2_res <- mahalanobis(residuos, center = colMeans(residuos), cov = cov(residuos))
cat(sprintf("Média de D^2 dos resíduos: %.3f (Esperado sob Normalidade: q = 3)\n", mean(d2_res)))

# ==============================================================================
# TÓPICO 4 DA EMENTA: COMPONENTES PRINCIPAIS (PCA) E ANÁLISE FATORIAL (AF)
# ==============================================================================
cat("\n--- 5. ANÁLISE DE COMPONENTES PRINCIPAIS (PCA via Matriz R) ---\n")
pca_res <- prcomp(X, scale. = TRUE)
print(summary(pca_res))
cat("\nAutovalores (Lambda_k):\n")
print(round(pca_res$sdev^2, 4))
cat("\nCargas (Autovetores) das 3 primeiras Componentes Principais:\n")
print(round(pca_res$rotation[, 1:3], 3))

# Biplot PCA em R base
var_exp <- round(100 * (pca_res$sdev^2) / sum(pca_res$sdev^2), 1)
scores_pca <- pca_res$x[, 1:2]
cargas_pca <- pca_res$rotation[, 1:2]
fator_escala <- min(
  (max(scores_pca[, 1]) - min(scores_pca[, 1])) / (max(cargas_pca[, 1]) - min(cargas_pca[, 1])),
  (max(scores_pca[, 2]) - min(scores_pca[, 2])) / (max(cargas_pca[, 2]) - min(cargas_pca[, 2]))
) * 0.75

png(file.path(dir_saida, "fig2_pca_biplot.png"), width = 1800, height = 1300, res = 250)
plot(scores_pca[, 1], scores_pca[, 2],
     pch = 19, col = rgb(0.17, 0.24, 0.31, 0.45),
     main = "Biplot PCA: Desempenho Cognitivo e Acesso Digital (PISA 2022 - Brasil)",
     xlab = sprintf("CP1 (%.1f%%)", var_exp[1]),
     ylab = sprintf("CP2 (%.1f%%)", var_exp[2]))
abline(h = 0, v = 0, lty = 2, col = "grey65")
grid()
arrows(0, 0, cargas_pca[, 1] * fator_escala, cargas_pca[, 2] * fator_escala,
       length = 0.10, col = "#E74C3C", lwd = 2)
text(cargas_pca[, 1] * fator_escala * 1.13, cargas_pca[, 2] * fator_escala * 1.13,
     labels = rownames(cargas_pca), col = "#B03A2E", cex = 0.85, font = 2)
dev.off()

cat("\n--- 6. ANÁLISE FATORIAL EXPLORATÓRIA (Máxima Verossimilhança + Varimax) ---\n")
print(KMO(R))
print(cortest.bartlett(R, n = n))

af_res <- factanal(X, factors = 2, rotation = "varimax", scores = "regression")
print(af_res, digits = 3, cutoff = 0.30)

# ==============================================================================
# TÓPICO 5 DA EMENTA: ANÁLISE DE CORRELAÇÃO CANÔNICA (CCA)
# ==============================================================================
cat("\n--- 7. ANÁLISE DE CORRELAÇÃO CANÔNICA (Cognição vs. Tecnologia/Contexto) ---\n")
Y_cog  <- scale(X[, c("Matematica", "Leitura", "Ciencias")])
X_tech <- scale(X[, c("Prop_Computador", "Prop_Internet", 
                      "Prop_QuartoInd", "Prop_Livros", "Indice_ESCS")])

cca_res <- stats::cancor(X_tech, Y_cog)
cor_can <- cca_res$cor
p_x <- ncol(X_tech)
q_y <- ncol(Y_cog)
s_dim <- length(cor_can)

wilks_seq <- sapply(1:s_dim, function(k) prod(1 - cor_can[k:s_dim]^2))
df_seq    <- sapply(1:s_dim, function(k) (p_x - k + 1) * (q_y - k + 1))
chi2_seq  <- -((n - 1) - 0.5 * (p_x + q_y + 1)) * log(wilks_seq)
pval_seq  <- pchisq(chi2_seq, df = df_seq, lower.tail = FALSE)

tabela_cca <- data.frame(
  Dimensao      = 1:s_dim,
  Cor_Canonica  = round(cor_can, 4),
  R2_Canonico   = round(cor_can^2, 4),
  Lambda_Wilks  = round(wilks_seq, 4),
  Chi2_Bartlett = round(chi2_seq, 2),
  gl            = df_seq,
  p_valor       = signif(pval_seq, 4)
)
print(tabela_cca, row.names = FALSE)

cat("\nCoeficientes Canônicos Padronizados - Bloco Tecnológico/Contexto (U1..U3):\n")
coef_U <- cca_res$xcoef[, 1:s_dim, drop = FALSE] * sqrt(n - 1)
colnames(coef_U) <- paste0("U", 1:s_dim)
print(round(coef_U, 3))

cat("\nCoeficientes Canônicos Padronizados - Bloco Cognitivo (V1..V3):\n")
coef_V <- cca_res$ycoef[, 1:s_dim, drop = FALSE] * sqrt(n - 1)
colnames(coef_V) <- paste0("V", 1:s_dim)
print(round(coef_V, 3))

# ==============================================================================
# TÓPICO 6 DA EMENTA: DISCRIMINAÇÃO (LDA) E AGRUPAMENTO (CLUSTERING)
# ==============================================================================
cat("\n--- 8. ANÁLISE DISCRIMINANTE LINEAR (LDA) ---\n")
X$Perfil_Digital <- cut(
  X$Prop_Computador,
  breaks = quantile(X$Prop_Computador, probs = c(0, 1/3, 2/3, 1)),
  labels = c("Baixo_Acesso", "Medio_Acesso", "Alto_Acesso"),
  include.lowest = TRUE
)

manova_perfis <- manova(cbind(Matematica, Leitura, Ciencias) ~ Perfil_Digital, data = X)
cat("MANOVA (Desempenho Cognitivo por Perfil Digital):\n")
print(summary(manova_perfis, test = "Wilks"))

# Teste M de Box para homogeneidade das matrizes de covariâncias
teste_box_m <- function(dados_y, grupo) {
  grupo <- droplevels(as.factor(grupo))
  k_g <- nlevels(grupo)
  p_v <- ncol(dados_y)
  n_tot <- nrow(dados_y)
  n_g <- as.numeric(table(grupo))
  S_g <- lapply(split(dados_y, grupo), cov)
  S_pool <- Reduce("+", Map(function(s, ng) (ng - 1) * s, S_g, n_g)) / (n_tot - k_g)
  M <- (n_tot - k_g) * determinant(S_pool, logarithm = TRUE)$modulus[1] -
    sum((n_g - 1) * sapply(S_g, function(s) determinant(s, logarithm = TRUE)$modulus[1]))
  c1 <- (sum(1 / (n_g - 1)) - 1 / (n_tot - k_g)) * (2 * p_v^2 + 3 * p_v - 1) / (6 * (p_v + 1) * (k_g - 1))
  chi2 <- M * (1 - c1)
  df <- p_v * (p_v + 1) * (k_g - 1) / 2
  pval <- pchisq(chi2, df = df, lower.tail = FALSE)
  cat(sprintf("\nTeste M de Box: Chi2 = %.3f, gl = %d, p-valor = %.4e\n", chi2, df, pval))
}
teste_box_m(X[, c("Matematica", "Leitura", "Ciencias")], X$Perfil_Digital)

lda_cv <- lda(Perfil_Digital ~ Matematica + Leitura + Ciencias + Indice_ESCS, 
              data = X, CV = TRUE)
matriz_confusao <- table(Real = X$Perfil_Digital, Predito = lda_cv$class)
taxa_acerto <- sum(diag(matriz_confusao)) / sum(matriz_confusao)

cat("\nMatriz de Confusão LDA (Validação Cruzada Leave-One-Out):\n")
print(matriz_confusao)
cat(sprintf("Taxa Global de Classificação Correta (LOOCV): %.2f%%\n", 100 * taxa_acerto))

cat("\n--- 9. ANÁLISE DE AGRUPAMENTO (K-MEANS E HIERÁRQUICO DE WARD) ---\n")
X_pad <- scale(X[, vars_analise])

dist_eucl <- dist(X_pad, method = "euclidean")
hc_ward   <- hclust(dist_eucl, method = "ward.D2")

km_res <- kmeans(X_pad, centers = 3, nstart = 50)
X$Cluster_Kmeans <- factor(km_res$cluster)

cat("\nTamanho dos Clusters (K-means, k=3):\n")
print(table(X$Cluster_Kmeans))

cat("\nPerfil Médio de cada Cluster (na escala original):\n")
perfil_clusters <- aggregate(X[, vars_analise],
                             by = list(Cluster_Kmeans = X$Cluster_Kmeans),
                             FUN = mean)
print(perfil_clusters, digits = 3, row.names = FALSE)

# Gráfico dos Clusters no plano das Componentes Principais em R base
cores_solidas <- c("#E74C3C", "#2ECC71", "#3498DB")
cores_transp  <- c(rgb(0.91, 0.30, 0.24, 0.18),
                   rgb(0.18, 0.80, 0.44, 0.18),
                   rgb(0.20, 0.60, 0.86, 0.18))

png(file.path(dir_saida, "fig3_clusters_kmeans.png"), width = 1800, height = 1300, res = 250)
plot(scores_pca[, 1], scores_pca[, 2],
     pch = 19, col = cores_solidas[km_res$cluster],
     main = "Agrupamento K-means (k=3) das Escolas Brasileiras (PISA 2022)",
     xlab = sprintf("CP1 (%.1f%%)", var_exp[1]),
     ylab = sprintf("CP2 (%.1f%%)", var_exp[2]))
abline(h = 0, v = 0, lty = 2, col = "grey65")
grid()
for (g in 1:3) {
  pts <- scores_pca[km_res$cluster == g, , drop = FALSE]
  idx_hull <- chull(pts[, 1], pts[, 2])
  polygon(pts[idx_hull, 1], pts[idx_hull, 2],
          col = cores_transp[g], border = cores_solidas[g], lwd = 1.5)
}
legend("topright", legend = paste("Cluster", 1:3),
       col = cores_solidas, pch = 19, bty = "n")
dev.off()

cat("\n==============================================================\n")
cat("EXECUÇÃO CONCLUÍDA COM SUCESSO! Gráficos salvos em:", file.path(getwd(), dir_saida), "\n")
cat("==============================================================\n")
