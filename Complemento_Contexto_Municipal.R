# =====================================================================
# Complement: adjustment for municipal context (tables 14 to 19)
# Keep in the same folder: Analise_Final_Artigo.R, BD_Diretores.xlsx,
#   municipios_homonimos.csv and contexto_municipal_ibge.csv
# Run: source("Complemento_Contexto_Municipal.R", encoding = "UTF-8")
# Output: RESULTADOS_FINAL/14 to 19
# =====================================================================
options(error = NULL)
linhas <- readLines("Analise_Final_Artigo.R", encoding = "UTF-8", warn = FALSE)
fim <- grep("^tabfit <- list", linhas)
if (length(fim) != 1) stop("O Analise_Final_Artigo.R desta pasta esta diferente do original.")
source(textConnection(linhas[seq_len(fim - 1)], encoding = "UTF-8"))
di <- grep("^f5 <- c|^aju <- |^dif <- function|^  s <- standardizedSolution\\(f, type|^  data.frame\\(modelo = nome, n = nobs|^             p = s\\$pvalue, p_holm|^cam <- function|^  data.frame\\(modelo = nome, destino|^             R2 = if", linhas)
source(textConnection(linhas[di], encoding = "UTF-8"))

# context: log GDP per capita, log population, % rural (standardized across municipalities)
ctx <- read.csv("contexto_municipal_ibge.csv", colClasses = c(codigo_ibge = "character"))
junta <- function(x) { i <- match(x$Mun, ctx$codigo_ibge); stopifnot(!anyNA(i))
  x$lpib <- log(ctx$pib_per_capita[i]); x$lpop <- log(ctx$populacao_2022[i]); x$rural <- ctx$pct_rural_2022[i]
  x$ldens <- log(ctx$densidade_2022[i]); x }
fr <- junta(fr); val <- junta(val)
m1 <- fr[!duplicated(fr$Mun), ]; esc1 <- lapply(m1[c("lpib","lpop","rural","ldens")], function(z) c(mean(z), sd(z)))
for (v in names(esc1)) { fr[[v]] <- (fr[[v]] - esc1[[v]][1]) / esc1[[v]][2]; val[[v]] <- (val[[v]] - esc1[[v]][1]) / esc1[[v]][2] }

# 14. profile of municipalities by fleet type
k <- match(m1$Mun, ctx$codigo_ibge)
q3 <- function(z) c(mediana = median(z), q1 = unname(quantile(z, .25)), q3 = unname(quantile(z, .75)))
salva(do.call(rbind, lapply(c("populacao_2022","pib_per_capita","pct_rural_2022","densidade_2022"), function(v)
  do.call(rbind, lapply(levels(m1$g), function(t) data.frame(variavel = v, frota = t, municipios = sum(m1$g == t),
    t(q3(ctx[[v]][k][m1$g == t]))))))), "14_contexto_por_frota")

# 15. differences between fleets with municipal context
con <- paste(aju, "+ lpib + lpop + rural")
salva(rbind(dif(M5, f5, aju, fr, "regiao e rede"), dif(M5, f5, con, fr, "regiao, rede e contexto"),
  dif(M5, f5, paste(con, "+ ldens"), fr, "mais densidade"),
  dif(M7, f7, con, fr, "contexto, 7 fatores")), "15_diferencas_contexto")

# 16. coefficients of the context variables
f <- aj(p(M5, paste(f5, "~", con, collapse = "\n")), fr); s <- standardizedSolution(f, type = "std.lv")
s <- s[s$op == "~" & s$rhs %in% c("lpib","lpop","rural"), ]
salva(data.frame(fator = s$lhs, variavel = s$rhs, b = s$est.std, li = s$ci.lower, ls = s$ci.upper, p = s$pvalue), "16_efeito_contexto")

# 17. management -> quality, with and without adjustment for region, network and context
zz <- "est + rN + rNE + rS + rCO + lpib + lpop + rural"
Sc <- p(S5, paste(f5, "~", zz, collapse = "\n"))
cg <- function(x, nome) { ff <- aj(Sc, x); s <- standardizedSolution(ff); s <- s[s$op == "~" & s$rhs == "MAN", ]
  data.frame(modelo = nome, n = nobs(ff), destino = s$lhs, beta = s$est.std, li = s$ci.lower, ls = s$ci.upper) }
c0 <- function(x, nome) { ff <- aj(S5, x); s <- standardizedSolution(ff); s <- s[s$op == "~" & s$rhs == "MAN", ]
  data.frame(modelo = nome, n = nobs(ff), destino = s$lhs, beta = s$est.std, li = s$ci.lower, ls = s$ci.upper) }
salva(rbind(c0(fr, "fr sem ajuste"), cg(fr, "fr ajustado"), c0(val, "val sem ajuste"), cg(val, "val ajustado")), "17_caminhos_contexto")

# 18. sensitivity: functional form, common size range, largest municipality, uniform responses
fr$lpop2 <- fr$lpop^2; lim <- c(quantile(fr$lpop[!duplicated(fr$Mun) & fr$out == 1], .05), quantile(fr$lpop[!duplicated(fr$Mun) & fr$out + fr$mix == 0], .95))
com <- fr$lpop >= lim[1] & fr$lpop <= lim[2]; m2 <- fr[com & !duplicated(fr$Mun), ]
cat("faixa comum:", exp(lim * esc1$lpop[2] + esc1$lpop[1]), "\n"); print(table(fr$g[com])); print(table(m2$g))
reta <- apply(fr[qual], 1, function(z) length(unique(z)) == 1); maior <- names(which.max(table(fr$Mun)))
salva(rbind(dif(M5, f5, paste(con, "+ lpop2"), fr, "contexto, populacao ao quadrado"),
  dif(M5, f5, con, fr[com, ], "contexto, faixa comum de populacao"),
  dif(M5, f5, con, fr[!reta, ], "contexto, sem respostas uniformes"),
  dif(M5, f5, con, fr[fr$Mun != maior, ], "contexto, sem o maior municipio"),
  dif(M5, f5, paste(aju, "+ lpop"), fr, "regiao, rede e so populacao")), "18_sensibilidade_contexto")

# 19. does the size effect hold in the validation sample?
ev <- function(x, nome, cov) { f <- aj(p(M5, paste(f5, "~", cov, collapse = "\n")), x); s <- standardizedSolution(f, type = "std.lv")
  s <- s[s$op == "~" & s$rhs %in% c("lpib","lpop","rural"), ]
  data.frame(amostra = nome, n = nobs(f), municipios = length(unique(x$Mun)), fator = s$lhs, variavel = s$rhs, b = s$est.std, li = s$ci.lower, ls = s$ci.upper, p = s$pvalue) }
base <- "est + rN + rNE + rS + rCO + lpib + lpop + rural"
salva(rbind(ev(fr, "fr", con), ev(val, "val", base)), "19_tamanho_validacao")
