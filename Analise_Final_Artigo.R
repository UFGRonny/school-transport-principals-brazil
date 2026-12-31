# =====================================================================
# Main analysis: measurement model, structural paths, fleet differences
#   and ratings by other principals (results 01 to 13)
# Input   : BD_Diretores.xlsx (survey, 12,007 responses; request from FNDE)
#           and municipios_homonimos.csv
# Output  : folder RESULTADOS_FINAL (tables in CSV)
# Requires: R >= 4.3, lavaan >= 0.7-2 (cluster-robust standard errors with
#           ordinal data do not exist in earlier versions), readxl
# =====================================================================
library(lavaan); library(readxl)
stopifnot(packageVersion("lavaan") >= "0.7.2")
args <- commandArgs(TRUE)
ARQ  <- if (length(args) > 0) args[1] else "BD_Diretores.xlsx"
HOM  <- if (length(args) > 1) args[2] else "municipios_homonimos.csv"
OUT  <- if (length(args) > 2) args[3] else "RESULTADOS_FINAL"
dir.create(OUT, showWarnings = FALSE, recursive = TRUE)
if (!dir.exists(OUT)) {                       # folder is locked: write to the home folder
  OUT <- file.path(path.expand("~"), "RESULTADOS_FINAL")
  dir.create(OUT, showWarnings = FALSE, recursive = TRUE)
}
if (!dir.exists(OUT)) stop("Nao consegui criar a pasta de resultados: ", OUT)
OUT <- normalizePath(OUT, winslash = "/")     # full path, so setwd() does not matter
cat("Resultados em:", OUT, "\n")
salva <- function(x, nome) { write.csv(x, file.path(OUT, paste0(nome, ".csv")), row.names = FALSE); print(x, digits = 3) }

# ---------- 1. Data -------------------------------------------------
bruto <- as.data.frame(read_excel(ARQ, sheet = 2, .name_repair = "minimal", na = c("", "#N/A")))
qual <- paste0("Q", c(6:27)); imp <- paste0("Q", 29:35)
Lq <- c("Péssimo", "Ruim", "Regular", "Bom", "Ótimo")
Li <- c("Sem importância", "Pouco importante", "Moderadamente importante", "Importante", "Muito importante")
d <- data.frame(escola = as.character(bruto[["Q42"]]), Mun = as.character(bruto[["Q43"]]),
                UF = bruto[["Q2"]], Rede = bruto[["Q4"]], Tipo = as.integer(bruto[["Type"]]))
for (q in qual) d[[q]] <- match(bruto[[q]], Lq)
for (q in imp)  d[[q]] <- match(bruto[[q]], Li)
stopifnot(!anyNA(d[c(qual, imp)]))
sul <- list(N = c("Rondônia","Acre","Amazonas","Roraima","Pará","Amapá","Tocantins"),
  NE = c("Maranhão","Piauí","Ceará","Rio Grande do Norte","Paraíba","Pernambuco","Alagoas","Sergipe","Bahia"),
  SE = c("Minas Gerais","Espírito Santo","Rio de Janeiro","São Paulo"),
  S = c("Paraná","Santa Catarina","Rio Grande do Sul"),
  CO = c("Mato Grosso do Sul","Mato Grosso","Goiás","Distrito Federal"))
d$reg <- NA; for (r in names(sul)) d$reg[d$UF %in% sul[[r]]] <- r
stopifnot(!anyNA(d$reg))
d$est <- as.integer(d$Rede != "Municipal"); d$out <- as.integer(d$Tipo %in% 2); d$mix <- as.integer(d$Tipo %in% 3)
for (r in c("N","NE","S","CO")) d[[paste0("r", r)]] <- as.integer(d$reg == r)
hom <- as.character(read.csv(HOM)$codigo_ibge)
u   <- d[!duplicated(d$escola), ]                               # one response per school
val <- u[is.na(u$Tipo), ]                                       # unknown fleet type: independent validation sample
fr  <- u[!is.na(u$Tipo) & !(u$Mun %in% hom), ]                  # known fleet type and unique municipality name
fr$g <- factor(fr$Tipo, 1:3, c("Own", "Outsourced", "Mixed"))
salva(data.frame(etapa = c("Respostas","Escolas unicas","Frota desconhecida","Frota conhecida","Frota, nome unico",
      "Own","Outsourced","Mixed"),
      n = c(nrow(d), nrow(u), nrow(val), sum(!is.na(u$Tipo)), nrow(fr), table(fr$g)),
      municipios = c(sapply(list(d,u,val,u[!is.na(u$Tipo),],fr), function(z) length(unique(z$Mun))),
                     tapply(fr$Mun, fr$g, function(z) length(unique(z))))), "01_amostra")
desc <- do.call(rbind, lapply(c(qual, imp), function(q) data.frame(item = q, media = mean(fr[[q]]), dp = sd(fr[[q]]),
      Own = mean(fr[[q]][fr$g=="Own"]), Outsourced = mean(fr[[q]][fr$g=="Outsourced"]), Mixed = mean(fr[[q]][fr$g=="Mixed"]),
      frota_desconhecida = mean(val[[q]]), SMD = (mean(fr[[q]]) - mean(val[[q]])) / sd(u[[q]]))))
salva(desc, "02_descritivas")

# ---------- 2. Models -----------------------------------------------
p <- function(...) paste(..., sep = "\n")
VEI <- "VEI =~ Q7+Q8+Q9+Q10+Q11"; MOT <- "MOT =~ Q6+Q12+Q13+Q14"; MAN <- "MAN =~ Q15+Q16+Q17+Q18+Q19+Q24"
LOG <- "LOG =~ Q20+Q21+Q22+Q23"; IMP <- "IMP =~ Q29+Q30+Q31+Q32+Q33+Q34+Q35"; rs <- "Q29 ~~ Q34"
M4 <- p("OPE =~ Q6+Q7+Q8+Q9+Q10+Q11+Q12+Q13+Q14", MAN, LOG, IMP, rs)
M5 <- p(VEI, MOT, MAN, LOG, IMP, rs)
M7 <- p(VEI, MOT, "PLA =~ Q15+Q16+Q24", "PAR =~ Q17+Q18+Q19", LOG, "IRE =~ Q30+Q31+Q32+Q33", "IDE =~ Q29+Q34+Q35")
S5 <- p(M5, "VEI ~ MAN\nMOT ~ MAN\nLOG ~ MAN\nIMP ~ MAN\nVEI ~~ MOT + LOG\nMOT ~~ LOG\nIMP ~~ 0*VEI + 0*MOT + 0*LOG")
it <- setdiff(c(qual, imp), c("Q25","Q26","Q27"))
aj <- function(m, x, clu = TRUE, ...) suppressWarnings(if (clu)
  sem(m, x, ordered = it, estimator = "WLSMV", cluster = "Mun", std.lv = TRUE, ...) else
  sem(m, x, ordered = it, estimator = "WLSMV", std.lv = TRUE, ...))
ind <- c("chisq.scaled","df","cfi.scaled","tli.scaled","rmsea.scaled","rmsea.ci.lower.scaled","rmsea.ci.upper.scaled","srmr")
fi <- function(f, nome) data.frame(modelo = nome, t(as.numeric(fitMeasures(f, ind))) |> as.data.frame() |> setNames(ind))

tabfit <- list(); F5 <- list()
for (a in c("val","fr")) for (m in c("M4","M5","M7")) for (cl in c(FALSE, TRUE)) {
  f <- aj(get(m), get(a), cl); tabfit[[length(tabfit)+1]] <- cbind(amostra = a, cluster = cl, fi(f, m))
  if (m == "M5" && cl) F5[[a]] <- f }
salva(do.call(rbind, tabfit), "03_ajuste")
med <- do.call(rbind, lapply(names(F5), function(a) { s <- standardizedSolution(F5[[a]]); s <- s[s$op=="=~",]
  cbind(amostra = a, s[, c("lhs","rhs","est.std","se")]) })); salva(med, "04_cargas")
rel <- do.call(rbind, lapply(names(F5), function(a) { R <- lavInspect(F5[[a]], "cor.lv"); s <- med[med$amostra==a,]
  do.call(rbind, lapply(rownames(R), function(k) { l <- s$est.std[s$lhs==k]
    data.frame(amostra=a, fator=k, CR=sum(l)^2/(sum(l)^2+sum(1-l^2)), AVE=mean(l^2), raizAVE=sqrt(mean(l^2)), t(unclass(R[k,]))) })) }))
salva(rel, "05_confiabilidade")
htmt <- function(f) { R <- abs(lavInspect(f, "sampstat")$cov); L <- lavInspect(f, "std")$lambda; fs <- colnames(L)
  I <- lapply(fs, function(k) rownames(L)[L[,k]!=0]); H <- sapply(seq_along(fs), function(i) sapply(seq_along(fs), function(j) {
    if (i==j) return(NA); w <- function(z) { r <- R[z,z]; mean(r[lower.tri(r)]) }; mean(R[I[[i]],I[[j]]]) / sqrt(w(I[[i]])*w(I[[j]])) }))
  data.frame(fator = fs, setNames(as.data.frame(H), fs)) }
salva(cbind(amostra = rep(c("val","fr"), each = 5), rbind(htmt(F5$val), htmt(F5$fr))), "06_HTMT")

# ---------- 3. Structural paths ----------------------------------
cam <- function(f, nome) { s <- standardizedSolution(f); s <- s[s$op=="~",]; r <- lavInspect(f, "r2")
  data.frame(modelo = nome, destino = s$lhs, grupo = if (is.null(s$group)) 1 else s$group, beta = s$est.std, se = s$se, li = s$ci.lower, ls = s$ci.upper, p = s$pvalue,
             R2 = if (is.list(r)) mapply(function(k,g) r[[g]][k], s$lhs, s$group) else r[s$lhs]) }
gl <- c("Own","Outsourced","Mixed"); eq <- c("thresholds","loadings","intercepts")
mg <- aj(S5, fr, group = "g", group.label = gl, group.equal = eq)
salva(rbind(cam(aj(S5, val), "val"), cam(aj(S5, fr), "fr"), cam(mg, "por frota")), "07_caminhos")
pt <- parTable(mg); w <- pt[pt$op=="~" & pt$rhs=="MAN",]
salva(do.call(rbind, lapply(c("VEI","MOT","LOG","IMP"), function(k) { q <- w$plabel[w$lhs==k]
  t <- lavTestWald(mg, paste0(q[1],"==",q[2],"\n",q[1],"==",q[3])); data.frame(destino=k, W=t$stat, gl=t$df, p=t$p.value) })), "08_wald")

# ---------- 4. Invariance -------------------------------------------
inv <- list(configural = character(), limiares = eq[1], cargas = eq[1:2], interceptos = eq)
salva(do.call(rbind, lapply(names(inv), function(k) fi(aj(M5, fr, group = "g", group.label = gl, group.equal = inv[[k]]), k))), "09_invariancia")

# ---------- 5. Differences between fleet arrangements -------------------------------
f5 <- c("VEI","MOT","MAN","LOG","IMP"); f7 <- c("VEI","MOT","PLA","PAR","LOG","IRE","IDE")
aju <- "out + mix + est + rN + rNE + rS + rCO"
dif <- function(m, ff, cov, x, nome) { f <- aj(p(m, paste(ff, "~", cov, collapse = "\n")), x)
  s <- standardizedSolution(f, type = "std.lv"); s <- s[s$op=="~" & s$rhs %in% c("out","mix"),]
  data.frame(modelo = nome, n = nobs(f), fator = s$lhs, contraste = s$rhs, dif = s$est.std, se = s$se, li = s$ci.lower, ls = s$ci.upper,
             p = s$pvalue, p_holm = p.adjust(s$pvalue, "holm")) }
reta <- apply(fr[qual], 1, function(z) length(unique(z)) == 1); maior <- names(which.max(table(fr$Mun)))
salva(rbind(dif(M5, f5, "out + mix", fr, "sem ajuste"), dif(M5, f5, aju, fr, "ajustado"),
  dif(M7, f7, aju, fr, "ajustado, 7 fatores"), dif(M5, f5, aju, fr[!reta,], "ajustado, sem respostas uniformes"),
  dif(M5, f5, aju, fr[fr$Mun != maior,], "ajustado, sem o maior municipio"),
  dif(M5, f5, aju, d[!is.na(d$Tipo),], "ajustado, 4910 originais")), "10_diferencas_frota")

# ---------- 6. Ratings by OTHER principals in the municipality -----------
esc <- function(x) { x$VEIm <- rowMeans(x[paste0("Q",7:11)]); x$MOTm <- rowMeans(x[paste0("Q",c(6,12:14))])
  x$MANm <- rowMeans(x[paste0("Q",c(15:19,24))]); x$LOGm <- rowMeans(x[paste0("Q",20:23)]); x$IMPm <- rowMeans(x[imp]); x }
# between-municipality variance/covariance components (ANOVA estimator)
comp <- function(a, b, g) { n <- tabulate(g <- as.integer(factor(g))); N <- length(a); G <- length(n); n0 <- (N - sum(n^2)/N)/(G-1)
  ma <- rowsum(a,g)/n; mb <- rowsum(b,g)/n
  msb <- sum(n*(ma-mean(a))*(mb-mean(b)))/(G-1); msw <- sum((a-ma[g])*(b-mb[g]))/(N-G); c(entre=(msb-msw)/n0, dentro=msw) }
icc <- function(y, g) { v <- comp(y,y,g); unname(v[1]/sum(v)) }
rbt <- function(x, k) comp(x[[k]],x$MANm,x$Mun)[[1]] / sqrt(comp(x[[k]],x[[k]],x$Mun)[[1]]*comp(x$MANm,x$MANm,x$Mun)[[1]])
rwt <- function(x, k) comp(x[[k]],x$MANm,x$Mun)[[2]] / sqrt(comp(x[[k]],x[[k]],x$Mun)[[2]]*comp(x$MANm,x$MANm,x$Mun)[[2]])
ue <- esc(u); set.seed(2026); B <- 1000
cruz <- function(x, nome) { x <- x[ave(rep(1,nrow(x)), x$Mun, FUN = sum) >= 2,]; n <- ave(rep(1,nrow(x)), x$Mun, FUN = sum)
  o <- (ave(x$MANm, x$Mun, FUN = sum) - x$MANm)/(n-1); g <- as.integer(factor(x$Mun)); G <- max(g)
  cw <- function(a,b,w) cov.wt(cbind(a,b), w, cor = TRUE)$cor[1,2]
  Wb <- replicate(B, tabulate(sample.int(G, G, TRUE), G)[g])
  do.call(rbind, lapply(c("VEIm","MOTm","LOGm","IMPm"), function(k) { b <- apply(Wb, 2, function(w) cw(x[[k]], o, w))
    data.frame(amostra=nome, n=nrow(x), municipios=G, resultado=k, r_mesmo=cor(x[[k]],x$MANm), r_outros=cor(x[[k]],o), li=quantile(b,.025), ls=quantile(b,.975)) })) }
frm <- ue$escola %in% fr$escola
salva(rbind(cruz(ue,"todas"), cruz(ue[is.na(ue$Tipo),],"val"), cruz(ue[frm,],"fr")), "11_outros_diretores")
salva(do.call(rbind, lapply(c("VEIm","MOTm","LOGm","IMPm"), function(k) data.frame(resultado=k,
  r_entre_municipios=rbt(ue,k), r_dentro=rwt(ue,k)))), "12b_correlacao_por_nivel")
salva(data.frame(escala = c("VEIm","MOTm","MANm","LOGm","IMPm"),
  ICC = sapply(c("VEIm","MOTm","MANm","LOGm","IMPm"), function(k) icc(ue[[k]], ue$Mun))), "12_ICC")

# ---------- 7. Own fleet vs contracted companies, same principal ---------------
par <- function(x, nome) { z <- x$Q25 - x$Q26; s <- rowsum(cbind(z,1), x$Mun); b <- replicate(4000, { i <- sample.int(nrow(s), nrow(s), TRUE); sum(s[i,1])/sum(s[i,2]) })
  data.frame(grupo=nome, n=nrow(x), propria=mean(x$Q25), empresas=mean(x$Q26), dif=mean(z), li=quantile(b,.025), ls=quantile(b,.975), prop_maior=mean(z>0), igual=mean(z==0), emp_maior=mean(z<0)) }
mx <- fr[fr$g=="Mixed",]
salva(rbind(par(mx,"Mista"), par(mx[mx$Mun!=maior,],"Mista sem o maior municipio")), "13_pareado")
sink(file.path(OUT, "sessao.txt")); print(sessionInfo()); sink()
