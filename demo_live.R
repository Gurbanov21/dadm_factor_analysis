# ============================================================
# LIVE DEMO - the same code as on the slides, in the same order
# Run a line: put the cursor on it and press Ctrl + Enter
# The results appear in the Console (bottom left), plots in Plots (bottom right)
# ============================================================

# ---- Slide 6: Step 1-2 - Is the data suitable? ----
library(psych)
survey <- read.csv("data/customer_survey.csv")
items  <- survey[, 1:12]          # the 12 rating items
dim(items)                        # 400 customers, 12 items
sum(is.na(items))                 # no missing values

KMO(items)$MSA                    # rule of thumb: > 0.6
cortest.bartlett(cor(items), n = nrow(items))$p.value

# ---- Slide 7: Step 3 - How many factors? ----
set.seed(1)
pa <- fa.parallel(items, fa = "fa", main = "Parallel analysis")

# ---- Slide 8: Step 4 - Extract and rotate ----
fit <- fa(items, nfactors = 3, rotate = "oblimin", fm = "ml")
L <- unclass(fa.sort(fit)$loadings)       # sorted loadings
L[abs(L) < 0.3] <- NA                     # hide small loadings
print(round(L, 2), na.print = "")

# ---- Slide 9: Robustness - is ML okay for Likert items? ----
fit_pa   <- fa(items, nfactors = 3, rotate = "oblimin", fm = "pa")
fit_poly <- fa(items, nfactors = 3, rotate = "oblimin", cor = "poly")
round(factor.congruence(fit, fit_pa), 2)     # 1 = identical factor
round(factor.congruence(fit, fit_poly), 2)

# ---- Slide 10: Step 5 - Interpret and name (simple diagram) ----
fa.diagram(fit)

# ---- Slide 11: Step 6 - From factors to a decision ----
L <- unclass(fit$loadings)
markers <- c(Product = "quality", Service = "support", Price = "price_fair")
scores <- as.data.frame(fit$scores)
# name each factor after its clearest item (step 5)
colnames(scores) <- names(markers)[apply(abs(L[markers, colnames(scores)]), 2, which.max)]
model <- lm(survey$satisfaction ~ Product + Service + Price, data = scores)
res <- summary(model)$coefficients
data.frame(b = round(res[, 1], 2), p = format.pval(res[, 4], eps = 0.001, digits = 2))

# ---- Slides 14-15: Exercise solution (bfi personality data) ----
big5 <- na.omit(bfi[, 1:25])
KMO(big5)$MSA
format.pval(cortest.bartlett(cor(big5), n = nrow(big5))$p.value, eps = 0.001)
set.seed(1)
fa.parallel(big5, fa = "fa", plot = FALSE)$nfact
f5 <- fa(big5, nfactors = 5, rotate = "oblimin")
L5 <- unclass(f5$loadings)
apply(L5, 2, function(x) paste(rownames(L5)[abs(x) > 0.4], collapse = ", "))
