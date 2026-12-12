# ============================================================
# LIVE DEMO - the same code as on the slides, in the same order
# Run a line: put the cursor on it and press Ctrl + Enter
# The results appear in the Console (bottom left), plots in Plots (bottom right)
# ============================================================

# ---- Slide 6: Steps 1-2 - Is the data good enough? ----
library(psych)
survey <- read.csv("data/customer_survey.csv")   # load the survey
items  <- survey[, 1:12]                          # keep the 12 questions
dim(items)                                        # how many customers and questions?
sum(is.na(items))                                 # how many missing answers?
KMO(items)$MSA                                    # suitability (rule of thumb: > 0.6)
cortest.bartlett(cor(items), n = nrow(items))$p.value   # Bartlett's test

# ---- Slide 7: Step 3 - How many themes? ----
set.seed(1)
pa <- fa.parallel(items, fa = "fa")               # draws the plot: our data vs. random data

# ---- Slide 8: Steps 4-5 - Find and name the themes ----
fit <- fa(items, nfactors = 3, rotate = "oblimin", fm = "ml")   # find 3 themes
print(fit$loadings, cutoff = 0.3, sort = TRUE)    # which question belongs to which theme
fa.diagram(fit)                                   # simple picture of the themes

# ---- Slide 9: Step 6 - Which theme matters most? ----
# Helper: one score per customer for each theme, with readable names
theme_scores <- function(fit) {
  L <- unclass(fit$loadings)
  markers <- c(Product = "quality", Service = "support", Price = "price_fair")
  scores <- as.data.frame(fit$scores)
  names(scores) <- names(markers)[apply(abs(L[markers, names(scores)]), 2, which.max)]
  scores
}
scores <- theme_scores(fit)        # 3 scores per customer: Product, Service, Price
model  <- lm(survey$satisfaction ~ Product + Service + Price, data = scores)
round(coef(model), 2)              # Service has the biggest number

# ---- Only if someone asks: robustness check (same themes with other methods?) ----
fit_pa   <- fa(items, nfactors = 3, rotate = "oblimin", fm = "pa")
fit_poly <- fa(items, nfactors = 3, rotate = "oblimin", cor = "poly")
round(factor.congruence(fit, fit_pa), 2)     # 1 = identical theme
round(factor.congruence(fit, fit_poly), 2)
