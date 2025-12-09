## =====================================================================
## B CSOPORT – 1. FELADAT MEGOLDÁSA (ULTRA RÉSZLETESEN KOMMENTELVE)
## =====================================================================

## 1) x tartomány létrehozása
x <- seq(0, 4*pi, length.out = 500)
# seq() → egyenletes lépésközű vektor
# length.out = 500 → 500 ponton számoljuk ki a függvényt (simább görbe)

## 2) Függvény-transzformációk definíciója
f1 <- cos(x)                 # alapfüggvény
f2 <- cos(2*x)               # vízszintes skálázás (összenyomás)
f3 <- 2*cos(2*x)             # függőleges nyújtás
f4 <- 2*cos(2*x) - 1         # végső eltolás lefelé 1 egységgel

## 3) Fő ábra – első függvény kirajzolása
plot(
  x, f1,

  type="l",      # "l" = line → vonalas grafikon (alapértelmezett: pontok lennének)
  col="red",     # col = szín (szöveges név / hex kód)
  lwd=2,         # lwd = line width → vonalvastagság (2 = vastagabb vonal)
  
  ylim=c(-3,3),  # y tengely tartományának beállítása, hogy minden függvény beleférjen

  xlab="x",      # x tengely felirata
  ylab="f(x)",   # y tengely felirata
  main="Függvénytranszformáció 4 lépésben"  # ábra címe
)

## 4) Második függvény rárajzolása
lines(
  x, f2,

  col="blue",    # új szín
  lwd=2,         # vonalvastagság
  lty=2          # linetype:
                 # lty=1 → folytonos vonal
                 # lty=2 → szaggatott
                 # lty=3 → pont-vonal
                 # lty=4 → pontozott
)

## 5) Harmadik függvény rárajzolása markerrel együtt
lines(
  x, f3,
  col="green",
  lwd=2
)

## Markerek elhelyezése minden 20. pontban
points(
  x[seq(1,500,20)],     # pontok x-koordinátái
  f3[seq(1,500,20)],    # pontok y-koordinátái

  pch=16,               # "plot character" → marker típusa:
                        # pch=16 = teli kör
                        # pch=1 = üres kör
                        # pch=15 = négyzet
                        # pch=17 = háromszög
                        # pch=19 = vastag teli kör (népszerű)
  
  col="green"           # marker színe
)

## 6) Negyedik (végső) függvény rárajzolása
lines(
  x, f4,
  col="purple",
  lwd=3,        # vastag vonal
  lty=3         # pont-vonal típus
)

## 7) Jelmagyarázat
legend(
  "bottomleft",   # pozíció (más opciók: "topright", "topleft", "bottomright")

  legend=c(
    "cos(x)",
    "cos(2x)",
    "2*cos(2x)  (markerrel)",
    "2*cos(2x) - 1"
  ),              # soronként megjelenő szövegek

  col=c("red","blue","green","purple"),  # vonalak színei
  lwd=3,                                  # mindegyikhez vonalvastagság
  lty=c(1,2,1,3),                         # vonaltípusok minden elemhez külön

  pch=c(NA, NA, 16, NA)                   # marker típusa (NA = nincs)
)

## =====================================================================
## B CSOPORT – 2. FELADAT MEGOLDÁSA (MINDEN PARAMÉTER KOMMENTELVE)
## =====================================================================

set.seed(123)
# set.seed(): garantálja, hogy mindig ugyanazt az eredményt kapod → ZH-ban fontos

## --- Kockadobások generálása ---
k1 <- round(runif(200, 1, 6))
k2 <- round(runif(200, 1, 6))

# runif(n, min, max): egyenletes eloszlású számokat generál
# round(): kerekít → mert a runif folytonos, nekünk 1..6 egész kell

df <- data.frame(k1, k2)
# data.frame: táblázatos adatstruktúra (mint Excel)

## Összeg és abszolút különbség
df$s <- df$k1 + df$k2
df$m <- abs(df$k1 - df$k2)

## -----------------------------
## 1) Hisztogram s-ről
## -----------------------------
hist(
  df$s,
  main="s hisztogram",    # ábra címe
  col="skyblue",          # oszlopok színe
  xlab="s",               # tengely felirat
  ylab="Gyakoriság"
)

## -----------------------------
## 2) Relatív gyakoriság hisztogram
## -----------------------------
hist(
  df$s,
  prob=TRUE,              # prob=TRUE → relatív gyakoriság hisztogram
  col="orange",
  main="Relatív gyakoriságú hisztogram",
  xlab="s"
)

## Empirikus sűrűség rárajzolása
lines(
  density(df$s),          # density() → simított sűrűségfüggvény becslés
  col="red",
  lwd=3
)

## -----------------------------
## 3) Faktorrá alakítás
## -----------------------------
df$s <- as.factor(df$s)
df$m <- as.factor(df$m)
# as.factor(): kategóriává alakítja → khi-négyzet próbához kötelező

## -----------------------------
## 4) Gyakorisági mátrix
## -----------------------------
tbl <- table(df$s, df$m)
tbl
# table(): kontingenciatábla (2D gyakorisági mátrix)

## -----------------------------
## 5) Khi-négyzet próba
## -----------------------------
chisq.test(tbl)

# chisq.test():
# H0: a két változó független
# Ha p < 0.05 akkor elutasítjuk → nem függetlenek

## =====================================================================
## B CSOPORT – 3. FELADAT MEGOLDÁSA (RÉSZLETES PARAMÉTER-MAGYARÁZATTAL)
## =====================================================================

## --- Adatok beolvasása ---
df <- read.table("adat3B.txt", header=TRUE)
# read.table(): adat beolvasása szöveges fájlból
# header=TRUE → az első sor oszlopneveket tartalmaz

## --- Adatpontok kirajzolása ---
plot(
  df$x, df$y,

  pch=16,        # marker típusa → 16 = teli kör
  col="blue",
  main="Adatpontok és regressziók",
  xlab="x",
  ylab="y"
)

## -----------------------------
## 1. regresszió: y = a*x + b
## -----------------------------
mod1 <- lm(y ~ x, data=df)
# lm() = linear model (lineáris regresszió)

abline(mod1,
       col="red",
       lwd=2)
# abline(model): regressziós egyenes kirajzolása

## -----------------------------
## 2. regresszió: y = a*x + b*x^2 + c
## -----------------------------
mod2 <- lm(y ~ x + I(x^2), data=df)
# I() → "as is": így tudjuk használni x² tagot

curve(
  predict(mod2, newdata=data.frame(x=x)),
  add=TRUE,
  col="green",
  lwd=2
)
# curve(): tetszőleges függvény kirajzolása
# predict(): mod2 által becsült értékek

## -----------------------------
## Residualok ábrázolása
## -----------------------------
plot(
  df$x, residuals(mod2),
  pch=16,
  col="purple",
  main="Residualok – 2. modell",
  xlab="x",
  ylab="Residual"
)

## -----------------------------
## Reziduumok, szignifikancia vizsgálat
## -----------------------------
summary(mod2)
# summary(): tartalmazza:
# - becsült paramétereket
# - standard hibát
# - t-statisztikát
# - p értéket (Pr(>|t|))
# Ha p > 0.1 → nem szignifikáns (elhagyható)

## -----------------------------
## 3. modell – elhagyjuk a gyenge tagot
## -----------------------------
mod3 <- lm(y ~ x, data=df)

plot(df$x, df$y,
     pch=16, col="blue",
     main="3. modell")

curve(
  predict(mod3, newdata=data.frame(x=x)),
  col="darkgreen",
  lwd=2,
  add=TRUE
)

## -----------------------------
## ANOVA összehasonlítás
## -----------------------------
anova(mod1, mod2)
anova(mod2, mod3)

# anova(model1, model2):
# összehasonlítja a két modellt
# ha p < 0.05 → a bonyolultabb modell szignifikánsan jobb
