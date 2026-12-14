setwd("C:/Users/csiko/Egyetem/5. félév/Többvált")

##A gyakorlat során az alábbi csomagokat fogjuk használni:
install.packages("AHPWR")
library(AHPWR)
install.packages("readxl")
library(readxl)

#--------------------------------------------------------------------------------------
#Saját függvények

#Nem teljesen kitöltött PCM-ből legnagyobb sajátérték (inkonzisztencia) optimalizálásával kapott teljes mátrixot meghatározó függvény
EM_completion <- function(M,print_=FALSE) {
  
  msize <- nrow(M)
  
  mis_val <- 0
  
  mis_val_row <- vector(length=msize*msize, mode = "numeric")
  mis_val_col <- vector(length=msize*msize, mode = "numeric")
  
  for (i in 1:(msize-1))
  {
    for (j in (i+1):msize)
    {
      if (is.na(M[i,j]))
      {
        mis_val <- mis_val + 1
        mis_val_row[mis_val] <- i
        mis_val_col[mis_val] <- j
        
        #kezdeti érték
        M[i,j] <- 1
      }
      M[j,i] <- 1 / M[i,j]
    }
  }
  
  stop_crit <- TRUE
  stop_tol <- 1/1000
  
  
  itermax <- 20
  
  results <- matrix(nrow=itermax,ncol=mis_val)
  
  iter_i <-0
  
  mis_val_init <- sign(1:mis_val)
  mis_val_act <- sign(1:mis_val)
  
  while (stop_crit)
    
  {
    
    iter_i <- iter_i+1
    
    for (mis_i in 1:mis_val)
    {
      
      eigenmaxfun <- function(x){
        
        
        M[mis_val_row[mis_i],mis_val_col[mis_i]] <- x
        M[mis_val_col[mis_i],mis_val_row[mis_i]] <- 1 / x
        
        Meigengreal <- Re(eigen(M)$values)
        Neigenmax <- which(Re(eigen(M)$values)>=msize-stop_tol/2)
        
        return(max(as.numeric(Meigengreal[Neigenmax])))
        
      }
      
      optimize(eigenmaxfun,c(1/9,9),tol=stop_tol/10) -> Optim_eigen
      
      M[mis_val_row[mis_i],mis_val_col[mis_i]] <- Optim_eigen$minimum
      M[mis_val_col[mis_i],mis_val_row[mis_i]] <- 1 / Optim_eigen$minimum
      
      mis_val_act[mis_i] <- Optim_eigen$minimum
      
      results[min(iter_i,itermax),mis_i] <- Optim_eigen$minimum
      
    }
    
    if (sqrt(max((mis_val_init-mis_val_act)^2)) < stop_tol) {stop_crit <- FALSE}
    mis_val_init <- mis_val_act
    
    
  }
  
  if (print_){
    print(results)
    print(c("iter_i ",iter_i))
  }
  
  
  return(M)
  
}



#Nem teljesen kitöltött PCM-ből LLSM módszerrel számolt súlyvektort meghatározó függvény
LLSM_completion <- function(M, print_ = FALSE) {
  
  msize <- nrow(M)
  
  #Mátrixméret ellenőrzése
  if (nrow(M) != ncol(M)) {
    stop("M négyzetes mátrix kell legyen!")
  }
  
  #Az ismert és a hiányzó elemek detektálása
  known <- which(upper.tri(M) & !is.na(M), arr.ind = TRUE)
  missing <- which(upper.tri(M) & is.na(M), arr.ind = TRUE)
  
  
  A <- matrix(0, nrow = nrow(known), ncol = msize)
  b <- numeric(nrow(known))
  
  for (k in seq_len(nrow(known))) {
    
    i <- known[k, 1]
    j <- known[k, 2]
    
    A[k, i] <- 1
    A[k, j] <- -1
    
    b[k] <- log(M[i, j])
  }
  
  #Normalizálás: logaritmikus súlyok összege = 0
  A <- rbind(A, rep(1, msize))
  b <- c(b, 0)
  
  #Ellenőrizzük, hogy a reprezentáló gráf összefüggő-e
  if (qr(A)$rank < msize) {
    stop("A reprezentáló gráf nem összefüggő")
  }
  
  #LLSM feladat megoldása
  log_w <- qr.solve(A, b)
  
  #Súlyok kiszámítása
  w <- exp(log_w)
  w <- w / sum(w)
  
  #A hiányzó összehasonlítások beírása
  for (k in seq_len(nrow(missing))) {
    
    i <- missing[k, 1]
    j <- missing[k, 2]
    
    M[i, j] <- w[i] / w[j]
  }
  
  #Reciprocitás
  M[lower.tri(M)] <- 1 / t(M)[lower.tri(M)]
  
  diag(M) <- 1
  
  if (print_) {
    
    #print("Logarithmic system of equations: A")
    #print(A)
    #print("Logarithmic system of equations: lhs")
    #print(b)
    
    print("LLSM súlyvektor:")
    print(w)
    
    print("A kiegészített elemek:")
    print(M[missing])
  }
  
  return(M)
}
#-------------------------------------------------------------------------------------------------------


#Egy építkezési példa az AHPWR package-ből
#Probléma: két pontot egy híddal vagy egy alagúttal érdemesebb-e összekötni?

#Szempontok
x = c("life cycle", "maint cost", "env impact", "const cost") #life cycle, maintenance cost, environmental impact, construction cost

#Alternatívák
alternatives = c("Bridge", "Tunnel")

#Cél
goal = "Goal"

#Nevek összefűzése
names = c(goal, x, alternatives)

#A szempontok és alternatívák meghatározását követően létrehozható a szempontfa
p=flow_chart(names, c=4, a=2)
p+ggplot2::labs(title = "Hierarchy", x="", y="")+ggplot2::theme_void()

#Súlyok - a package a holisztikus súlyok módszerét alkalmazza
#Minden szemponthoz rendelünk egy súlyt (az i. szemponthoz w_i-t),
#majd a_{ij} = w_i - w_j + 1 módon határozzuk meg a mátrix elemeit (ha w_i>w_j)

y = c(2,5,2,3) 

#Ehhez tudunk PCM-et rendelni
m1 = matrix_ahp(x,y)
m1

#Hozzárendelt nevek megfeleltetése
names(y) = x

#Összegző táblázat
table=tabela_holistica(pesos=y)
table

#Az első sor mutatja a az egyes szempontok súlyát,
#az utolsó a mátrixból számolt súlyvektort (sajátvektor módszer esetén) és a kapcsolódó Consistency Ratio értéket.
#Ezek között a kapcsolódó PCM látható.

#Konzisztencia mutatók
CI(m1)
CR(m1)

#Alternatívák értékelése az egyes szempontok szerint

#Life cycle
x = c("Bridge", "Tunnel") 
y = c(1,3) 
m2 = matrix_ahp(x,y)
m2


names(y) = x
table=tabela_holistica(pesos=y)
table

#Maintenance cost
x = c("Bridge", "Tunnel") 
y = c(1,4) 
m3 = matrix_ahp(x,y)
m3

names(y) = x
table=tabela_holistica(pesos=y)
table

#Environmental impact
x = c("Bridge", "Tunnel")
y = c(1,2)
m4 = matrix_ahp(x,y)
m4

names(y) = x
table=tabela_holistica(pesos=y)
table

#Construction cost
x = c("Bridge", "Tunnel")
y = c(5,3) 
m5 = matrix_ahp(x,y)
m5

names(y) = x
table=tabela_holistica(pesos=y)
table

#Súlyvektorok meghatározása
lista = list(m1, m2, m3, m4, m5)
calcula_prioridades(lista)

#Végső pontszámok és az egyes szempontok hozzájárulása ehhez
table1 = ahp_geral(lista)
table1

#Százalékos megjelenítés
transforma_tabela(table1)

#A package-be beépített formázások
formata_tabela(table1)
formata_tabela(table1, cores = "GRAY")
formata_tabela(table1, cores = "WHITE")

#Amennyiben alszempontok is vannak a hierarchiában,
#akkor a mátrixok sorrendjének az 1. főszempont, majd alszempontjai, 2. főszempont, majd alszempontjai, stb. logikát kell követnie
#Ekkor az ahp_geral függvény helyett az ahp_s az, ami használandó!
#----------------------------------------------------------------------------------------------------
#Nem teljesen kitöltött PCM-ek

PCM <- matrix(NA,ncol=4,nrow=4)

#Főátló
PCM[1,1] <- 1
PCM[2,2] <- 1
PCM[3,3] <- 1
PCM[4,4] <- 1

#Beírjuk az ismert elemeket
PCM[1,2] <- 2
PCM[2,1] <- 1/2
PCM[2,3] <- 3
PCM[3,2] <- 1/3

PCM[1,4] <- 1
PCM[4,1] <- 1

PCM

EM_completion(PCM) #Itt most konzisztens módon ki lehet tölteni a mátrixot

eigen(EM_completion(PCM))

PCM[2,4] <- 2
PCM[4,2] <- 1/1

PCM

EM_completion(PCM) #Itt már nem lehet konzisztens módon kitölteni
eigen(EM_completion(PCM))

#Az EM_completion() függvény igazából csak a felső háromszögmátrix elemeit tekinti

PCM <- matrix(NA,ncol=4,nrow=4)

PCM[1,1] <- 1
PCM[2,2] <- 1
PCM[3,3] <- 1
PCM[4,4] <- 1

PCM[1,2] <- 2
PCM[2,3] <- 3

PCM[1,4] <- 1

EM_completion(PCM)

#Ha részletesebb outputot szeretnénk, akkor van egy print argumentum is:

EM_completion(PCM, print=TRUE)
#A fenti táblázatban az látszik, hogy iterációról iterációra hogyan változik a hiányzó értékek helyére írt szám.
#Az első tizenkilenc helyre az első tizenkilenc iteráció kerül. Ha 20-nál több iteráció van, akkor 20 után az utolsó sort írja felül.

#Mi a helyzet az LLSM súlyvektorral ezen mátrix esetében?
LLSM_completion(PCM)

#Ha részletesebb outputot szeretnénk, akkor van egy print argumentum is:

LLSM_completion(PCM, print = TRUE)

#------------------------------------------------------------------------------------------------------------------------
#Térképes feladat

#Értékeljük az országok területeit közvetlenül:
#a térképre ránézve, ha a 6 ország összterülete 1, akkor ebből az egyes országok mekkora részt adnak?

#Hasonlítsuk össze páronként az országok területeit!
PCM_T <- matrix(1,ncol=6,nrow=6)

#Töltsük ki a mátrixot a saját meglátásunk szerint!

#Nézzük meg a kapott súlyvektort!
eigen(PCM_T)

#Teljesen kitöltött mátrixra is használható az LLSM súlyvektor kiszámolására írt függvény
#(persze számolható normalizált mértani középként is)
LLSM_completion(PCM_T, print = TRUE)


#Hasonlítsuk össze a két módon kapott eredményeinket a valós területarányokkal!
#--------------------------------------------------------------------------------------------------------------------
#Pöttyök feladat

#Hasonlítsuk össze páronként, hogy hányszor annyi pötty van (ránézésre) az egyik körben, mint a másikban
#Töltsük ki a PCM különböző kitöltési mintázatait, és számoljunk belőle LLSM súlyvektorokat!
#Hasonlítsuk össze a különböző kitöltöttségi szintek eredményeit és a valós értékeket!

#Hasonlítsuk össze páronként az országok területeit!
PCM_P <- matrix(1,ncol=6,nrow=6)

#Töltsük ki a mátrixot a saját meglátásunk szerint!

LLSM_completion(PCM_T, print = TRUE)

#----------------------------------------------------------------------------------------------------------------
#WTA példa


#Adatok beolvasása
WTA <- read_excel(
  path = "WTA_AHP.xlsx",
  range = cell_limits(c(2, 2), c(28, 28)),
  col_names = FALSE
)

#Numerikus mátrix
mat <- as.matrix(WTA)
mode(mat) <- "numeric"

#0 értékek cseréje NA-ra
mat[mat == 0] <- NA

mat

#A győzelmi arányok módosított verziója szerepel az adatokban: az arány a mérkőzések számával korrigálva van a hatványkitevőben
#(mérkőzések száma a párban/a mintában a maximális mérkőzés száma bármely pár között) hatványkitevő alkalmazása

#LLSM és EM súlyvektorok
LLSM_completion(mat, print = TRUE)

eigen(EM_completion(mat, print = TRUE)) #Ez lassabban fut le