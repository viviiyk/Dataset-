# File path 
file <- "Protein_Supply_Quantity_Data.csv"

# Load data with safe column names
dat <- read.csv(file, check.names = TRUE, stringsAsFactors = FALSE)

# Quick peek at columns 
names(dat)

# Helper: simple statistical mode
mode_stat <- function(x){
  ux <- unique(x[!is.na(x)])
  if(length(ux) == 0) return(NA)
  ux[which.max(tabulate(match(x, ux)))]
}


# Q2 — first 5 rows of 5 concise columns
want <- c("Country", "Animal.Products", "Vegetal.Products", "Meat", "Population")
want <- want[want %in% names(dat)]
sub5 <- dat[, want, drop = FALSE]
short_names <- c(Country="Country",
                 Animal.Products="Animal",
                 Vegetal.Products="Vegetal",
                 Meat="Meat",
                 Population="Population")
names(sub5) <- unname(short_names[names(sub5)])
print(head(sub5, 5), row.names = FALSE)
# In Word under the table:
# *Animal renamed from 'Animal.Products'
# *Vegetal renamed from 'Vegetal.Products'


# Q4 — basic descriptive statistics for key measures
is_num <- sapply(dat, is.numeric)
numdat <- dat[, is_num, drop = FALSE]
desc <- data.frame(
  variable = names(numdat),
  n        = colSums(!is.na(numdat)),
  mean     = sapply(numdat, function(v) mean(v, na.rm = TRUE)),
  median   = sapply(numdat, function(v) median(v, na.rm = TRUE)),
  min      = sapply(numdat, function(v) min(v, na.rm = TRUE)),
  max      = sapply(numdat, function(v) max(v, na.rm = TRUE)),
  range    = sapply(numdat, function(v) diff(range(v, na.rm = TRUE))),
  mode     = sapply(numdat, mode_stat)
)
key <- c("Animal.Products","Vegetal.Products","Meat","Obesity","Undernourished","Population")
key <- key[key %in% desc$variable]
print(desc[match(key, desc$variable), ], row.names = FALSE)


# Q5 helper — quick contrast to pick a “surprise” sentence
if(all(c("Animal.Products","Vegetal.Products") %in% names(dat))){
  ap <- dat$Animal.Products; vp <- dat$Vegetal.Products
  cat("Animal mean =", round(mean(ap, na.rm=TRUE), 2),
      "Vegetal mean =", round(mean(vp, na.rm=TRUE), 2), "\n")
}


# Q6 — final chosen graph: average animal vs vegetal protein supply
means <- c(Animal = mean(dat$Animal.Products, na.rm = TRUE),
           Vegetal = mean(dat$Vegetal.Products, na.rm = TRUE))
op <- par(mar = c(4, 4, 3, 1))
barplot(means,
        ylab = "Average protein supply share",
        xlab = "Source",
        col  = c("gray60","gray85"),
        main = "Average animal vs vegetal protein supply")
par(op)


