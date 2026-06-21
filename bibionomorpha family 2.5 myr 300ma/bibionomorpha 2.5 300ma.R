setwd("C:/Users/tonya/rootBBB")

library(coda)
library(divDyn)

data(stages, package = "divDyn")

# Order + families to plot
taxa <- c(
  "Diptera",
  "Bibionidae",
  "Cecidomyiidae",
  "Keroplatidae",
  "Mycetophilidae",
  "Sciaridae",
  "Anisopodidae",
  "Ditomyiidae",
  "Bolitophilidae",
  "Diadocidiidae",
  "Archizelmiridae",
  "Pleciofungivoridae",
  "Antefungivoridae",
  "Procramptonomyiidae",
  "Protorhyphidae",
  "Paraxymyiidae",
  "Siberhyphidae",
  "Heterorhyphidae",
  "Crosaphididae"
)

# Folder containing family files
family_dir <- "bibionomorpha family 2.5 myr 300ma"

# Create empty plot
divDyn::tsplot(
  stages,
  shading = "system",
  boxes = "sys",
  boxes.col = "systemCol",
  ylab = "",
  ylim = c(0, length(taxa) + 4),
  xlim = c(300, 0)
)

# Plot order first
order_file <- "Diptera_mcmc_2134_f0.95_qvar.log"

mcmc_obj <- as.mcmc(read.table(order_file, header = TRUE))

hpd <- HPDinterval(mcmc_obj)["root_est", ]

lines(
  x = c(hpd["lower"], hpd["upper"]),
  y = c(1, 1),
  lwd = 5,
  col = "#FF7F0E"
)

points(
  median(mcmc_obj[, "root_est"]),
  1,
  pch = 18,
  cex = 1.5
)

# Plot families
for(i in 2:length(taxa)) {
  
  family <- taxa[i]
  
  file <- file.path(
    family_dir,
    paste0(family, "_mcmc_1575_f0.95_qvar.log")
  )
  
  if(file.exists(file)) {
    
    mcmc_obj <- as.mcmc(read.table(file, header = TRUE))
    
    hpd <- HPDinterval(mcmc_obj)["root_est", ]
    
    lines(
      x = c(hpd["lower"], hpd["upper"]),
      y = c(i, i),
      lwd = 5,
      col = "#0051ff80"
    )
    
    points(
      median(mcmc_obj[, "root_est"]),
      i,
      pch = 18,
      cex = 1.5
    )
    
  } else {
    
    warning(paste("File not found:", file))
    
  }
}

# Add labels
axis(
  2,
  at = seq_along(taxa),
  labels = taxa,
  las = 1,
  tick = FALSE
)