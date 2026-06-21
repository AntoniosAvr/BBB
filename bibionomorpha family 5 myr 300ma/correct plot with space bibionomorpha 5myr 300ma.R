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

family_dir <- "bibionomorpha family 5 myr 300ma"

# ----------------------------
# spacing factor (KEY CHANGE)
# ----------------------------
dy <- 2  # increase this if you want even more space

ypos <- seq_along(taxa) * dy

# Create empty plot
divDyn::tsplot(
  stages,
  shading = "system",
  boxes = "sys",
  boxes.col = "systemCol",
  ylab = "",
  ylim = c(0, max(ypos) + 1),
  xlim = c(300, 0)
)

# ----------------------------
# Plot order (y = ypos[1])
# ----------------------------

order_file <- "Diptera_mcmc_2134_f0.95_qvar.log"
mcmc_obj <- as.mcmc(read.table(order_file, header = TRUE))
hpd <- HPDinterval(mcmc_obj)["root_est", ]

lines(
  x = c(hpd["lower"], hpd["upper"]),
  y = c(ypos[1], ypos[1]),
  lwd = 5,
  col = "#FF7F0E"
)

points(
  median(mcmc_obj[, "root_est"]),
  ypos[1],
  pch = 18,
  cex = 1.5
)

# ----------------------------
# Plot families (shifted y)
# ----------------------------

for(i in 2:length(taxa)) {
  
  family <- taxa[i]
  
  file <- file.path(
    family_dir,
    paste0(family, "_mcmc_9145_f0.95_qvar.log")
  )
  
  if(file.exists(file)) {
    
    mcmc_obj <- as.mcmc(read.table(file, header = TRUE))
    hpd <- HPDinterval(mcmc_obj)["root_est", ]
    
    lines(
      x = c(hpd["lower"], hpd["upper"]),
      y = c(ypos[i], ypos[i]),
      lwd = 5,
      col = "#0051ff80"
    )
    
    points(
      median(mcmc_obj[, "root_est"]),
      ypos[i],
      pch = 18,
      cex = 1.5
    )
    
  } else {
    warning(paste("File not found:", file))
  }
}

# ----------------------------
# Axis labels (use new positions)
# ----------------------------

axis(
  2,
  at = ypos,
  labels = taxa,
  las = 1,
  tick = FALSE
)