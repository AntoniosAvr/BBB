setwd("C:/Users/tonya/rootBBB")

library(coda)
library(divDyn)

data(stages, package = "divDyn")

# Family + genera to plot
taxa <- c(
  "Bibionidae",
  "Bibio",
  "Penthetria",
  "Bibiodes",
  "Burmahesperinus",
  "Cascoplecia",
  "Cretobibio",
  "Cretpenthetria",
  "Dilophus",
  "Lichnoplecia",
  "Plecia",
  "Protodilophus",
  "Protopenthetria"
)

# Folder containing 5 Myr genus files
genus_dir <- "bibionidae genera 5 myr 300ma"

# Create empty plot
divDyn::tsplot(
  stages,
  shading = "system",
  boxes = "sys",
  boxes.col = "systemCol",
  ylab = "",
  ylim = c(0, length(taxa) + 1),
  xlim = c(300, 0)
)

# Plot family first
family_file <- "Bibionidae_mcmc_9145_f0.95_qvar.log"

mcmc_obj <- as.mcmc(read.table(family_file, header = TRUE))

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

# Plot genera
for(i in 2:length(taxa)) {
  
  genus <- taxa[i]
  
  file <- file.path(
    genus_dir,
    paste0(genus, "_mcmc_3997_f0.95_qvar.log")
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