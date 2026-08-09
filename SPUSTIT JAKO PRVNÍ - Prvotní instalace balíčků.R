potrebne_balicky <- c("here", "sf", "tidyverse", "redist", "ggplot2")

for (balicek in potrebne_balicky) {
  if (!requireNamespace(balicek, quietly = TRUE)) {
    cat("Instaluji chybějící balíček:", balicek, "\n")
    install.packages(balicek)
  } else {
    cat("Balíček", balicek, "je již nainstalován.\n")
  }
}

cat("Všechny balíčky jsou připraveny! Můžete spustit simulace a analýzy.\n")
