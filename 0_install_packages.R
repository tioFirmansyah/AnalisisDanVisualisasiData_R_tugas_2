install_if_missing <- function(package_name) {
  if (!require(package_name, character.only = TRUE)) {
    install.packages(package_name, repos = "https://cran.rstudio.com/")
    library(package_name, character.only = TRUE)
  }
}

install_if_missing("ggplot2")
install_if_missing("dplyr")
install_if_missing("broom")
install_if_missing("ggpubr")
install_if_missing("lmtest")
install_if_missing("car")
install_if_missing("moments")

cat("\nPaket yang telah dimuat:\n")
cat("- ggplot2: ", "ggplot2" %in% (.packages()), "\n")
cat("- dplyr: ", "dplyr" %in% (.packages()), "\n")
cat("- broom: ", "broom" %in% (.packages()), "\n")
cat("- ggpubr: ", "ggpubr" %in% (.packages()), "\n")
cat("- lmtest: ", "lmtest" %in% (.packages()), "\n")
cat("- car: ", "car" %in% (.packages()), "\n")
cat("- moments: ", "moments" %in% (.packages()), "\n")

cat("\nSemua paket berhasil dimuat!\n")
