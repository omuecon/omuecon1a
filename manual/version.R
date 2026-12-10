# quarto render の前に、パッケージのバージョンを _variables.yml に書く（base R だけを使う）
v <- read.dcf("../DESCRIPTION", fields = "Version")[[1]]
writeLines(sprintf('version: "%s"', v), "_variables.yml")
