root <- normalizePath(file.path(testthat::test_path(), "..", ".."))
for (f in list.files(file.path(root, "R"), pattern = "\\.R$", full.names = TRUE)) source(f, encoding = "UTF-8")
TRANSLATIONS <- load_translations(file.path(root, "i18n", "translations.csv"))
ALIASES <- build_aliases(TRANSLATIONS)
