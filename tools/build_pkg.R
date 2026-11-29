# Dropboxが削除済みファイルを復活させることがあるので，最初にHEADと一致するか確かめる
stopifnot(length(system2("git", c("status", "--porcelain"), stdout = TRUE)) == 0)
pacman::p_load(styler, devtools, rhub)
styler::style_pkg()
devtools::document()
system2("git", c("checkout", "DESCRIPTION")) # roxygen が書き換える版の行を戻す
source("tools/spell_check.R")
system2("git", c("status", "--short")) # styler と roxygen が変えたファイル。出たらコミットする
devtools::check(cran = TRUE)
rhub::rhub_check(platforms = c("linux", "macos-arm64", "windows"))
devtools::check_win_devel(email = "kosugitti@gmail.com")
devtools::submit_cran()
