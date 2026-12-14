# Ökonomókusok – ábrastílus a Stat Wars sablonokhoz (R / ggplot2)
# Használat: source("okonomokusok_tema.R"); p + theme_okon(); ment_abra(p, "abra1.png", "nagy")
library(ggplot2)

OKON <- c(hatter = "#F5F9FC", sotet = "#13294B", kek = "#1F5C99", turkiz = "#0E9AA7",
          piros = "#B23A3A", szurkekek = "#4A6B8A", halvany = "#C5E8F8", racs = "#D5E6F2")
OKON_PALETTA <- unname(OKON[c("sotet", "turkiz", "kek", "piros", "szurkekek", "halvany")])

theme_okon <- function(base_size = 14) {
  theme_minimal(base_size = base_size, base_family = "serif") +
    theme(
      plot.background  = element_rect(fill = OKON[["hatter"]], colour = NA),
      panel.background = element_rect(fill = OKON[["hatter"]], colour = NA),
      text = element_text(colour = OKON[["sotet"]]),
      axis.text = element_text(colour = OKON[["szurkekek"]]),
      plot.title = element_text(face = "bold", size = base_size + 2),
      plot.subtitle = element_text(colour = OKON[["szurkekek"]]),
      plot.caption = element_text(colour = OKON[["szurkekek"]], face = "italic", size = base_size - 4),
      panel.grid.major.y = element_line(colour = OKON[["racs"]]),
      panel.grid.major.x = element_blank(), panel.grid.minor = element_blank(),
      legend.position = "top", legend.title = element_blank()
    )
}
scale_colour_okon <- function(...) scale_colour_manual(values = OKON_PALETTA, ...)
scale_fill_okon   <- function(...) scale_fill_manual(values = OKON_PALETTA, ...)

# A sablon képkereteinek pontos méretei (hüvelyk) – így a kép torzítás és vágás nélkül illeszkedik
KERET <- list(nagy = c(9, 5.5), fel = c(6, 4), szeles = c(12, 4.5), terkep = c(10, 6.5))

ment_abra <- function(p, fajl, keret = "nagy", dir = "abrak") {
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  m <- KERET[[keret]]
  ggsave(file.path(dir, fajl), p, width = m[1], height = m[2], dpi = 300, bg = OKON[["hatter"]])
}
