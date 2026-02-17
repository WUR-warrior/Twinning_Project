
theme_custom <- function() {
  theme_minimal() +
    theme(
      axis.text.x = element_text(angle = 45, hjust = 1),
      axis.title = element_text(size = 14),
      axis.text = element_text(size = 12),
      panel.border = element_blank(),
      panel.grid.major.x = element_blank(), 
      panel.grid.minor.x = element_blank(),
      panel.grid.major.y = element_line(color = "grey85"),  
      panel.grid.minor.y = element_blank(),
      panel.background = element_rect(fill = "white")
    )
}

save(theme_custom, file = "theme_custom.RData")
