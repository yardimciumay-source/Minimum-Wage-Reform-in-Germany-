# install.packages(c("ggplot2","dplyr","scales")) # if needed
library(ggplot2)
library(dplyr)
library(scales)

# --- Data ---------------------------------------------------------------
mw <- tibble::tribble(
  ~label,   ~value,
  "Jan. 15",  8.50,
  "Jan. 17",  8.84,
  "Jan. 19",  9.19,
  "Jan. 20",  9.35,
  "Jan. 21",  9.50,
  "Juli 21",  9.60,
  "Jan. 22",  9.82,
  "Juli 22", 10.45,
  "Okt. 22", 12.00,
  "Jan. 24", 12.41,
  "Jan. 25", 12.82
) %>%
  mutate(label = factor(label, levels = label))  # keep given order

# number formatter with German comma
fmt_de <- label_number(accuracy = 0.01, decimal.mark = ",", big.mark = ".")

# --- Plot ---------------------------------------------------------------
p <- ggplot(mw, aes(x = label, y = value)) +
  geom_col(width = 0.85, fill = "#0B7285") +
  geom_text(aes(label = fmt_de(value)),
            vjust = -0.25, size = 3.8) +
  scale_y_continuous(
    limits = c(0, 16),
    breaks = seq(0, 16, by = 2),
    labels = fmt_de
  ) +
  labs(
    title = "Minimum Wage in Euro",
    x = NULL, y = NULL
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(
      face = "bold", 
      size = 14,          # font size 14
      hjust = 0.5,        # center title
      margin = margin(b = 10)
    ),
    axis.text.x = element_text(angle = 90, vjust = 0.5),
    panel.grid.minor = element_blank()
  )

p

# Optional: save to file
ggsave("mindestlohn_barchart.png", p, width = 10, height = 5, dpi = 300)



library(ggplot2)
library(dplyr)
library(scales)

mw <- tibble::tribble(
  ~label,   ~value,
  "Jan. 15",  8.50,
  "Jan. 17",  8.84,
  "Jan. 19",  9.19,
  "Jan. 20",  9.35,
  "Jan. 21",  9.50,
  "Juli 21",  9.60,
  "Jan. 22",  9.82,
  "Juli 22", 10.45,
  "Okt. 22", 12.00,
  "Jan. 24", 12.41,
  "Jan. 25", 12.82,
  "Jan. 26", 13.90,   # future 1
  "Jan. 27", 14.60    # future 2
) %>%
  mutate(
    label  = factor(label, levels = label),
    future = label %in% c("Jan. 26","Jan. 27")
  )

fmt_de <- label_number(accuracy = 0.01, decimal.mark = ",", big.mark = ".")


ggplot(mw, aes(x = label, y = value)) +
  # çubuklar (future kalın, diğerleri ince, yeni renk paleti)
  geom_segment(
    aes(xend = label, y = 0, yend = value,
        size = future,
        colour = ifelse(future, col_future, "#B0C4DE")),  # <- koyu #E6F0FA tonu
    show.legend = FALSE
  ) +
  scale_size_manual(values = c(`FALSE` = 0.5, `TRUE` = 1.4)) +  # <- daha ince
  # toplar
  geom_point(
    aes(fill = ifelse(future, fill_future, fill_base),
        colour = ifelse(future, col_future, "#B0C4DE"),
        stroke = ifelse(future, 1.6, 1.0)),
    shape = 21, size = 5, show.legend = FALSE
  ) +
  # etiketler
  geom_text(
    aes(
      label = paste0(fmt_de(value), " €"),
      y = value + 0.8,
      colour = ifelse(future, col_future, lab_base),
      fontface = ifelse(future, "bold", "plain")
    ),
    size = 3.9, show.legend = FALSE
  ) +
  scale_colour_identity() +
  scale_fill_identity() +
  scale_y_continuous(limits = c(0, 16), breaks = seq(0, 16, 2), labels = fmt_de) +
  labs(title = "Minimum Wage in Euro", x = NULL, y = NULL) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(size = 14, face = "bold", hjust = 0.5),
    axis.text.x = element_text(angle = 90, vjust = 0.5),
    panel.grid.minor = element_blank()
  )
ggsave("mindestlohn_lollipop.png", width = 10, height = 6, dpi = 300)





ggplot(mw, aes(x = label, y = value)) +
  # shaded background for future
  annotate("rect",
           xmin = as.numeric(which(mw$label == "Jan. 26")) - 0.5,
           xmax = as.numeric(which(mw$label == "Jan. 27")) + 0.5,
           ymin = 0, ymax = 16,
           alpha = 0.1, fill = "grey70") +
  
  # çubuklar
  geom_segment(
    aes(xend = label, y = 0, yend = value,
        size = future,
        colour = ifelse(future, col_future, "#B0C4DE")),
    show.legend = FALSE
  ) +
  scale_size_manual(values = c(`FALSE` = 0.5, `TRUE` = 1.4)) +
  
  # toplar
  geom_point(
    aes(fill = ifelse(future, fill_future, fill_base),
        colour = ifelse(future, col_future, "#B0C4DE"),
        stroke = ifelse(future, 1.6, 1.0)),
    shape = 21, size = 5, show.legend = FALSE
  ) +
  
  # etiketler
  geom_text(
    aes(
      label = paste0(fmt_de(value), " €"),
      y = value + 0.8,
      colour = ifelse(future, col_future, lab_base),
      fontface = ifelse(future, "bold", "plain")
    ),
    size = 3.9, show.legend = FALSE
  ) +
  
  scale_colour_identity() +
  scale_fill_identity() +
  scale_y_continuous(limits = c(0, 16), breaks = seq(0, 16, 2), labels = fmt_de) +
  labs(title = "Minimum Wage in Euro", x = NULL, y = NULL) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(size = 14, face = "bold", hjust = 0.5),
    axis.text.x = element_text(angle = 90, vjust = 0.5),
    panel.grid.minor = element_blank()
  )
ggsave("mindestlohn_lollipop1.png", width = 10, height = 6, dpi = 300)
