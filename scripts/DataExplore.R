

#How many of each type of reactor
word_counts <- table(OR$Type)

barplot(word_counts,
        las = 2,            # rotate labels if long
        main = "Word Frequency",
        xlab = "Words", 
        ylab = "Count")

OR$GridDur <- as.numeric(OR$GridDur)

ggplot(OR, aes(x = ConstYr, y = N_GridDur, color = Type)) +
  geom_point(na.rm = TRUE) +
  scale_colour_brewer(palette = "Dark2")


df2 <- OR %>% 
  filter(Designer != "CH")
df2 %>%
  mutate(Designer = reorder(Designer, GridDur, FUN = median)) %>%
  ggplot(aes(x = Designer, y = N_GridDur)) +
  geom_boxplot() +
  labs(x = "Reactor NSSS",
       y = "Normalized Construction Duration",
       title = "Normalized Construction Duration by Reactor Country of Origin")

ggplot(OR, aes(x = factor(unitN, levels = sort(unique(unitN))),
               y = GridDur)) +
  geom_boxplot() +
  labs(x = "Reactor Unit Number",
       y = "Construction Duration",
       title = "Construction Duration by Unit Number")

df_modern <- OR %>%
  filter(ConstYr > 1970.)
ggplot(df_modern, aes(x = MWnet, y = GridDur)) +
  geom_point(na.rm = TRUE) +
  geom_smooth(method = "lm", se = FALSE) +
  labs(x = "New Capacity of Reactor",
       y = "Construction Duration",
       title = "Construction Duration by Reactor Capacity (Post-1970)")