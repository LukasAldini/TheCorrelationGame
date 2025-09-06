# The Correlation Game - DEUTSCH

Ein interaktives **Shiny-Spiel**, um Korrelationen spielerisch zu verstehen.  
Erstellt von **Lukas Aldini**.

## Ziel des Spiels
Das Ziel ist es, die Bedeutung von Korrelationen kennenzulernen und anschließend das eigene Verständnis in einem Ratespiel zu testen:

- Spieler:innen fügen sich mit Namen hinzu.
- Eine zufällige Punktwolke mit unbekannter Korrelation wird gezeigt.
- Jede:r Spieler:in gibt eine Schätzung für den Korrelationskoeffizienten ab.
- Im **Solution-Tab** wird das richtige Ergebnis angezeigt und die Differenz bewertet.
- Eine Rangliste zeigt, wer am nächsten dran war.

## Features
- **Mehrspieler-Modus**: Beliebig viele Spieler:innen hinzufügen.  
- **Scatter Plot & Guess**: Interaktive Schätzrunde.  
- **Ranking**: Automatische Auswertung der Genauigkeit.  
- **Sandbox**: Frei mit Korrelation und Stichprobengröße experimentieren.  
- **Lernbereich**: Beispiele für perfekte positive, negative und keine Korrelation.  

## Installation & Start
1. Voraussetzungen: R und die Pakete  
   ```r
   install.packages(c("shiny", "ggplot2", "shinythemes", "dplyr", "cowplot"))


# The Correlation Game ENGLISH

An interactive **Shiny game** to learn about correlations in a playful way.  
Created by **Lukas Aldini**.

##  Game Objective
The goal is to understand the concept of correlations and then test your knowledge in a guessing game:

- Add one or more players by name.  
- A random scatter plot with an unknown correlation is displayed.  
- Each player submits their guess for the correlation coefficient.  
- In the **Solution** tab, the true correlation is revealed and the difference is evaluated.  
- A ranking table shows who guessed closest.

##  Features
- **Multiplayer mode**: Add as many players as you like.  
- **Scatter Plot & Guess**: Interactive guessing round.  
- **Ranking system**: Automatic evaluation of guesses.  
- **Sandbox**: Experiment with different correlations and sample sizes.  
- **Learning section**: Examples of perfect positive, negative, and zero correlation.  

##  Installation & Run
1. Requirements: R and the following packages  
   ```r
   install.packages(c("shiny", "ggplot2", "shinythemes", "dplyr", "cowplot"))
