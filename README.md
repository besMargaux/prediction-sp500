# Analyse et Prédiction du S&P 500 sous R

Projet d'économétrie et de statistique appliquée réalisé en **R** dans le cadre de la Licence 3 MIASHS (*Traitement Statistique de l'Information* — Université Gustave Eiffel).

## Objectif du projet
Comprendre la mécanique quotidienne de l'indice **S&P 500** sur une période de plus de 2 ans et demi (**732 observations**) en combinant des indicateurs microéconomiques (sectoriels) et macroéconomiques, puis évaluer la capacité prédictive d'un modèle linéaire face aux périodes calmes et aux crises de marché.

## Données et variables étudiées
L'étude porte sur les log-rentabilités quotidiennes du S&P 500 modélisées à partir de **10 variables explicatives** (données Investing.com) :
* **7 actions représentatives des secteurs clés :** Oracle (Tech), Walt Disney (Communication), Home Depot (Consommation discrétionnaire), Goldman Sachs (Finance), Walmart (Consommation de base), Caterpillar (Industrie) et Exxon Mobil (Énergie).
* **3 indicateurs macroéconomiques :** Indice de volatilité **VIX**, indice du **Dollar US** et **taux obligataire américain à 10 ans**.

## Méthodologie
1. **Analyse exploratoire et sectorielle :** Matrice de corrélation, corrélations glissantes sur 90 jours, test d'indépendance du $\chi^2$ et analyse des événements extrêmes (*outliers*, décisions de la Fed, annonces tarifaires d'avril 2025).
2. **Modélisation économétrique :** Régression linéaire multiple, sélection automatique de variables (*stepwise* bidirectionnel) et diagnostic de validité (normalité des résidus vérifiée par le test de Kolmogorov-Smirnov, $p = 0,357$).
3. **Prédiction et backtesting (fenêtre glissante de 60 jours) :** Comparaison entre un modèle simultané ($J$) et un modèle réaliste décalé ($J-1$, *lagged*) pour tester la robustesse des prévisions en période stable versus en période de crise.

## Principaux résultats
* **Le VIX comme moteur principal :** Forte corrélation négative ($-0,80$) avec le S&P 500. Lorsque le VIX baisse, l'indice termine en hausse dans **78,45 %** des cas.
* **Performance explicative ($R^2 = 0,8132$ / $R^2_{\text{ajusté}} = 0,8106$) :** Plus de 81 % de la variance quotidienne du S&P 500 est expliquée par le VIX et 6 valeurs sectorielles. À l'échelle quotidienne, le secteur pétrolier (Exxon Mobil), le Dollar et le taux 10 ans ne sont pas statistiquement significatifs.
* **Limites face aux chocs exogènes :** Avec le modèle prédictif réaliste ($J-1$), l'erreur moyenne (RMSE) est de **0,77 %** en période calme (janvier–juin 2024), mais triple pour atteindre **2,48 %** lors de la crise des tarifs douaniers du printemps 2025, illustrant l'incapacité des modèles linéaires à anticiper les chocs politiques soudains.

## Aperçu des visualisations

### Relations sectorielles
![Régression linéaire par secteur](images/reg-lineaires-actions.png)

### Trajectoire réelle vs prédiction
![Prévision de la trajectoire du S&P 500](images/prevision-trajectoire-sp500.png)

## Structure du dépôt
* `code-sp500.R` : Script complet de nettoyage, modélisation statistique, tests et graphiques.
* `*.csv` : Jeux de données historiques utilisés pour l'analyse.
* `*.png` : Visualisations exportées des régressions et prédictions.
