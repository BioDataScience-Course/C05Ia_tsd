# Décomposition de séries spatio-temporelles - évolution des décès en Belgique

Ce projet nécessite d'avoir assimilé l'ensemble des notions des modules quatre et cinq du cours de science des données biologiques 3 relatifs à l'analyse de séries spatio-temporelles. Il correspond au template GitHub <https://github.com/BioDataScience-Course/C05Ia_tsd>. Il est distribué sous licence [CC BY-NC-SA 4.0](https://creativecommons.org/licenses/by-nc-sa/4.0/).

## Objectifs

Ce projet est **individuel**, **court** et **cadré**. Vous devrez :

-   Créer un objet `ts` à partir des données brutes
-   Décomposer une série spatio-temporelle
-   Visualiser et décrire les composantes de votre série spatio-temporelle

## Présentation des données

L'office des statistiques de Belgique répertorie le nombre de décès en Belgique au cours du temps. Ces données sont disponibles ici : <https://statbel.fgov.be/fr/themes/population/mortalite-et-esperance-de-vie/tables-de-mortalite-et-esperance-de-vie>. Vous avez à votre disposition le nombre de décès par mois.

## Consignes

Vous allez mettre en pratique vos compétences en matière de décomposition de séries spatio-temporelles. Complétez le fichier `death_notebook.qmd` en fonction des indications qui s'y trouvent.

Lorsque vous aurez terminé de compléter les fichiers, compilez le document final HTML (bouton **Rendu**) et assurez-vous que cette compilation se fait sans erreurs. Dans le cas contraire, apportez les corrections nécessaires.

Vous avez une batterie de tests à votre disposition (onglet "Construire" -\> bouton "Construire tout") pour vérifier l'état de votre travail. Note : utilisez ces tests à la fin. Concentrez-vous d'abord sur vos analyses, puis faites un rendu final du document lorsque tout est complété, et seulement après, utilisez les tests. Il est contre-productif d'activer les tests à chaque nouvelle ligne de code ajoutée dans votre document ! **Afin d'éviter tout abus d'utilisation des tests, vous ne pouvez les utiliser que dix fois dans ce projet.**

Lors de votre commit-pull-push final, assurez-vous de ne plus avoir d'erreur de compilation en fichier HTML. Cela fait partie de l'exercice et les erreurs restant à ce niveau devront être lourdement sanctionnées. Vérifiez que votre dernier commit a bien été pushé sur GitHub avant la fin de la séance.

## Évaluation : un document qui compile, sur GitHub

**Un projet dont le document ne compile pas à partir de la version présente sur GitHub obtient la note de zéro pour ce travail.** Un document qui compile sur votre ordinateur, mais pas depuis GitHub (fichier oublié dans le commit, push non effectué...), est considéré comme ne compilant pas.

## Utilisation de l'IA : conseillée, à déclarer

> **En résumé**
>
> -   Ne pas utiliser l'IA : **c'est OK.**
> -   Utiliser l'IA : **c'est conseillé.**
> -   Utiliser l'IA sans le déclarer : **c'est une faute grave.**

Nous vous conseillons d'utiliser l'intelligence artificielle dans ce projet. Bien utilisée, elle vous aide à comprendre une erreur dans votre code R, à revoir une notion statistique ou à vérifier votre raisonnement. Apprendre à travailler avec l'IA de manière critique fait partie des compétences d'un biologiste aujourd'hui.

Le **chatbot SciViews** est à votre disposition dans RStudio sur Saturn Cloud, via l'addin **Help**. Il répond à vos questions sur le langage R, les statistiques et la science des données.

Quelques bonnes pratiques :

-   Servez-vous de l'IA pour **comprendre**, pas seulement pour obtenir une réponse : demandez-lui d'expliquer le code ou le résultat qu'elle propose.
-   Vous pouvez utiliser l'IA pour **vous aider à écrire votre code**, mais celui-ci doit respecter la **syntaxe SciViews::R** vue au cours. Adaptez le code proposé s'il utilise une autre syntaxe.
-   **Vérifiez** toujours le code et les interprétations proposés. **Vous restez responsable** de tout ce que contient votre document et devez pouvoir l'expliquer.

### Déclarer votre utilisation

Déclarer votre usage de l'IA est **normal et attendu** : une utilisation déclarée ne vous pénalise pas. En revanche, une utilisation **non déclarée** est considérée comme une faute grave.

Dans la sous-section **Déclaration sur l'utilisation de l'IA** de la partie Matériel et méthodes du carnet de notes et/ou du rapport :

1.  Cochez la case qui correspond à votre situation dans le chunk `ai_comment` (remplacez `[]` par `[X]`).
2.  Précisez en dessous l'utilisation que vous avez faite de l'IA.
3.  Citez le ou les modèles employés.
