# Assurances & Santé

Veille parlementaire suisse en français et en allemand. Les scripts R recherchent les objets et les débats en français, allemand et italien dans les données du Parlement. Les règles de recherche et les filtres thématiques sont définis dans `keywords.json`.

## Publication

Le site statique est publié avec GitHub Pages en mode GitHub Actions. Pour initialiser le dépôt, exécuter les workflows **Update Parliament Data** puis **Update Debates Data** depuis l’onglet Actions. Le premier passage reconstitue les législatures 50 à 52. Les passages suivants reprennent la cadence de SEM et mettent à jour les données existantes.
