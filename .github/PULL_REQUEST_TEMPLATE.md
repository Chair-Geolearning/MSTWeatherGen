## Description

Merci de décrire brièvement ce qui a été fait dans cette Pull Request. Expliquez le but principal cette PR.  
Si la PR est liée à une issue, mentionnez-la (ex: "Closes #123").

Cette PR introduit-elle des changements cassants ? Si oui, les décrire.

## Vérification

- [ ] J’ai testé manuellement les modifications (OS :  - Version de R :).
- [ ] J’ai exécuté les tests unitaires locaux (`devtools::test()`) et ils passent.
- [ ] J’ai vérifié que le package se build et et check correctement (`devtools::build()` et `devtools::check()`).
- [ ] J’ai vérifié que le package se build et et s’installe correctement (`devtools::install()`).
- [ ] J’ai vérifié que le CI/CD passe (lien vers les résultats : [ex: GitHub CI](#)).
- [ ] J’ai mis à jour la documentation (vignettes, help, README) si nécessaire ((`devtools::document()`)).
- [ ] J'ai vérifié que les conventions de style sont respectées (lintr / styleR / ait).

---

## Notes supplémentaires

### Checklist avant de fusionner la PR :

- [ ] Code testé et validé.
- [ ] Documentation mise à jour.
- [ ] Aucune erreur de compilation ou de tests.
- [ ] Aucun test échoue (locaux et CI/CD).
- [ ] Le code suit les conventions du projet (style, naming).
- [ ] Les dépendances sont minimales et justifiées.
- [ ] Le comportement correspond à la description.
- [ ] Les conflits avec la branche main sont résolus.
