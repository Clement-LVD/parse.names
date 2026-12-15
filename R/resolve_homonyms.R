#' Resolve authors name
#' 
#' 1. Les auteurs sont rassembles autour de leurs noms (desaccentues et harmonises)
#' 
#' 2. Pour un nom donne, on forme les groupes avec les informations de prenoms et.ou d'initiales
#' 
#' IL y a systematiquement un retrait des particules du nom a comparer (p. ex. "O'Hara" et "HAra" et "Van der Hara" seront le groupe "HAra"
#' 
#' Au sein d'un meme nom, iL y a 3 types de comparaisons : 
#' 
#' - Prénoms complets vs.	Prénoms complets	
#'        - (Inclusion des prénoms complets, mais tolérance aux différences de prénoms composés)
#' 
#' - Initiales explicites vs. Initiales explicites 
#'           - (Inclusion des initiales mais on retire les particules ET les initiales de prenoms composes "J-F X." = "J. X." = "J. X. M.")
#' 
#' - Initiales déduites de prénoms complets vs. Initiales explicitement fournies
#'             - (inclusion des initiales, mais on retire les initiales des prénoms composés complets ; et les particules des initiales explicites)
#'
#' Regle generale : Formation des groupes d'auteurs avec le meme nom de famille normalise, 
#' par inclusion de l'ensemble des prenoms et.ou initiales dans une autre ensemble
#' 
#' Enrichissement des groupes par inclusion multi-ensemble : une fois un groupe forme, 
#' les autres formes doivent etre compatibles avec tous les membres
#' p. ex. "J. P. Smith" > "J. Smith" > "Smith" seront regroupes, mais "J. X. Smith" ne pourra pas rejoindre ce groupe (pas d'inclusion dans la forme "J. P. Smith").
#' 
#' Regles de permutation : avant une comparaison, on retire certaines lettres des initiales et des noms. 
#' Retrait des noms : on retire la particule (champ "last_norm") et on compare avec une variante de particule en cas de particule d'une seule lettre comme "Ohara" et "O'Hara"
#' Retrait des initiales composées : pour certaines permutations on veux retirer les initiales des prénoms composés (p. ex. le "F" de Jean-françois sera retiré)
#' Retrait des initiales de particule : on retire l'eventuelle particule des initiales Explicites a observer, p. ex. "J. M. O'Smith" va matcher "J. O. Smith", mais on ne retire pas les particules d'une initiales deduite d'apres un prenom complet
#' (et cela dans les 2 groupes a comparer : quelle logique d'entree ? par exemple si "Smith" et "o'" est deja retenue comme particule : on retire le "O." des initiales explicites de l'autre groupe et voila tout, mais pas des initiales deduites... il y a donc des permutations :)
#'    
#  par rapport au prototype, ON OUBLIE : les work_id (homonymes au sein d'un papier ne sont plus verifies)
#' @param name_col Character string giving the name of the column
#'   containing author names.
#' @param year_col Character string giving the name of the publication
#'   year column.
#' @param ambiguous Character string specifying how ambiguous groups
#'   should be handled. One of `"largest_group"`, `"keep_na"` or
#'   `"largest_if_unique"`.
#' @param proof_of_identity_cols Character vector giving the names of
#'   columns containing identifiers that can establish author identity,
#'   such as ORCID or OpenAlex author IDs.
resolve_homonyms <- function(
  
  name_col = NULL, #xxx a voir ici le security test xxx

  year_col = "work_date",

    ambiguous = c(
      "largest_group",
      "keep_na",
      "largest_if_unique"
    ),

  proof_of_identity_cols = c("author_orcid", "author_id") # xxx : a voir la forme xxx
){



}