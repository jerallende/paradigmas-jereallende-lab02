import scala.util.matching.Regex
// =====================================================================
// Ejercicios 3 y 5: Detección y conteo de entidades
// =====================================================================

/**
 * Responsable de detectar entidades nombradas en texto libre y
 * producir estadísticas sobre ellas.
 */
object Analyzer {

  /**
   * Detecta las entidades del diccionario que aparecen en el texto dado.
   *
   * @param text       texto a analizar (ej: título o cuerpo de un post)
   * @param dictionary lista de entidades conocidas (cargadas desde los diccionarios)
   * @return lista de entidades cuyo texto aparece en el texto analizado
   *
   * TODO (Ejercicio 3): Implementar este método.
   *
   *   Para cada entidad en el diccionario, verificar si su texto aparece en el
   *   texto del post. Retornar únicamente las entidades que aparecen.
   *
   *   Ejemplo:
   *     text       = "Scala fue creado en EPFL por Martin Odersky"
   *     dictionary = List(
   *                    ProgrammingLanguage("Scala"),
   *                    University("EPFL"),
   *                    Person("Martin Odersky"),
   *                    Person("Ada Lovelace")   ← no aparece en el texto
   *                  )
   *     resultado  = List(
   *                    ProgrammingLanguage("Scala"),
   *                    University("EPFL"),
   *                    Person("Martin Odersky")
   *                  )
   */
   //mucho mas robusta que la implementacion anterior. 
  def detectEntities(text: String, dictionary: List[NamedEntity]): List[NamedEntity] = {
    dictionary.filter { entity =>
      val escapedText = java.util.regex.Pattern.quote(entity.text)
      // (?i) -> ignore case
      // (?<!\w) -> lookbehind: no letras/números antes
      // (?!\w) -> lookahead: no letras/números después
      val regex = s"(?i)(?<!\\w)$escapedText(?!\\w)".r
      regex.findFirstIn(text).isDefined
    }
  }
  /**
   * Cuenta cuántas entidades de cada tipo fueron detectadas.
   *
   * @param entities lista de entidades detectadas
   * @return mapa de entityType → cantidad de apariciones
   *
   * TODO (Ejercicio 5): Implementar este método.
   *
   *   Ejemplo:
   *     entities = List(
   *                  Person("Alan Turing"),
   *                  ProgrammingLanguage("Scala"),
   *                  Person("Ada Lovelace"),
   *                  University("MIT")
   *                )
   *     resultado = Map(
   *                   "Person"              -> 2,
   *                   "ProgrammingLanguage" -> 1,
   *                   "University"          -> 1
   *                 )
   */
    // Group by entity type, then count each group.
   def countByType(entities: List[NamedEntity]): Map[String, Int] = {
    entities
    .flatMap { entity =>
      val subclase = entity.entityType
      val claseconcreta : Option[String] = entity match {
            case _: University => Some ("Organization")
             case _: ProgrammingLanguage => Some ("Technology")
             case _ => None
      }
      List (subclase) ++ claseconcreta
    } .groupBy(identity)
    .view
    .mapValues(_.size)
    .toMap
    }
}

