// =====================================================================
// Ejercicios 4 y 5: Formateo de resultados
// =====================================================================

/**
 * Responsable de convertir los resultados del análisis a texto para mostrar.
 */
object Formatters {

  /**
   * Formatea el análisis NER de un post individual.
   *
   * @param postTitle título del post analizado
   * @param entities  entidades detectadas en ese post
   * @return bloque de texto con el título y las entidades encontradas
   *
   * TODO (Ejercicio 4): Implementar este método.
   *
   *   Usar el método describe de cada entidad para generar la salida.
   *   No es necesario hacer match sobre el tipo concreto de cada entidad:
   *   describe ya funciona correctamente para cualquier subtipo (polimorfismo).
   *
   *   Ejemplo de salida esperada:
   *
   *     Post: "Scala 3 released at EPFL by Martin Odersky"
   *     Entidades detectadas:
   *       [ProgrammingLanguage] Scala
   *       [University] EPFL
   *       [Person] Martin Odersky
   *
   *   Si no se detectaron entidades, mostrar un mensaje indicándolo.
   */
  def formatNERResult(postTitle: String, entities: List[NamedEntity]): String = {
    val header = s"Post: \"$postTitle\""
    
    if (entities.isEmpty) {
      // lista vacia -> informamos que no se detectaron
      s"$header\n  No se detectaron entidades."
    } else {
      // Usamos el método "describe"
      val entityLines = entities.map(e => s"    ${e.describe}").mkString("\n")
      s"$header\n  Entidades detectadas:\n$entityLines"
    }
  }

  /**
   * Formatea un resumen de estadísticas de entidades por tipo.
   *
   * @param counts mapa de entityType → cantidad
   * @return texto con las estadísticas ordenadas por cantidad (de mayor a menor)
   *
   * TODO (Ejercicio 5): Implementar este método.
   *
   *   Ejemplo de salida esperada:
   *
   *     === Estadísticas de entidades ===
   *     Person: 5
   *     ProgrammingLanguage: 3
   *     Organization: 2
   *     University: 2
   */
  def formatEntityStats(counts: Map[String, Int]): String = {
    // Sort by count (desc) and type to keep output stable on ties.
    val sortedCounts = counts.toSeq.sortBy { case (entityType, count) => (-count, entityType) }
    // Format each type-count pair and add the header.
    val orgTotal = counts.getOrElse("Organization", 0)
    val uniTotal = counts.getOrElse("University", 0)
    val orgDirectos = orgTotal - uniTotal
    val progLangTotal = counts.getOrElse("ProgrammingLanguage", 0)
    val techTotal = counts.getOrElse("Technology", 0) 
    val StringOrg = "Organization: " + orgTotal + 
                    "\n   University: " + uniTotal +
                    "\n   (Organization directa): " + orgDirectos
    val StringTech = "Technology: " + techTotal +
                      "\n   Programming Language: " + progLangTotal
    val lines = sortedCounts.flatMap {
    case ("Organization", _) =>
      Some(StringOrg) // tu bloque jerárquico armado antes
    case ("Technology", _) =>
      Some(StringTech) // tu bloque jerárquico armado antes
    case ("University", _) =>
      None // lo ignorás porque ya está dentro de Organization
    case ("ProgrammingLanguage", _) =>
      None // lo ignorás porque ya está dentro de Technology
    case (entityType, count) =>
      Some(s"$entityType: $count") // resto de tipos planos
  }

    val header = "=== Estadísticas de entidades ==="
    (header +: lines).mkString("\n")
  }
}
