// =====================================================================
// Ejercicio 6: Integración del sistema completo
// =====================================================================

object Main {
  def main(args: Array[String]): Unit = {

    // ------------------------------------------------------------------
    // Paso 1: Cargar diccionarios
    // ------------------------------------------------------------------
    // TODO (Ejercicio 2)
    val dictionary: List[NamedEntity] = Dictionary.loadAll()

    println(s"Diccionario cargado: ${dictionary.size} entidades.\n")

    // ------------------------------------------------------------------
    // Paso 2: Descargar posts
    // ------------------------------------------------------------------
    val subscriptions = FileIO.readSubscriptions()

    val allPosts: List[(String, List[String])] = subscriptions.map { url =>
      println(s"Descargando posts de: $url")
      val json   = FileIO.downloadFeed(url)
      val titles = FileIO.extractPostTitles(json)
      (url, titles)
    }

    // ------------------------------------------------------------------
    // Paso 3: Detectar entidades y mostrar resultados por post
    // ------------------------------------------------------------------
    // TODO (Ejercicios 3, 4 y 6):
    //   Para cada post:
    //     1. Detectar entidades
    //     2. Formatear y mostrar el resultado
// ------------------------------------------------------------------
    var detectedglobal = List.empty[NamedEntity]
    
    allPosts.foreach { case (url, titles) =>
      println(s"\nAnalizando posts descargados de: $url")
      titles.foreach { title =>
        // detectamos entidades usando el analyzer del ejer 3
        val detected = Analyzer.detectEntities(title, dictionary)
        // formatear y mostrar el resultado ejer 4
        println(Formatters.formatNERResult(title, detected))
        detectedglobal = detectedglobal ++ detected
      }
    }

    // ------------------------------------------------------------------
    // Paso 4: Estadísticas globales
    // ------------------------------------------------------------------
    // TODO (Ejercicios 5 y 6):
    //   1. Recolectar TODAS las entidades detectadas en todos los posts
    //   2. Contar por tipo
    //   3. Mostrar el resumen

    val mapcounttype = Analyzer.countByType(detectedglobal)
    println(Formatters.formatEntityStats(mapcounttype))

  }
}
