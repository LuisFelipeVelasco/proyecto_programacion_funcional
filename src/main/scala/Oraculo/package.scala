// ============================================================================
// Paquete Oraculo
// ============================================================================
// Define el alfabeto de bases nitrogenadas, el tipo funcion `Oraculo` y el
// generador `crearOraculo` que simula consultas con retardo configurable.
// ============================================================================
package object Oraculo {

  // Alfabeto sobre el cual se construyen todas las secuencias (ADN).
  val alfabeto = Seq('a', 'c', 'g', 't')

  // Un oraculo recibe una subcadena candidata y responde `true` si aparece
  // de forma contigua dentro de la cadena secreta, o `false` en caso contrario.
  type Oraculo = Seq[Char] => Boolean

  // Crea un oraculo para la cadena objetivo `c` con un costo simulado de
  // `delay` milisegundos por cada consulta realizada.
  def crearOraculo(delay: Int)(c: Seq[Char]): Oraculo = {
    def esSubcadena(s: Seq[Char]): Boolean = {
      Thread.sleep(delay)
      c.containsSlice(s)
    }
    esSubcadena
  }
}
