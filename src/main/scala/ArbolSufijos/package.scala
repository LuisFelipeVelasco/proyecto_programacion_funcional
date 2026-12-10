// ============================================================================
// Paquete ArbolSufijos
// ============================================================================
// Implementacion funcional e inmutable de un Trie (Arbol de Sufijos) utilizado
// para almacenar conjuntos de cadenas (`Seq[Seq[Char]]`) y consultar pertenencia
// en tiempo proporcional a la longitud de la cadena buscada.
// ============================================================================
package object ArbolSufijos {

  // --------------------------------------------------------------------------
  // Definicion de la estructura de datos (Trie)
  // --------------------------------------------------------------------------

  // Tipo algebraico base para representar el arbol de prefijos/sufijos.
  abstract class Trie

  // Nodo interno: almacena un caracter (`car`), indica si alli termina una
  // cadena valida (`marcada`) y guarda la lista de subarboles hijos (`hijos`).
  case class Nodo(car: Char, marcada: Boolean, hijos: List[Trie]) extends Trie

  // Hoja: nodo terminal sin hijos; almacena su caracter y si esta marcada.
  case class Hoja(car: Char, marcada: Boolean) extends Trie

  // --------------------------------------------------------------------------
  // Operaciones de consulta
  // --------------------------------------------------------------------------

  // Retorna el caracter almacenado en la raiz del trie `t`.
  def raiz(t: Trie): Char = {
    t match {
      case Nodo(c, _, _) => c
      case Hoja(c, _)    => c
    }
  }

  // Retorna los caracteres de los hijos directos de `t` (o el propio caracter
  // si `t` es una hoja).
  def cabezas(t: Trie): Seq[Char] = {
    t match {
      case Nodo(_, _, lt) => lt.map(t => raiz(t))
      case Hoja(c, _)     => Seq[Char](c)
    }
  }

  // Indica si la secuencia `s` es reconocida (esta marcada) por el trie `t`.
  def pertenece(s: Seq[Char], t: Trie): Boolean = {
    // Recorre recursivamente el trie consumiendo un caracter de `s` por nivel.
    def revisarNodos(s: Seq[Char], t: Trie): Boolean = {
      t match {
        // Caso Hoja: solo pertenece si `s` ya se agoto y la hoja esta marcada.
        case Hoja(_, marcada) =>
          s.isEmpty && marcada

        // Caso Nodo: si `s` se agoto, decide su marca; de lo contrario busca
        // el hijo cuya raiz coincida con `s.head` para continuar el descenso.
        case Nodo(car, marcada, hijos) =>
          if (s.isEmpty) marcada
          else {
            val candidatos = hijos.find(h => raiz(h) == s.head)
            candidatos match {
              case Some(hijo) => revisarNodos(s.tail, hijo)
              case None       => false
            }
          }
      }
    }

    val res = revisarNodos(s, t)
    res
  }

  // --------------------------------------------------------------------------
  // Operaciones de insercion y construccion
  // --------------------------------------------------------------------------

  // Retorna un nuevo trie resultado de insertar la secuencia no vacia `s` en `t`.
  def adicionar(s: Seq[Char], t: Trie): Trie = {

    // Construye una rama lineal nueva para los caracteres restantes de `s`:
    // nodos intermedios sin marcar y una hoja marcada para el ultimo caracter.
    def adicionarNodosFaltantes(s: Seq[Char]): Trie = {
      if (s.tail.isEmpty) Hoja(car = s.head, marcada = true)
      else Nodo(car = s.head, marcada = false, hijos = List(adicionarNodosFaltantes(s.tail)))
    }

    // Desciende por el trie siguiendo los caracteres ya existentes de `s` y
    // agrega unicamente la porcion faltante.
    def revisarNodosAdicionar(s: Seq[Char], t: Trie): Trie = {
      t match {
        // Caso Hoja: si `s` se agoto, se marca la hoja; si aun quedan
        // caracteres, se promueve la hoja a `Nodo` con la nueva rama como hijo.
        case Hoja(car, marcada) =>
          if (s.isEmpty) Hoja(car, marcada = true)
          else Nodo(car, marcada, hijos = List(adicionarNodosFaltantes(s)))

        // Caso Nodo: si `s` se agoto, se marca el nodo; si no, se busca si ya
        // existe un hijo que inicie con `s.head`.
        case Nodo(car, marcada, hijos) =>
          if (s.isEmpty) Nodo(car, marcada = true, hijos)
          else {
            val candidatos = hijos.find(h => raiz(h) == s.head)
            candidatos match {
              case Some(hijo) => {
                // Actualiza solo la rama del hijo coincidente y conserva los hermanos.
                val nuevosHijos = hijos.map(h =>
                  if (raiz(h) == s.head) revisarNodosAdicionar(s.tail, h)
                  else h
                )
                Nodo(car, marcada, nuevosHijos)
              }
              // Ningun hijo coincide: se antepone la rama nueva a `hijos`.
              case None =>
                Nodo(car, marcada, adicionarNodosFaltantes(s) :: hijos)
            }
          }
      }
    }

    val res = revisarNodosAdicionar(s, t)
    res
  }

  // Construye el arbol de sufijos correspondiente a una secuencia no vacia
  // de secuencias `ss`.
  def arbolDeSufijos(ss: Seq[Seq[Char]]): Trie = {
    // Raiz vacia con caracter centinela ' ' (no marcada).
    val t: Trie = Nodo(car = ' ', marcada = false, hijos = List())

    // Genera todos los sufijos no vacios de cada secuencia en `ss`.
    // Ejemplo: ["ag", "ca", "gc"] -> ["ag", "g", "ca", "a", "gc", "c"].
    val secuenciasysubfijos = ss.flatMap(_.tails.filter(_.nonEmpty).toSeq)

    // Inserta acumulativamente cada sufijo en el trie mediante `foldLeft`.
    val trie = secuenciasysubfijos.foldLeft(t) { (arbolAcc, elemento) =>
      adicionar(elemento, arbolAcc)
    }
    trie
  }
}
