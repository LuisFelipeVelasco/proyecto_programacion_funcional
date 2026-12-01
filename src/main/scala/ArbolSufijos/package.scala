package object ArbolSufijos {
  // Trie: estructura alternativa para manipular Seq[Seq[Char]]
  abstract class Trie
  case class Nodo(car: Char, marcada: Boolean,
                  hijos: List[Trie]) extends Trie
  case class Hoja(car: Char, marcada: Boolean) extends Trie

  // Retorna el caracter de la raiz del trie
  def raiz(t: Trie): Char = {
    t match {
      case Nodo(c, _, _) => c
      case Hoja(c, _) => c
    }
  }

  // Retorna los caracteres de los hijos (o el propio, si es una hoja)
  def cabezas(t: Trie): Seq[Char] = {
    t match {
      case Nodo(_, _, lt) => lt.map(t => raiz(t))
      case Hoja(c, _) => Seq[Char](c)
    }
  }

  // Indica si la secuencia s es reconocida por el trie t
  def pertenece(s: Seq[Char], t: Trie): Boolean = {
    // Recorre el trie siguiendo los caracteres de s
    def revisarNodos(s: Seq[Char], t: Trie): Boolean = {
      t match {
        // Hoja: pertenece solo si s se agoto y la hoja esta marcada
        case Hoja(_, marcada) => s.isEmpty && marcada
        // Nodo: si s se agoto, la marca decide; si no, se busca el hijo
        // que continua con el siguiente caracter (si no existe, es false)
        case Nodo(car, marcada, hijos) => if (s.isEmpty) marcada else {
          val candidatos = hijos.find(h => raiz(h) == s.head)
          candidatos match {
            case Some(hijo) => revisarNodos(s.tail, hijo)
            case None => false
          }
        }
      }
    }
    val res = revisarNodos(s,t)
    res
  }

  // Adiciona al trie una secuencia de uno o mas caracteres
  def adicionar(s: Seq[Char], t: Trie): Trie = {

    // Crea la rama nueva para s: nodos sin marcar y una hoja marcada al final
    def adicionarNodosFaltantes(s: Seq[Char]): Trie = {
      if (s.tail.isEmpty) Hoja(car = s.head, marcada = true) else Nodo(car = s.head, marcada = false, hijos=List(adicionarNodosFaltantes(s.tail)))
    }

    // Baja por el trie hasta donde s ya existe y agrega lo que falte
    def revisarNodosAdicionar(s: Seq[Char], t: Trie): Trie = {
      t match {
        // Hoja: si s se agoto, se marca; si no, pasa a ser nodo con la rama faltante
        case Hoja(car, marcada) => if (s.isEmpty) Hoja(car, marcada=true) else Nodo(car, marcada,hijos=List(adicionarNodosFaltantes(s)))
        // Nodo: si s se agoto, se marca; si no, se busca el hijo que continua
        case Nodo(car, marcada, hijos) => if (s.isEmpty) Nodo(car, marcada=true, hijos) else {
          val candidatos = hijos.find(h => raiz(h) == s.head)
          candidatos match {
            case Some(hijo) => {
              // Actualiza solo el hijo que coincide, conservando a sus hermanos
              val nuevosHijos = hijos.map(h => if(raiz(h) == s.head) revisarNodosAdicionar(s.tail, h) else h)
              Nodo(car, marcada, nuevosHijos)
            }
            // Ningun hijo coincide: se agrega la rama faltante
            case None => Nodo(car,marcada,adicionarNodosFaltantes(s) :: hijos)
          }
        }
      }
    }
    val res = revisarNodosAdicionar(s,t)
    res
  }

  // Construye el arbol de sufijos de una secuencia no vacia de secuencias
  def arbolDeSufijos(ss: Seq[Seq[Char]]): Trie = {
    // Raiz vacia
    val t: Trie = Nodo(car=' ',marcada = false,hijos = List())


    // Todos los sufijos no vacios de cada secuencia.
    // Ejemplo: ag, ca, gc  ->  [ag, g, ca, a, gc, c]
    val secuenciasysubfijos = ss.flatMap(_.tails.filter(_.nonEmpty).toSeq)

    // Inserta cada sufijo en el trie, acumulando el resultado
    val trie=secuenciasysubfijos.foldLeft(t){(arbolAcc, elemento) =>  adicionar(elemento,arbolAcc)}
    trie

  }
}