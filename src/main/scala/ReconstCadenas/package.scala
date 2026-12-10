import ArbolSufijos._
import Oraculo._

// ============================================================================
// Paquete ReconstCadenas
// ============================================================================
// Implementaciones secuenciales de los algoritmos de reconstruccion de cadenas
// de ADN a partir de consultas a un oraculo:
//   1. Solucion ingenua (`reconstruirCadenaIngenuo`)
//   2. Solucion mejorada (`reconstruirCadenaMejorado`)
//   3. Solucion turbo (`reconstruirCadenaTurbo`)
//   4. Solucion turbo mejorada (`reconstruirCadenaTurboMejorada`)
//   5. Solucion turbo acelerada con arbol de sufijos (`reconstruirCadenaTurboAcelerada`)
// ============================================================================
package object ReconstCadenas {

  // --------------------------------------------------------------------------
  // Constantes derivadas del alfabeto
  // --------------------------------------------------------------------------

  private val ultimoIndexAlfabeto    = alfabeto.length - 1
  private val primerCaracterAlfabeto = alfabeto.head
  private val ultimoCaracterAlfabeto = alfabeto.last

  // Mapa ciclico al siguiente caracter del alfabeto: a->c, c->g, g->t, t->a.
  private val getSiguienteCaracter = alfabeto.zip(alfabeto.tail :+ alfabeto.head).toMap

  // ==========================================================================
  // Funciones auxiliares (generacion exhaustiva y busqueda lineal)
  // ==========================================================================

  // Retorna la cadena siguiente a la actual en orden de odometro (el caracter
  // de la izquierda es el primero en avanzar y genera acarreo al dar la vuelta).
  //   subActualCadena    : porcion restante por procesar
  //   subSiguienteCadena : prefijo ya calculado del resultado
  def getSiguienteCadena(
    subActualCadena: Seq[Char],
    subSiguienteCadena: Seq[Char]
  ): Seq[Char] = subActualCadena match {
    case Seq() => Seq()
    case primerCaracter +: resto =>
      val siguienteCaracter = getSiguienteCaracter(primerCaracter)
      // Si era el ultimo caracter del alfabeto, reinicia al primero y propaga el acarreo.
      if (primerCaracter == ultimoCaracterAlfabeto)
        getSiguienteCadena(resto, subSiguienteCadena :+ siguienteCaracter)
      // Si no, avanza este caracter y mantiene intacto el resto de la cadena.
      else
        (subSiguienteCadena :+ siguienteCaracter) ++ resto
  }

  // Genera todas las |alfabeto|^n cadenas posibles de longitud `n`
  // (permitiendo caracteres repetidos).
  def getAlfabetoN(n: Int): Seq[Seq[Char]] = {
    val cadenaFinal   = Seq.fill(n)(ultimoCaracterAlfabeto)
    val cadenaInicial = Seq.fill(n)(primerCaracterAlfabeto)

    // Acumula las cadenas iterando desde `cadenaInicial` hasta `cadenaFinal`.
    def almacenarCadenas(
      cadena: Seq[Char],
      almacenCadenas: Seq[Seq[Char]]
    ): Seq[Seq[Char]] = {
      if (cadena == cadenaFinal) almacenCadenas :+ cadena
      else almacenarCadenas(getSiguienteCadena(cadena, Seq()), almacenCadenas :+ cadena)
    }

    almacenarCadenas(cadenaInicial, Seq())
  }

  // Recorre las cadenas candidatas y retorna la primera aceptada por el oraculo `o`.
  // Si ninguna es aceptada, retorna `Seq()`.
  def encontrarCadena(posiblesCadenas: Seq[Seq[Char]], o: Oraculo): Seq[Char] =
    posiblesCadenas match {
      case Seq() => Seq()
      case posibleCadena +: resto =>
        if (o(posibleCadena)) posibleCadena
        else encontrarCadena(resto, o)
    }

  // ==========================================================================
  // 1. Solucion ingenua
  // ==========================================================================

  // Genera todas las 4^n cadenas posibles de longitud `n` y consulta al oraculo
  // una por una hasta encontrar la secuencia buscada.
  def reconstruirCadenaIngenuo(n: Int, o: Oraculo): Seq[Char] = {
    val alfabetoN = getAlfabetoN(n)
    encontrarCadena(alfabetoN, o)
  }

  // ==========================================================================
  // 2. Solucion mejorada (crecimiento incremental caracter a caracter)
  // ==========================================================================

  // Extiende cada cadena candidata actual agregando cada caracter del alfabeto al final.
  def getSiguientesCadenasCandidatas(
    cadenasCandidatas: Seq[Seq[Char]]
  ): Seq[Seq[Char]] = {
    (for {
      i <- cadenasCandidatas
      j <- alfabeto
    } yield i :+ j).toSeq
  }

  // Filtra las candidatas conservando solo las aceptadas por el oraculo `o`.
  // Si encuentra una cadena valida de longitud `n`, termina de inmediato y la retorna sola.
  def evaluarCadenasCandidatas(
    cadenasCandidatas: Seq[Seq[Char]],
    cadenasCandidatasValidas: Seq[Seq[Char]],
    n: Int,
    o: Oraculo
  ): Seq[Seq[Char]] =
    cadenasCandidatas match {
      case Seq() => cadenasCandidatasValidas
      case cadenaCandidata +: resto =>
        if (o(cadenaCandidata)) {
          if (cadenaCandidata.length == n) Seq(cadenaCandidata)
          else evaluarCadenasCandidatas(resto, cadenasCandidatasValidas :+ cadenaCandidata, n, o)
        } else {
          evaluarCadenasCandidatas(resto, cadenasCandidatasValidas, n, o)
        }
    }

  // Reconstruye la secuencia de longitud `n` haciendo crecer las subcadenas
  // validas un caracter a la vez.
  // Propiedad utilizada: si s = s1 ++ s2, entonces s1 y s2 son subcadenas de s.
  def reconstruirCadenaMejorado(n: Int, o: Oraculo): Seq[Char] = {

    // Repite el ciclo "extender y filtrar" hasta obtener la unica cadena de longitud `n`.
    def reconstruirCadena(subCadenasValidas: Seq[Seq[Char]]): Seq[Char] = {
      if (subCadenasValidas.length == 1 && subCadenasValidas(0).length == n)
        subCadenasValidas(0)
      else {
        val cadenasCandidatas = getSiguientesCadenasCandidatas(subCadenasValidas)
        reconstruirCadena(evaluarCadenasCandidatas(cadenasCandidatas, Seq(), n, o))
      }
    }

    // Inicia la construccion a partir de la cadena vacia.
    reconstruirCadena(Seq(Seq()))
  }

  // ==========================================================================
  // 3 y 4. Soluciones Turbo y Turbo Mejorada (duplicacion de longitud k -> 2k)
  // ==========================================================================

  // Recibe el conjunto `sc` de subcadenas validas de longitud `k` y retorna
  // todas las concatenaciones `s = s1 ++ s2` (con s1, s2 en sc) cuyas
  // subcadenas contiguas de longitud `k` pertenecen todas a `sc`.
  // Como la primera ventana (`s1`) y la ultima (`s2`) ya estan en `sc`, basta
  // validar las `k - 1` ventanas internas obtenidas con `sliding(k)`.
  def filtrar(sc: Seq[Seq[Char]], k: Int): Seq[Seq[Char]] = {
    for {
      s1 <- sc
      s2 <- sc
      s = s1 ++ s2
      if s.sliding(k).drop(1).take(k - 1).forall(w => sc.contains(w))
    } yield s
  }

  // Reconstruye la secuencia de longitud `n` (potencia de 2) duplicando en cada
  // iteracion la longitud de las subcadenas validas (`k = 2, 4, 8, ..., n`).
  // Propiedad utilizada: si s = s1 ++ s2, entonces s1 y s2 son subcadenas de s.
  def reconstruirCadenaTurbo(n: Int, o: Oraculo): Seq[Char] = {
    @scala.annotation.tailrec
    def reconstruir(k: Int, sc: Seq[Seq[Char]]): Seq[Char] = {
      if (k > n || sc.isEmpty) Seq.empty[Char]
      else {
        // Producto cartesiano de `sc` consigo mismo para formar candidatas de longitud `k`.
        val candidatos = for {
          s1 <- sc
          s2 <- sc
        } yield s1 ++ s2

        if (k == n) candidatos.find(o).getOrElse(Seq.empty[Char])
        else reconstruir(k * 2, candidatos.filter(o))
      }
    }

    n match {
      case x if x <= 0 => Seq.empty[Char]
      case 1           => alfabeto.map(Seq(_)).find(o).getOrElse(Seq.empty[Char])
      case _           => reconstruir(2, alfabeto.map(Seq(_)).filter(o))
    }
  }

  // Version mejorada de Turbo: antes de consultar el oraculo, poda las
  // candidatas imposibles usando `filtrar(sc, k / 2)`, reduciendo de forma
  // drastica el numero de llamadas al oraculo.
  def reconstruirCadenaTurboMejorada(n: Int, o: Oraculo): Seq[Char] = {
    @scala.annotation.tailrec
    def reconstruir(k: Int, sc: Seq[Seq[Char]]): Seq[Char] = {
      if (k > n || sc.isEmpty) Seq.empty[Char]
      else {
        val candidatos = filtrar(sc, k / 2)
        if (k == n) candidatos.find(o).getOrElse(Seq.empty[Char])
        else reconstruir(k * 2, candidatos.filter(o))
      }
    }

    n match {
      case x if x <= 0 => Seq.empty[Char]
      case 1           => alfabeto.map(Seq(_)).find(o).getOrElse(Seq.empty[Char])
      case _           => reconstruir(2, alfabeto.map(Seq(_)).filter(o))
    }
  }

  // ==========================================================================
  // 5. Solucion Turbo Acelerada (poda por ventanas con Arbol de Sufijos)
  // ==========================================================================

  // Reconstruye la secuencia de longitud `n` (potencia de 2) combinando:
  //   - Duplicacion de longitud (`k -> 2k`).
  //   - Filtro previo de ventanas deslizantes antes de consultar el oraculo.
  //   - Un arbol de sufijos (`arbolDeSufijos`) para verificar pertenencia de
  //     cada ventana en O(k/2) en lugar de busqueda lineal sobre `sc`.
  def reconstruirCadenaTurboAcelerada(n: Int, o: Oraculo): Seq[Char] = {

    // Recursion que actua como ciclo iterativo sobre la longitud `k`:
    //   k  : longitud de las cadenas candidatas a construir en esta iteracion
    //   sc : subcadenas validas de longitud `k / 2`
    def mientras(k: Int, sc: Seq[Seq[Char]]): Seq[Char] = {
      // Caso base: `k` supero la longitud objetivo `n`.
      if (k > n) Nil
      else {
        // Paso 1: generar todas las concatenaciones posibles de longitud `k`.
        val posibles = (for {
          sc1 <- sc
          sc2 <- sc
        } yield sc1 ++ sc2)

        // Construir el arbol de sufijos con las subcadenas validas de longitud `k / 2`.
        val arbol = arbolDeSufijos(sc)

        // Paso 2: filtro por ventanas deslizantes (antes de llamar al oraculo).
        // Conserva `w` solo si todas sus ventanas contiguas de longitud `k / 2`
        // pertenecen al arbol de sufijos de `sc`.
        val filtroventanas = posibles.filter(w =>
          w.sliding(k / 2).forall(sub => pertenece(sub, arbol))
        )

        // Paso 3: validar las candidatas sobrevivientes contra el oraculo.
        val candidatos = filtroventanas.filter(o)

        // Paso 4: si se alcanzo la longitud `n`, retornar la cadena encontrada;
        // en caso contrario, duplicar `k` y continuar con las nuevas candidatas.
        if (k == n) (if (candidatos.nonEmpty) candidatos.head else Nil)
        else mientras(k * 2, candidatos)
      }
    }

    // Caso base n == 1: el ciclo `mientras` inicia en k = 2, por lo que se
    // evalua directamente cada caracter del alfabeto contra el oraculo.
    if (n == 1) alfabeto.filter(c => o(Seq(c)))
    // Caso general (n >= 2): filtra los caracteres del alfabeto presentes en la
    // cadena objetivo y arranca `mientras` desde k = 2.
    else mientras(2, alfabeto.map(Seq(_)).filter(o))
  }
}
