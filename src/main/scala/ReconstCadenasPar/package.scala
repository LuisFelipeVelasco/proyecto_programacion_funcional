import common._
import Oraculo._
import ArbolSufijos._
import ReconstCadenas._

// ============================================================================
// Paquete ReconstCadenasPar
// ============================================================================
// Versiones paralelas de los cinco algoritmos de reconstruccion de cadenas.
// Todas reciben un parametro `umbral` que determina el tamano minimo a partir
// del cual se activa la ejecucion paralela (evitando sobrecosto de hilos en
// subproblemas pequeños).
// ============================================================================
package object ReconstCadenasPar {

  // ==========================================================================
  // 1. Solucion ingenua paralela (paralelismo de tareas)
  // ==========================================================================

  // Genera todas las 4^n cadenas de longitud `n` y divide el espacio de busqueda
  // recursivamente en dos mitades con `common.parallel` mientras el tamano
  // supere `umbral`; por debajo del umbral busca secuencialmente con `encontrarCadena`.
  def reconstruirCadenaIngenuoPar(umbral: Int)(n: Int, o: Oraculo): Seq[Char] = {
    val posiblesCadenas = getAlfabetoN(n)

    def reconstruirCadena(posiblesCadenas: Seq[Seq[Char]]): Seq[Char] = {
      val cantidadCadenas = posiblesCadenas.length
      if (cantidadCadenas > umbral) {
        val (posiblesCadenas1, posiblesCadenas2) = posiblesCadenas.splitAt(cantidadCadenas / 2)
        val (resultado1, resultado2) = parallel(
          reconstruirCadena(posiblesCadenas1),
          reconstruirCadena(posiblesCadenas2)
        )
        resultado1 ++ resultado2
      } else {
        encontrarCadena(posiblesCadenas, o)
      }
    }

    reconstruirCadena(posiblesCadenas)
  }

  // ==========================================================================
  // 2. Solucion mejorada paralela (paralelismo de tareas)
  // ==========================================================================

  // Extiende las subcadenas validas un caracter a la vez y evalua las
  // candidatas en paralelo dividiendo la lista por mitades con `common.parallel`
  // hasta alcanzar `umbral`.
  def reconstruirCadenaMejoradoPar(umbral: Int)(n: Int, o: Oraculo): Seq[Char] = {

    // Evalua el lote de candidatas dividiendolo recursivamente si supera `umbral`.
    def evaluarCadenasCandidatasPar(cadenasCandidatas: Seq[Seq[Char]]): Seq[Seq[Char]] = {
      val cantidadCadenasCandidatas = cadenasCandidatas.size
      if (cantidadCadenasCandidatas > umbral) {
        val (cadenasCandidatas1, cadenasCandidatas2) =
          cadenasCandidatas.splitAt(cantidadCadenasCandidatas / 2)
        val (cadenasValidas1, cadenasValidas2) = parallel(
          evaluarCadenasCandidatasPar(cadenasCandidatas1),
          evaluarCadenasCandidatasPar(cadenasCandidatas2)
        )
        cadenasValidas1 ++ cadenasValidas2
      } else {
        evaluarCadenasCandidatas(cadenasCandidatas, Seq(), n, o)
      }
    }

    // Repite "extender y evaluar en paralelo" hasta obtener la unica cadena de longitud `n`.
    def reconstruirCadena(subCadenasValidas: Seq[Seq[Char]]): Seq[Char] = {
      if (subCadenasValidas.length == 1 && subCadenasValidas(0).length == n)
        subCadenasValidas(0)
      else {
        val cadenasCandidatas = getSiguientesCadenasCandidatas(subCadenasValidas)
        reconstruirCadena(evaluarCadenasCandidatasPar(cadenasCandidatas))
      }
    }

    // Inicia la construccion a partir de la cadena vacia.
    reconstruirCadena(Seq(Seq()))
  }

  // ==========================================================================
  // 3. Solucion turbo paralela (paralelismo de tareas)
  // ==========================================================================

  // Reconstruye la secuencia de longitud `n` (potencia de 2) paralelizando la
  // evaluacion de los pares `s1 ++ s2` mediante `common.parallel`, particionando
  // el conjunto `sc` segun el umbral efectivo `u = math.max(1, umbral)`.
  def reconstruirCadenaTurboPar(umbral: Int)(n: Int, o: Oraculo): Seq[Char] = {
    // Asegura un umbral minimo de 1 para evitar recursion infinita si `umbral <= 0`.
    val u = math.max(1, umbral)

    // Evalua en paralelo todas las concatenaciones `s1 ++ s2` con `s1` en `subSc`
    // y `s2` en `todoSc`, retornando las aceptadas por el oraculo `o`.
    def evaluarPares(subSc: Seq[Seq[Char]], todoSc: Seq[Seq[Char]]): Seq[Seq[Char]] = {
      if (subSc.length <= u) {
        for {
          s1 <- subSc
          s2 <- todoSc
          s = s1 ++ s2
          if o(s)
        } yield s
      } else {
        val (izq, der) = subSc.splitAt(subSc.length / 2)
        val (resIzq, resDer) = parallel(
          evaluarPares(izq, todoSc),
          evaluarPares(der, todoSc)
        )
        resIzq ++ resDer
      }
    }

    // En la iteracion final (`k == n`), busca en paralelo la primera cadena
    // aceptada por el oraculo y combina los `Option` con `orElse`.
    def buscarPar(subSc: Seq[Seq[Char]], todoSc: Seq[Seq[Char]]): Option[Seq[Char]] = {
      if (subSc.length <= u) {
        (for {
          s1 <- subSc
          s2 <- todoSc
        } yield s1 ++ s2).find(o)
      } else {
        val (izq, der) = subSc.splitAt(subSc.length / 2)
        val (resIzq, resDer) = parallel(
          buscarPar(izq, todoSc),
          buscarPar(der, todoSc)
        )
        resIzq.orElse(resDer)
      }
    }

    @scala.annotation.tailrec
    def reconstruir(k: Int, sc: Seq[Seq[Char]]): Seq[Char] = {
      if (k > n || sc.isEmpty) Seq.empty[Char]
      else if (k == n) buscarPar(sc, sc).getOrElse(Seq.empty[Char])
      else reconstruir(k * 2, evaluarPares(sc, sc))
    }

    n match {
      case x if x <= 0 => Seq.empty[Char]
      case 1           => alfabeto.map(Seq(_)).find(o).getOrElse(Seq.empty[Char])
      case _           => reconstruir(2, alfabeto.map(Seq(_)).filter(o))
    }
  }

  // ==========================================================================
  // 4. Solucion turbo mejorada paralela (paralelismo de tareas + datos)
  // ==========================================================================

  // Combina dos niveles de paralelismo cuando `sc.length > u`:
  //   - Paralelismo de tareas (`common.parallel`) en `filtrarPar` para podar
  //     ventanas deslizantes antes de consultar al oraculo.
  //   - Paralelismo de datos (`.toVector.par`) para evaluar las candidatas
  //     sobrevivientes contra el oraculo `o`.
  def reconstruirCadenaTurboMejoradaPar(umbral: Int)(n: Int, o: Oraculo): Seq[Char] = {
    val u = math.max(1, umbral)

    // Version paralela de `filtrar`: divide `subSc` por mitades hasta `<= u`.
    def filtrarPar(
      subSc: Seq[Seq[Char]],
      todoSc: Seq[Seq[Char]],
      k: Int
    ): Seq[Seq[Char]] = {
      if (subSc.length <= u) {
        for {
          s1 <- subSc
          s2 <- todoSc
          s = s1 ++ s2
          if s.sliding(k).drop(1).take(k - 1).forall(w => todoSc.contains(w))
        } yield s
      } else {
        val (izq, der) = subSc.splitAt(subSc.length / 2)
        val (resIzq, resDer) = parallel(
          filtrarPar(izq, todoSc, k),
          filtrarPar(der, todoSc, k)
        )
        resIzq ++ resDer
      }
    }

    @scala.annotation.tailrec
    def reconstruir(k: Int, sc: Seq[Seq[Char]]): Seq[Char] = {
      if (k > n || sc.isEmpty) Seq.empty[Char]
      else {
        // Paso 1: filtrado de ventanas (secuencial o paralelo segun `u`).
        val candidatos =
          if (sc.length <= u) filtrar(sc, k / 2)
          else filtrarPar(sc, sc, k / 2)

        // Paso 2: consulta al oraculo (usando `ParVector` si `sc.length > u`).
        if (k == n) {
          if (sc.length <= u) candidatos.find(o).getOrElse(Seq.empty[Char])
          else candidatos.toVector.par.find(o).getOrElse(Seq.empty[Char])
        } else {
          val siguientes =
            if (sc.length <= u) candidatos.filter(o)
            else candidatos.toVector.par.filter(o).seq
          reconstruir(k * 2, siguientes)
        }
      }
    }

    n match {
      case x if x <= 0 => Seq.empty[Char]
      case 1           => alfabeto.map(Seq(_)).find(o).getOrElse(Seq.empty[Char])
      case _           => reconstruir(2, alfabeto.map(Seq(_)).filter(o))
    }
  }

  // ==========================================================================
  // 5. Solucion turbo acelerada paralela (arbol de sufijos + tareas + datos)
  // ==========================================================================

  // Paraleliza `reconstruirCadenaTurboAcelerada` cuando `sc.size > umbral`:
  //   - Paralelismo de tareas (`common.parallel`): construye el arbol de sufijos
  //     y genera el producto cartesiano `posibles` de forma simultanea.
  //   - Paralelismo de datos (`posibles.par.filter`): valida simultaneamente
  //     las ventanas en el arbol de sufijos y las consultas al oraculo.
  def reconstruirCadenaTurboAceleradaPar(umbral: Int)(n: Int, o: Oraculo): Seq[Char] = {
    val alfabeto = Seq('a', 'c', 'g', 't')

    def mientras(k: Int, sc: Seq[Seq[Char]]): Seq[Char] = {
      if (k > n) Nil
      else {
        // Se encapsulan como funciones para poder invocarlas en secuencia o con `parallel`.
        def construirArbol() = arbolDeSufijos(sc)
        def generarPosibles() = for {
          sc1 <- sc
          sc2 <- sc
        } yield sc1 ++ sc2

        val paralelizar = sc.size > umbral

        // Fase 1 (paralelismo de tareas): arbol de sufijos y candidatas en paralelo.
        val (arbol, posibles) =
          if (paralelizar) parallel(construirArbol(), generarPosibles())
          else (construirArbol(), generarPosibles())

        // Predicado combinado: todas las ventanas de longitud k/2 deben existir
        // en el arbol de sufijos y, solo entonces (cortocircuito &&), se consulta `o(w)`.
        def esCandidata(w: Seq[Char]): Boolean =
          w.sliding(k / 2).forall(sub => pertenece(sub, arbol)) && o(w)

        // Fase 2 (paralelismo de datos): filtrado de candidatas en paralelo o secuencial.
        val candidatos =
          if (paralelizar) posibles.par.filter(esCandidata).toList
          else posibles.filter(esCandidata)

        if (k == n) candidatos.headOption.getOrElse(Nil)
        else mientras(k * 2, candidatos)
      }
    }

    // Caso base n == 1: necesario porque `mientras` inicia en k = 2.
    if (n == 1) alfabeto.filter(c => o(Seq(c)))
    else mientras(2, alfabeto.map(Seq(_)).filter(c => o(c)))
  }
}
