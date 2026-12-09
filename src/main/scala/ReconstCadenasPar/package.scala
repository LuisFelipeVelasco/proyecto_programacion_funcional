import common._
import Oraculo._
import ArbolSufijos._
import ReconstCadenas._

package object ReconstCadenasPar {
  // Ahora versiones paralelas

  def reconstruirCadenaIngenuoPar(umbral: Int)(n: Int, o: Oraculo):Seq[Char] = {
    // recibe la longitud de la secuencia que hay que reconstruir (n), y un oraculo para esa secuencia
    // y devuelve la secuencia reconstruida
    // Usa paralelismo de tareas
    val posiblesCadenas=getAlfabetoN(n)

    def reconstruirCadena(posiblesCadenas:Seq[Seq[Char]]):Seq[Char]={
      //recibe la secuencia de cadenas candidatas
      //si la longitud de la secuencia es mayor al umbral se parte en dos para hacer paralelismo de tareas
      //si la longitud es igual o menor al umbral se busca la secuencia del oraculo usando el metodo secuencial
      val cantidadCadenas=posiblesCadenas.length
      if(cantidadCadenas>umbral){
        val (posiblesCadenas1,posiblesCadenas2) = posiblesCadenas.splitAt(cantidadCadenas/2)
        val (resultado1,resultado2) = parallel(reconstruirCadena(posiblesCadenas1),reconstruirCadena(posiblesCadenas2))
        resultado1++resultado2
      }
      else {
        encontrarCadena(posiblesCadenas,o)
      }
    }
    reconstruirCadena(posiblesCadenas)
  }

  def reconstruirCadenaMejoradoPar(umbral: Int)(n: Int, o: Oraculo): Seq[Char] = {
    // recibe la longitud de la secuencia que hay que reconstruir (n), y un oraculo para esa secuencia
    // y devuelve la secuencia reconstruida
    // Usa la propiedad de que si s=s1++s2 entonces s1 y s2 tambien son subsecuencias de s
    // Usa paralelismo de tareas y/o datos

    def evaluarCadenasCandidatasPar(cadenasCandidatas:Seq[Seq[Char]]) : Seq[Seq[Char]] = {
      //recibe la secuencia de cadenas candidatas
      //si la longitud de la secuencia es mayor al umbral se parte en dos para hacer paralelismo de tareas
      //si la longitud es igual o menor al umbral se evalua las cadenas de la forma secuencial.

      val cantidadCadenasCandidatas = cadenasCandidatas.size
      if (cantidadCadenasCandidatas > umbral) {
        val (cadenasCandidatas1, cadenasCandidatas2) = cadenasCandidatas.splitAt(cantidadCadenasCandidatas/2)
        val (cadenasValidas1, cadenasValidas2 )  = parallel(evaluarCadenasCandidatasPar(cadenasCandidatas1),evaluarCadenasCandidatasPar(cadenasCandidatas2))
        cadenasValidas1 ++ cadenasValidas2
      }
      else {
        evaluarCadenasCandidatas(cadenasCandidatas, Seq(), n, o)
      }
    }

    def reconstruirCadena(subCadenasValidas:Seq[Seq[Char]]) : Seq [Char] = {
      // Repite "extender y filtrar" hasta tener una unica cadena de longitud n

      if(subCadenasValidas.length==1 && subCadenasValidas(0).length ==n ) subCadenasValidas(0)
      else {
        val cadenasCandidatas = getSiguientesCadenasCandidatas(subCadenasValidas)
        reconstruirCadena(evaluarCadenasCandidatasPar(cadenasCandidatas))
      }
    }
    // Se inicia con la cadena vacia
    reconstruirCadena(Seq(Seq()))
    }


  def reconstruirCadenaTurboPar(umbral: Int)(n: Int, o: Oraculo): Seq[Char] = {
    // recibe la longitud de la secuencia que hay que reconstruir (n, potencia de 2), y un oraculo para esa secuencia
    // y devuelve la secuencia reconstruida
    // Usa la propiedad de que si s=s1++s2 entonces s1 y s2 tambien son subsecuencias de s
    // Usa paralelismo de tareas (common.parallel) dividiendo SC segun el umbral
    val u = math.max(1, umbral)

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

  def reconstruirCadenaTurboMejoradaPar(umbral: Int)(n: Int, o: Oraculo): Seq[Char] = {
    // recibe la longitud de la secuencia que hay que reconstruir (n, potencia de 2), y un oraculo para esa secuencia
    // y devuelve la secuencia reconstruida
    // Usa la propiedad de que si s=s1++s2 entonces s1 y s2 tambien son subsecuencias de s
    // Usa paralelismo de tareas (common.parallel en filtrarPar) y paralelismo de datos (ParVector via .par)
    val u = math.max(1, umbral)

    def filtrarPar(subSc: Seq[Seq[Char]], todoSc: Seq[Seq[Char]], k: Int): Seq[Seq[Char]] = {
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
        val candidatos =
          if (sc.length <= u) filtrar(sc, k / 2)
          else filtrarPar(sc, sc, k / 2)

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

  def reconstruirCadenaTurboAceleradaPar(umbral: Int)(n: Int, o: Oraculo): Seq[Char] = {
    val alfabeto = Seq('a', 'c', 'g', 't')

    def mientras(k: Int, sc: Seq[Seq[Char]]): Seq[Char] = {
      if (k > n) Nil
      else {
        // se definen como funciones para ejecutarlas en secuencia o en paralelo
        def construirArbol() = arbolDeSufijos(sc)
        def generarPosibles() = for {
          sc1 <- sc
          sc2 <- sc
        } yield sc1 ++ sc2

        val paralelizar = sc.size > umbral

        // Cambio 1: paralelismo de tareas
        val (arbol, posibles) =
          if (paralelizar) parallel(construirArbol(), generarPosibles())
          else (construirArbol(), generarPosibles())

        // todas las ventanas deben estar en sc y el oraculo debe aceptar la cadena
        def esCandidata(w: Seq[Char]): Boolean =
          w.sliding(k / 2).forall(sub => pertenece(sub, arbol)) && o(w)

        // Cambio 2: paralelismo de datos
        val candidatos =
          if (paralelizar) posibles.par.filter(esCandidata).toList
          else posibles.filter(esCandidata)

        if (k == n) candidatos.headOption.getOrElse(Nil)
        else mientras(k * 2, candidatos)
      }
    }

    // caso n = 1: necesario, porque mientras empieza en k = 2
    if (n == 1) alfabeto.filter(c => o(Seq(c)))
    else mientras(2, alfabeto.map(Seq(_)).filter(c => o(c)))
  }
}