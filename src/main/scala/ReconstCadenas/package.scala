import ArbolSufijos._
import Oraculo._

package object ReconstCadenas {

  private val ultimoIndexAlfabeto = alfabeto.length - 1
  private val primerCaracterAlfabeto = alfabeto.head
  private val ultimoCaracterAlfabeto = alfabeto.last
  private val getSiguienteCaracter = alfabeto.zip(alfabeto.tail :+ alfabeto.head).toMap

  // ============================================================
  // Funciones auxiliares
  // ============================================================

  def getSiguienteCadena( subActualCadena: Seq[Char],subSiguienteCadena: Seq[Char]): Seq[Char] = subActualCadena match {
    // Retorna la cadena que sigue a la actual segun el alfabeto, como un odometro
    // (el primer caracter de la izquierda es el que avanza primero).
    //   subActualCadena    : parte de la cadena que falta por procesar
    //   subSiguienteCadena : parte ya calculada del resultado
    case Seq() => Seq()
    case primerCaracter +: resto =>
      val siguienteCaracter = getSiguienteCaracter(primerCaracter)
      // Si era el ultimo caracter, vuelve al primero y "lleva uno" a la siguiente posicion
      if (primerCaracter == ultimoCaracterAlfabeto) getSiguienteCadena(resto,subSiguienteCadena :+ siguienteCaracter)
      // Si no, avanza este caracter y conserva el resto igual
      else (subSiguienteCadena :+ siguienteCaracter) ++ resto
  }
  def getAlfabetoN(n:Int): Seq[Seq[Char]] = {
    // Retorna todas las cadenas posibles de longitud n sobre el alfabeto
    // (se permiten caracteres repetidos).
    val cadenaFinal= Seq.fill(n)(ultimoCaracterAlfabeto)
    val cadenaInicial= Seq.fill(n)(primerCaracterAlfabeto)

    // Acumula cadenas desde la inicial hasta llegar a la final
    def almacenarCadenas(cadena:Seq[Char] , almacenCadenas:Seq[Seq[Char]]): Seq[Seq[Char]] = {
      if(cadena==cadenaFinal) almacenCadenas :+ cadena
      else almacenarCadenas(getSiguienteCadena(cadena,Seq()), almacenCadenas :+ cadena)
    }
    almacenarCadenas(cadenaInicial,Seq())
  }
  def encontrarCadena(posiblesCadenas:Seq[Seq[Char]], o:Oraculo):Seq[Char]= posiblesCadenas match {
    // Recorre las cadenas posibles y retorna la primera que el oraculo acepta.
    // Si ninguna es aceptada, retorna Seq().
    case Seq() => Seq()
    case posibleCadena+:resto =>
      if(o(posibleCadena)) posibleCadena
      else encontrarCadena(resto,o)
  }

  // ============================================================
  // Solucion ingenua
  // ============================================================

  def reconstruirCadenaIngenuo(n: Int, o: Oraculo): Seq[Char] = {
    // Genera todas las cadenas de longitud n y le pregunta al oraculo
    // por cada una hasta encontrar la correcta.
    val alfabetoN=getAlfabetoN(n)
    encontrarCadena(alfabetoN,o)
  }

  // ============================================================
  // Solucion mejorada
  // ============================================================

  // Extiende cada cadena con cada caracter del alfabeto
  def getSiguientesCadenasCandidatas(cadenasCandidatas : Seq[Seq[Char]]):Seq[Seq[Char]] = {
    (for{
      i<-cadenasCandidatas
      j<-alfabeto
    } yield i:+j).toSeq
  }

  // Conserva solo las candidatas que el oraculo acepta.
  // Si una aceptada ya tiene longitud n, es la solucion y se retorna sola.
  def evaluarCadenasCandidatas(cadenasCandidatas:Seq[Seq[Char]],cadenasCandidatasValidas: Seq[Seq[Char]] ,n: Int , o:Oraculo) : Seq[Seq[Char]] =
    cadenasCandidatas match {
      case Seq() => cadenasCandidatasValidas
      case cadenaCandidata+:resto =>
        if(o(cadenaCandidata)){
          if(cadenaCandidata.length==n) Seq(cadenaCandidata)
          else evaluarCadenasCandidatas(resto,cadenasCandidatasValidas :+ cadenaCandidata, n, o)
        }
        else {
          evaluarCadenasCandidatas(resto,cadenasCandidatasValidas, n,o)
        }
    }

  def reconstruirCadenaMejorado(n: Int, o: Oraculo): Seq[Char] = {
    // Reconstruye la secuencia de longitud n usando el oraculo o.
    // Propiedad usada: si s = s1 ++ s2, entonces s1 y s2 son subsecuencias de s.
    // Estrategia: hacer crecer las subsecuencias validas un caracter a la vez.


    def reconstruirCadena(subCadenasValidas:Seq[Seq[Char]]) : Seq [Char] = {
      // Repite "extender y filtrar" hasta tener una unica cadena de longitud n

      if(subCadenasValidas.length==1 && subCadenasValidas(0).length ==n ) subCadenasValidas(0)
      else {
        val cadenasCandidatas = getSiguientesCadenasCandidatas(subCadenasValidas)
        reconstruirCadena(evaluarCadenasCandidatas(cadenasCandidatas, Seq(),n,o))
      }
    }
    // Se inicia con la cadena vacia
    reconstruirCadena(Seq(Seq()))
  }

  // ============================================================
  // Soluciones turbo y turbo mejorada
  // ============================================================

  def filtrar(sc: Seq[Seq[Char]], k: Int): Seq[Seq[Char]] = {
    // Recibe un conjunto de cadenas sc de longitud k y devuelve las cadenas s = s1 ++ s2
    // (con s1, s2 en sc) cuyas subcadenas contiguas de longitud k pertenecen todas a sc.
    // Como s1 (primera ventana) y s2 (ultima ventana) ya pertenecen a sc por construccion,
    // basta verificar las k - 1 ventanas internas obtenidas con sliding(k).
    for {
      s1 <- sc
      s2 <- sc
      s = s1 ++ s2
      if s.sliding(k).drop(1).take(k - 1).forall(w => sc.contains(w))
    } yield s
  }

  def reconstruirCadenaTurbo(n: Int, o: Oraculo): Seq[Char] = {
    // Reconstruye la secuencia de longitud n (potencia de 2) usando el oraculo o.
    // Propiedad usada: si s = s1 ++ s2, entonces s1 y s2 son subsecuencias de s.
    @scala.annotation.tailrec
    def reconstruir(k: Int, sc: Seq[Seq[Char]]): Seq[Char] = {
      if (k > n || sc.isEmpty) Seq.empty[Char]
      else {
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

  def reconstruirCadenaTurboMejorada(n: Int, o: Oraculo): Seq[Char] = {
    // Reconstruye la secuencia de longitud n (potencia de 2) usando el oraculo o.
    // Propiedad usada: si s = s1 ++ s2, entonces s1 y s2 son subsecuencias de s.
    // Ademas, filtra candidatas antes de consultar el oraculo para ir mas rapido.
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

  // ============================================================
  // Solucion turbo acelerada
  // ============================================================

  def reconstruirCadenaTurboAcelerada(n: Int, o: Oraculo): Seq[Char] = {
    // Reconstruye la secuencia de longitud n (potencia de 2) usando el oraculo o.
    // Propiedad usada: si s = s1 ++ s2, entonces s1 y s2 son subsecuencias de s.
    // Mejoras:
    //   - Filtra candidatas antes de consultar el oraculo.
    //   - Usa un arbol de sufijos para almacenar y consultar las Seq[Seq[Char]].


    // Recursion que hace las veces de un ciclo "while".
    //   k  : longitud de las cadenas que se van a construir
    //   sc : subsecuencias validas de longitud k/2
    @scala.annotation.tailrec
    def mientras(k: Int, sc: Seq[Seq[Char]]): Seq[Char] = {
      // Arbol de sufijos de las subsecuencias validas
      // Caso base: k supero a n
      if (k > n) Nil
      // Paso 1: generar las posibles candidatas
      else {val posibles = (for {
        // Todas las concatenaciones de dos elementos de sc
          sc1 <- sc
          sc2 <- sc
        } yield sc1 ++ sc2 )
        val arbol = arbolDeSufijos(sc)

        // Paso 2: filtro por ventanas (antes de llamar al oraculo)
        // Revisa todas las ventanas contiguas de longitud k/2 de cada posible
        // y la conserva solo si todas estan en sc.
        // Ejemplo con k = 2: en "ag" las ventanas son "a" y "g",
        // y ambas deben estar en sc, por ejemplo ["a", "c", "g"].
        val filtroventanas = posibles.filter(w => w.sliding(k/2).forall(sub => pertenece(sub,arbol)))

        // Paso 3: filtro con el oraculo
        // Deja solo las que realmente estan en la cadena buscada
        val candidatos = filtroventanas.filter(o)

        // Paso 4: decidir si terminar o continuar
        // Si k == n, se retorna la candidata encontrada (o Nil si no hay ninguna)
        if (k == n) ( if (candidatos.nonEmpty) candidatos.head else Nil)
        // Si no, se duplica k y las candidatas pasan a ser la base del siguiente paso
        else mientras(k*2, candidatos)
      }
    }

    // Arranque
    // Caso n == 1 (tratado aparte por recomendacion de la IA):
    // se retornan los caracteres que el oraculo acepta.
    if (n == 1) alfabeto.filter(c => o(Seq(c)))
    // Caso general:
    //   1. alfabeto.map(Seq(_)) convierte cada caracter en una secuencia:
    //      Seq(Seq('a'), Seq('c'), Seq('g'), Seq('t'))
    //   2. filter(o) descarta los caracteres que no estan en la cadena buscada.
    //      Ejemplo: para "agca" se conservan 'a', 'c', 'g' y se descarta 't'.
    //   3. Se hace la primera llamada a mientras con k = 2.
    else mientras(2, alfabeto.map(Seq(_)).filter(o))

  }
}