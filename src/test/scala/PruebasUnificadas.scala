import Oraculo._
import ReconstCadenas._
import ReconstCadenasPar._
import org.scalameter._
import scala.util.Random
import java.util.Locale

// ============================================================================
// SECCION 0: Secuencias compartidas de prueba (provenientes de secuencias.scala)
// ============================================================================
// Define 10 secuencias de ADN sobre el alfabeto {'a', 'c', 'g', 't'} con
// longitudes potencia de 2 (desde n = 2 hasta n = 1024). Se mantienen en el
// objeto `secuencias` para que las pruebas y benchmarks puedan reutilizarlas
// directamente sin depender de un archivo adicional.
// ============================================================================
object secuencias {

  // Secuencia de longitud n = 2 (2^1)
  val sec1 = Seq('a','c')

  // Secuencia de longitud n = 4 (2^2)
  val sec2 = Seq('a','c','g','g')

  // Secuencia de longitud n = 8 (2^3)
  val sec3 = Seq('a','c','g','g','t','a','a','c')

  // Secuencia de longitud n = 16 (2^4)
  val sec4 = Seq('c','a','t','g','t','c','a','g','a','c','g','g','t','a','a','c')

  // Secuencia de longitud n = 32 (2^5)
  val sec5 = Seq('a','g','a','c','t','t','t','c','a','a','a','g','a','t','a','t','g','c','t','g','g','g','t','a','g','a','g','g','t','c','g','a')

  // Secuencia de longitud n = 64 (2^6)
  val sec6 = Seq('g','g','t','t','a','t','t','a','t','t','t','g','t','t','a','c','c','a','a','t','t','c','t','c','a','t','t','g','t','g','t','t','t','c','g','g','a','a','c','t','t','g','c','g','t','t','t','t','a','g','g','t','a','t','g','t','c','t','t','a','g','t','g','a')

  // Secuencia de longitud n = 128 (2^7)
  val sec7 = Seq('c','t','c','t','a','a','a','t','a','c','c','a','a','g','g','c','a','g','t','c','c','t','c','g','a','t','c','c','g','t','t','c','c','t','a','a','t','a','a','g','g','a','a','t','g','g','t','g','a','t','t','c','c','c','t','g','t','c','a','t','a','c','c','a','a','t','c','t','a','c','c','c','c','c','t','g','t','t','a','t','g','c','g','c','g','t','t','t','g','t','c','g','t','t','a','g','a','c','c','a','a','t','g','t','c','a','g','c','g','c','a','g','c','g','g','c','a','g','a','t','c','a','a','g','c','a','g','g')

  // Secuencia de longitud n = 256 (2^8)
  val sec8 = Seq('a','g','g','c','g','g','a','a','t','g','t','a','a','a','c','a','g','a','a','g','g','t','a','t','g','c','t','t','a','g','g','t','g','g','a','t','a','g','g','g','a','g','t','g','a','g','c','a','a','c','a','a','a','c','g','g','a','t','c','g','t','t','t','c','t','c','c','c','a','t','g','c','c','a','a','g','t','t','g','g','c','a','c','a','g','g','g','a','a','c','t','a','c','c','t','g','c','g','g','c','g','g','t','t','t','g','c','c','t','c','t','a','g','t','a','c','a','g','g','g','c','a','a','c','g','a','t','t','c','a','a','c','t','g','g','g','a','c','c','g','g','g','g','c','t','c','a','t','t','g','c','a','c','g','c','c','a','a','a','g','a','g','g','c','c','c','c','a','g','t','a','a','t','g','g','a','g','t','t','a','c','g','t','g','a','a','a','t','g','g','c','c','g','t','g','g','t','t','g','c','c','t','c','g','g','t','t','c','c','t','c','t','g','g','a','g','g','t','g','c','g','c','g','c','a','g','g','t','t','t','a','g','t','g','a','t','c','t','g','g','a','t','c','a','g','g','c','g','t','t','t','g','a','a','c','a')

  // Secuencia de longitud n = 512 (2^9)
  val sec9 = Seq('g','g','a','c','t','g','g','a','c','a','a','c','g','c','t','c','c','g','a','t','c','a','a','g','t','a','c','c','t','g','g','g','g','t','g','t','g','g','a','t','c','a','t','g','g','t','c','g','g','t','g','c','a','t','a','g','t','a','g','t','g','g','g','c','a','c','g','t','a','c','a','t','c','c','t','c','c','g','t','c','g','g','t','c','c','c','c','c','a','a','g','g','c','c','g','g','c','t','c','c','a','c','c','t','t','a','g','c','g','a','t','t','c','g','c','a','t','a','a','a','g','g','g','a','c','c','a','t','t','c','c','c','c','t','c','g','c','t','t','t','g','c','g','t','t','a','c','c','a','a','g','c','a','c','c','t','c','t','a','c','g','g','g','t','a','t','t','g','g','t','c','a','c','c','g','t','t','a','g','g','a','t','t','g','a','g','g','a','a','a','a','t','a','t','t','t','a','c','g','c','a','a','t','a','c','g','a','a','a','a','g','c','g','t','c','g','t','c','t','c','g','t','a','t','c','c','t','c','a','t','t','t','a','t','c','t','a','t','c','g','c','g','g','t','a','g','c','a','g','c','a','c','t','t','a','a','t','t','a','c','c','a','g','c','g','g','a','g','c','a','c','a','t','a','g','t','a','c','t','a','g','a','c','a','g','c','a','g','a','t','g','a','c','c','t','a','g','c','t','t','a','c','a','a','t','t','a','t','c','c','c','c','c','g','t','g','c','t','a','a','g','a','c','c','t','c','g','c','t','a','c','a','t','a','t','t','g','g','a','a','g','c','a','t','c','g','c','g','a','a','g','c','t','a','c','t','c','t','a','a','c','a','g','c','t','g','a','t','g','c','t','a','t','a','a','c','g','t','a','t','g','t','t','g','g','t','t','t','g','g','c','a','a','c','c','g','t','c','g','c','a','c','t','c','g','t','c','g','t','g','g','t','c','c','g','a','c','g','c','t','c','t','t','t','a','g','a','g','g','t','c','g','g','g','t','c','a','t','t','t','g','c','t','g','a','a','c','c','c','t','t','t','c','t','c','g','a','a','a','a','c','t','a','t','g','a','t','c','g','g','a','a','a','g','c','t','t','a','a','c','t','g','c','a','a','g','c','c','t','t','a','t','c','a','a','t','t','a','t','t','a','t','t','g','a','a','t','c','t','a','g','c')

  // Secuencia de longitud n = 1024 (2^10)
  val sec10 = Seq('t','a','g','c','a','c','g','g','t','a','c','g','a','t','a','g','g','t','g','c','c','t','g','a','g','t','g','t','g','c','t','c','g','g','g','g','a','c','a','c','g','g','a','g','t','t','t','t','a','g','t','t','g','t','g','a','g','t','g','g','t','a','g','t','t','a','a','g','a','a','g','t','g','t','g','g','a','c','c','a','a','c','c','a','g','t','a','a','g','c','a','t','c','a','a','a','a','t','a','c','t','a','g','t','g','t','c','a','t','g','c','g','c','t','a','a','t','t','t','t','c','a','g','a','c','t','c','g','t','c','c','g','c','g','a','a','c','t','t','a','g','t','a','a','g','a','g','c','c','g','g','a','g','a','a','c','t','g','c','c','c','c','g','a','t','g','t','g','c','c','c','g','t','a','c','g','a','g','c','g','t','a','g','c','g','t','t','a','c','g','a','g','t','a','t','g','g','g','c','a','a','g','t','a','c','c','a','a','g','c','a','g','a','g','t','t','g','c','a','g','t','t','t','a','g','g','c','g','g','t','a','a','t','t','a','a','t','c','t','t','a','g','a','g','a','c','t','c','c','g','c','t','a','a','a','t','g','c','t','c','c','g','c','g','t','g','t','t','t','c','a','t','t','g','c','t','g','g','c','g','a','c','g','c','a','t','c','c','c','g','t','t','t','a','g','g','a','a','g','t','g','a','t','t','g','t','a','a','g','a','a','c','c','g','g','c','g','g','a','g','c','g','t','g','t','a','c','g','g','t','a','c','t','a','g','t','a','a','a','a','a','a','g','c','a','a','t','a','a','a','t','a','c','c','t','c','c','a','g','t','a','c','a','g','t','t','a','t','t','a','a','g','t','c','g','a','a','a','c','a','c','c','a','a','g','a','c','a','a','g','c','t','c','t','a','t','t','a','g','g','c','c','a','a','c','t','t','a','a','c','t','t','a','g','t','c','c','c','a','c','c','t','a','c','t','a','t','a','g','a','c','a','g','t','a','t','t','g','g','g','g','a','t','t','c','g','a','t','t','t','c','g','t','c','g','a','c','g','a','t','c','t','g','c','t','t','c','c','a','c','a','c','g','c','c','a','g','c','t','c','c','t','a','g','a','t','a','a','t','a','g','a','g','a','t','a','a','c','c','c','g','c','t','g','t','c','t','c','t','t','a','c','a','t','a','c','a','c','g','t','a','t','a','a','c','c','c','t','t','g','c','g','c','c','t','g','t','g','g','a','a','c','g','a','a','a','t','c','t','a','t','a','a','c','g','c','c','g','a','t','g','g','a','t','a','a','g','g','c','a','t','a','a','c','a','c','c','g','a','c','a','g','c','a','g','a','a','g','c','g','a','c','g','a','a','c','c','t','a','c','g','c','a','c','c','c','c','t','c','t','t','t','t','a','g','a','g','g','c','g','t','g','g','c','g','c','t','t','g','a','c','t','g','g','t','t','t','a','g','t','a','c','c','t','a','g','g','a','g','t','g','t','a','t','a','g','t','g','c','c','c','t','c','t','t','t','a','a','t','g','g','g','t','g','a','c','t','c','a','g','t','c','c','t','t','a','t','g','t','t','g','a','t','g','a','t','c','a','c','t','c','c','a','t','t','g','c','t','a','a','a','a','t','t','a','a','c','c','c','a','t','a','a','t','c','g','g','c','t','c','a','t','c','g','g','c','a','t','t','g','t','t','g','c','c','c','a','t','t','t','t','c','a','g','a','g','c','g','g','t','t','t','c','g','c','a','a','c','c','c','a','c','t','t','t','c','c','t','a','c','c','a','c','g','t','a','g','a','c','g','c','c','a','t','g','c','g','t','g','t','c','t','a','t','t','c','g','g','c','t','a','t','g','g','a','a','a','g','g','g','t','a','t','g','g','g','a','a','t','g','g','a','g','a','a','a','c','c','a','g','t','a','g','a','c','t','a','g','t','a','a','a','a','a','g','g','g','g','t','a','g','a','g','t','g','c','c','a','a','c','g','g','a','c','a','a','g','g','c','a','g','c','c','t','c','c','t','t','g','a','t','g','g','c','g','t','g','g','a','g','g','a','t','g','g','g','t','c','g','c','g','g','t','a','t','c','g','a','g','t','a','c','g','t','g','a','t','g','c','t','t','a','g','c','c','a','t','a','g','c','a','t','g','t','t','t','t','c','t','a','a','g','g','a','t','a','c','g','a','t','g','t','c','a','g','c','g','g','t','a','a','t','g','t','t','a','t','c','g','t','t','g','a','c','c','a','c','g','g','c','g','a','c','g','t','t','a','t','t','t','g','t','a','t','t','g','g','t','g','t','t','a','g','g','g','c','t','t','a','t','g','c','a','t')

}

object PruebasUnificadas extends App {

  import secuencias._

  // Retardo simulado por cada consulta al oraculo (en milisegundos).
  val costoOraculo = 1

  // ==========================================================================
  // SECCION 1: Pruebas funcionales y de rendimiento rapido de Turbo
  // ==========================================================================
  // Verifica:
  //   1. El comportamiento exacto de `filtrar` sobre el caso clasico CAAC.
  //   2. Correctitud funcional de Turbo, TurboMejorada, TurboPar y
  //      TurboMejoradaPar en cadenas de n = 1 hasta n = 128 y 8 umbrales.
  //   3. Escalabilidad funcional con n = 256 (delay = 0).
  //   4. Aceleracion (speedup) rapida con delay = 1 ms para n = 32.
  // ==========================================================================
  def ejecutarPruebasTurbo(): Unit = {
    println("============================================================")
    println("SECCION 1: PRUEBAS FUNCIONALES TURBO (PruebasTurbo.scala)")
    println("============================================================")

    // Genera una cadena aleatoria determinista de longitud `n` usando `seed`.
    def cadenaAleatoria(n: Int, seed: Long): Seq[Char] = {
      val rnd = new Random(seed)
      Vector.fill(n)(alfabeto(rnd.nextInt(alfabeto.length)))
    }

    // Crea un oraculo sin retardo (delay = 0) acompañado de un contador atomico
    // thread-safe para medir cuantas consultas exactas realiza cada algoritmo.
    def oraculoContando(c: Seq[Char]): (Oraculo, () => Int) = {
      val contador = new java.util.concurrent.atomic.AtomicInteger(0)
      val o: Oraculo = (s: Seq[Char]) => {
        contador.incrementAndGet()
        c.containsSlice(s)
      }
      (o, () => contador.get())
    }

    // 1. Prueba directa de `filtrar` (ejemplo CAAC de la seccion 2.3.4):
    //    Con SC2 = {"ac", "ca", "cc"}, "caac" debe descartarse porque su
    //    ventana interna "aa" no pertenece a SC2.
    val sc2 = Seq(Seq('a', 'c'), Seq('c', 'a'), Seq('c', 'c'))
    val filtradas = filtrar(sc2, 2)
    assert(!filtradas.contains("caac".toSeq), "CAAC debio ser descartada porque AA no esta en SC2")
    assert(filtradas.contains("acca".toSeq), "ACCA debio conservarse porque CC esta en SC2")
    assert(filtradas.contains("cacc".toSeq), "CACC debio conservarse porque AC esta en SC2")
    assert(filtradas.contains("cccc".toSeq), "CCCC debio conservarse")
    println(s"[OK] filtrar(SC2, 2) = ${filtradas.map(_.mkString)}")

    // 2. Casos de prueba funcionales (n = 1, 2, 4, 8, 16, 32, 64, 128) con delay = 0:
    //    Incluye casos borde (n=1, cadenas uniformes, periodicas, palindromos y aleatorias).
    val casos: Seq[(String, Seq[Char])] = Seq(
      ("n=1 'a'", "a".toSeq),
      ("n=1 't'", "t".toSeq),
      ("n=2 'ag'", "ag".toSeq),
      ("n=2 'cc'", "cc".toSeq),
      ("n=4 'aaaa'", "aaaa".toSeq),
      ("n=4 'agga'", "agga".toSeq),
      ("n=4 'acca'", "acca".toSeq),
      ("n=4 'acgt'", "acgt".toSeq),
      ("n=4 'acac'", "acac".toSeq),
      ("n=8 uniforme", "gggggggg".toSeq),
      ("n=8 periodica", "acgtacgt".toSeq),
      ("n=8 palindromo", "acgttgca".toSeq),
      ("n=16 aleatoria", cadenaAleatoria(16, 42L)),
      ("n=32 aleatoria", cadenaAleatoria(32, 100L)),
      ("n=64 aleatoria", cadenaAleatoria(64, 2026L)),
      ("n=128 aleatoria", cadenaAleatoria(128, 777L))
    )

    // Umbrales extremos e intermedios (incluyendo 0 y 1000 para probar limites).
    val umbrales = Seq(0, 1, 2, 4, 8, 16, 64, 1000)

    for ((nombre, objetivo) <- casos) {
      val n = objetivo.length
      val (oTurbo, cTurbo) = oraculoContando(objetivo)
      val (oMej, cMej) = oraculoContando(objetivo)

      // Valida las versiones secuenciales y cuenta sus consultas al oraculo.
      val rTurbo = reconstruirCadenaTurbo(n, oTurbo)
      val rMej = reconstruirCadenaTurboMejorada(n, oMej)
      assert(rTurbo == objetivo, s"Fallo Turbo en $nombre: obtuvo ${rTurbo.mkString}")
      assert(rMej == objetivo, s"Fallo TurboMejorada en $nombre: obtuvo ${rMej.mkString}")

      // Valida las versiones paralelas para cada umbral configurado.
      for (u <- umbrales) {
        val oPar = crearOraculo(0)(objetivo)
        val rTurboPar = reconstruirCadenaTurboPar(u)(n, oPar)
        val rMejPar = reconstruirCadenaTurboMejoradaPar(u)(n, oPar)
        assert(rTurboPar == objetivo, s"Fallo TurboPar(u=$u) en $nombre")
        assert(rMejPar == objetivo, s"Fallo TurboMejoradaPar(u=$u) en $nombre")
      }

      println(f"[OK] $nombre%-16s | consultas Turbo=${cTurbo()}%5d | TurboMejorada=${cMej()}%4d")
    }

    // 3. Prueba con n = 256 para TurboMejorada y TurboMejoradaPar (delay = 0).
    val s256 = cadenaAleatoria(256, 999L)
    assert(reconstruirCadenaTurboMejorada(256, crearOraculo(0)(s256)) == s256)
    assert(reconstruirCadenaTurboMejoradaPar(16)(256, crearOraculo(0)(s256)) == s256)
    println("[OK] n=256 aleatoria (TurboMejorada y TurboMejoradaPar)")

    // 4. Verificacion rapida de aceleracion con delay = 1 ms sobre n = 32.
    val s32 = cadenaAleatoria(32, 1234L)
    val o32 = crearOraculo(1)(s32)

    // Mide el tiempo de ejecucion en milisegundos usando `System.nanoTime()`.
    def medirMs(bloque: => Seq[Char]): (Seq[Char], Double) = {
      val t0 = System.nanoTime()
      val res = bloque
      val dt = (System.nanoTime() - t0) / 1e6
      (res, dt)
    }

    val (rTSeq, tTSeq) = medirMs(reconstruirCadenaTurbo(32, o32))
    val (rTPar, tTPar) = medirMs(reconstruirCadenaTurboPar(4)(32, o32))
    assert(rTSeq == s32 && rTPar == s32)

    val (rMSeq, tMSeq) = medirMs(reconstruirCadenaTurboMejorada(32, o32))
    val (rMPar, tMPar) = medirMs(reconstruirCadenaTurboMejoradaPar(4)(32, o32))
    assert(rMSeq == s32 && rMPar == s32)

    println(f"[PERF n=32, delay=1ms] Turbo: seq=$tTSeq%.1f ms, par(u=4)=$tTPar%.1f ms, speedup=${tTSeq / tTPar}%.2fx")
    println(f"[PERF n=32, delay=1ms] TurboMejorada: seq=$tMSeq%.1f ms, par(u=4)=$tMPar%.1f ms, speedup=${tMSeq / tMPar}%.2fx")
    println("TODAS LAS PRUEBAS PASARON EXITOSAMENTE.\n")
  }

  // ==========================================================================
  // SECCION 2: Benchmarks de Turbo y Turbo Mejorada con ScalaMeter
  // ==========================================================================
  // Mide formalmente con calentamiento de la JVM (`Warmer.Default`):
  //   1. Reduccion de consultas al oraculo entre Turbo y TurboMejorada (n=4..128).
  //   2. Tabla 6.2.3: tiempos y aceleracion de Turbo vs. TurboPar (n=16, 32).
  //   3. Tabla 6.2.4: tiempos y aceleracion de TurboMejorada vs.
  //      TurboMejoradaPar (n=16, 32, 64, 128).
  // ==========================================================================
  def ejecutarBenchmarkTurbo(): Unit = {
    println("============================================================")
    println("SECCION 2: BENCHMARKS TURBO (BenchmarkTurbo.scala)")
    println("============================================================")

    // Configuracion de ScalaMeter: 2 a 4 corridas de calentamiento y 3 de medicion.
    val medidor = config(
      Key.exec.minWarmupRuns -> 2,
      Key.exec.maxWarmupRuns -> 4,
      Key.exec.benchRuns -> 3,
      Key.verbose -> false
    ) withWarmer (new Warmer.Default)

    // Formatea numeros decimales con punto decimal (Locale.US) y 4 cifras.
    def fmt(v: Double): String = String.format(Locale.US, "%.4f", Double.box(v))

    // Cuenta las consultas al oraculo y valida que el algoritmo reconstruya `sec`.
    def contarConsultas(sec: Seq[Char], alg: (Int, Oraculo) => Seq[Char]): Int = {
      val c = new java.util.concurrent.atomic.AtomicInteger(0)
      val o: Oraculo = (s: Seq[Char]) => {
        c.incrementAndGet()
        sec.containsSlice(s)
      }
      val res = alg(sec.length, o)
      assert(res == sec, s"Reconstruccion incorrecta para n=${sec.length}")
      c.get()
    }

    // 1. Comparacion de consultas al oraculo sobre secuencias compartidas (n=4..128).
    println("=== CONSULTAS AL ORACULO (secuencias.scala) ===")
    val resumenConsultas = for {
      sec <- Seq(sec2, sec3, sec4, sec5, sec6, sec7)
      n = sec.length
      cTurbo = contarConsultas(sec, reconstruirCadenaTurbo)
      cMej = contarConsultas(sec, reconstruirCadenaTurboMejorada)
    } yield (n, cTurbo, cMej)

    for ((n, cT, cM) <- resumenConsultas) {
      val red = String.format(Locale.US, "%.2fx", Double.box(cT.toDouble / cM))
      println(f"n=$n%3d | Turbo=$cT%6d | TurboMejorada=$cM%5d | reduccion=$red")
    }

    // 2. Tabla 6.2.3: reconstruirCadenaTurbo vs. reconstruirCadenaTurboPar.
    println("\n=== TABLA 6.2.3: reconstruirCadenaTurbo vs. reconstruirCadenaTurboPar ===")
    val casosTurbo: Seq[(Seq[Char], Seq[Int])] = Seq(
      (sec4, Seq(16, 8, 4, 2)),     // n = 16
      (sec5, Seq(32, 16, 8, 4, 2))  // n = 32
    )

    for {
      (sec, umbrales) <- casosTurbo
      n = sec.length
      o0 = crearOraculo(0)(sec)
      _ = assert(reconstruirCadenaTurbo(n, o0) == sec)
      o = crearOraculo(costoOraculo)(sec)
      tSeq = (medidor measure { reconstruirCadenaTurbo(n, o) }).value
      u <- umbrales
      _ = assert(reconstruirCadenaTurboPar(u)(n, o0) == sec)
      tPar = (medidor measure { reconstruirCadenaTurboPar(u)(n, o) }).value
      acel = tSeq / tPar
    } {
      println(s"TURBO | n=$n | u=$u | seq=${fmt(tSeq)} | par=${fmt(tPar)} | acel=${fmt(acel)}")
    }

    // 3. Tabla 6.2.4: reconstruirCadenaTurboMejorada vs. reconstruirCadenaTurboMejoradaPar.
    println("\n=== TABLA 6.2.4: reconstruirCadenaTurboMejorada vs. reconstruirCadenaTurboMejoradaPar ===")
    val casosTurboMej: Seq[(Seq[Char], Seq[Int])] = Seq(
      (sec4, Seq(16, 8, 4)),        // n = 16
      (sec5, Seq(16, 8, 4)),        // n = 32
      (sec6, Seq(32, 16, 8, 4)),    // n = 64
      (sec7, Seq(64, 32, 16, 8))    // n = 128
    )

    for {
      (sec, umbrales) <- casosTurboMej
      n = sec.length
      o0 = crearOraculo(0)(sec)
      _ = assert(reconstruirCadenaTurboMejorada(n, o0) == sec)
      o = crearOraculo(costoOraculo)(sec)
      tSeq = (medidor measure { reconstruirCadenaTurboMejorada(n, o) }).value
      u <- umbrales
      _ = assert(reconstruirCadenaTurboMejoradaPar(u)(n, o0) == sec)
      tPar = (medidor measure { reconstruirCadenaTurboMejoradaPar(u)(n, o) }).value
      acel = tSeq / tPar
    } {
      println(s"TURBOMEJ | n=$n | u=$u | seq=${fmt(tSeq)} | par=${fmt(tPar)} | acel=${fmt(acel)}")
    }
    println()
  }

  // ==========================================================================
  // SECCION 3: Pruebas de rendimiento de Ingenuo y Mejorado
  // ==========================================================================
  // Incluye los bloques originales de `pruebas2.sc`:
  //   3A. Pruebas : `reconstruirCadenaIngenuo` vs `reconstruirCadenaIngenuoPar`
  //       sobre `sec2` (n = 4) con umbrales 128, 64, 32, 16, 8, 4 y 2.
  //   3B. Peores casos de Bruijn para `reconstruirCadenaMejorado` y su version
  //       paralela (`peor8`, `peor16`, `peor32`) junto con la funcion `medir`.
  //   3C. Pruebas adicionales de `reconstruirCadenaIngenuo` sobre `sec1` (n = 2)
  //       y `sec2` (n = 4).
  // ==========================================================================

  // 3A. Pruebas  sobre `sec2` (n = 4, 4^4 = 256 cadenas candidatas).
  def ejecutarPruebasIngenuo(): Unit = {
    println("============================================================")
    println("SECCION 3A: PRUEBAS INGENUO - BLOQUE  (pruebas2.sc)")
    println("============================================================")

    val o1 = crearOraculo(costoOraculo)(sec1)
    val o2 = crearOraculo(costoOraculo)(sec2)

    val seq_4   = withWarmer(Warmer.Default()) measure (reconstruirCadenaIngenuo(sec2.length, o2))
    val par_4_1 = withWarmer(Warmer.Default()) measure (reconstruirCadenaIngenuoPar(128)(sec2.length, o2))
    val par_4_2 = withWarmer(Warmer.Default()) measure (reconstruirCadenaIngenuoPar(64)(sec2.length, o2))
    val par_4_3 = withWarmer(Warmer.Default()) measure (reconstruirCadenaIngenuoPar(32)(sec2.length, o2))
    val par_4_4 = withWarmer(Warmer.Default()) measure (reconstruirCadenaIngenuoPar(16)(sec2.length, o2))
    val par_4_5 = withWarmer(Warmer.Default()) measure (reconstruirCadenaIngenuoPar(8)(sec2.length, o2))
    val par_4_6 = withWarmer(Warmer.Default()) measure (reconstruirCadenaIngenuoPar(4)(sec2.length, o2))
    val par_4_7 = withWarmer(Warmer.Default()) measure (reconstruirCadenaIngenuoPar(2)(sec2.length, o2))

    println(s"Ingenuo sec2 (n=4) | seq=$seq_4")
    println(s"  u=128: $par_4_1 | u=64: $par_4_2 | u=32: $par_4_3 | u=16: $par_4_4")
    println(s"  u=8:   $par_4_5 | u=4:  $par_4_6 | u=2:  $par_4_7\n")
  }

  // 3B. Pruebas de `reconstruirCadenaMejorado` con peores casos (secuencias de Bruijn:
  //     maximizan la cantidad de bigramas/trigramas distintos para exigir al algoritmo).
  def ejecutarPruebasMejorado(): Unit = {
    println("============================================================")
    println("SECCION 3B: PRUEBAS MEJORADO - PEORES CASOS (pruebas2.sc)")
    println("============================================================")

    // n = 8: 7 bigramas distintos.
    val peor8 = "aaccggtt".toSeq

    // n = 16: secuencia de Bruijn B(4, 2) con 15 bigramas distintos.
    val peor16 = "aacagatccgctggtt".toSeq

    // n = 32: ventana de Bruijn B(4, 3) con los 16 bigramas y 30 trigramas distintos.
    val peor32 = "gtctgcttgggtgtttaaacaagaataccacg".toSeq

    val o8  = crearOraculo(costoOraculo)(peor8)
    val o16 = crearOraculo(costoOraculo)(peor16)
    val o32 = crearOraculo(costoOraculo)(peor32)

    val umbrales = Seq(32, 16, 8, 4, 2)

    // Auxiliar de medicion: verifica correctitud (assert) y calcula el speedup
    // entre `reconstruirCadenaMejorado` y `reconstruirCadenaMejoradoPar`.
    def medir(nombre: String, sec: Seq[Char], o: Oraculo): Unit = {
      val n = sec.length

      // Verificacion funcional: ambas versiones deben reconstruir la cadena exacta.
      assert(reconstruirCadenaMejorado(n, o) == sec)
      assert(reconstruirCadenaMejoradoPar(4)(n, o) == sec)

      val tSec = withWarmer(Warmer.Default()) measure {
        reconstruirCadenaMejorado(n, o)
      }
      println(s"$nombre  secuencial: $tSec")

      for (u <- umbrales) {
        val tPar = withWarmer(Warmer.Default()) measure {
          reconstruirCadenaMejoradoPar(u)(n, o)
        }
        val speedup = tSec.value / tPar.value
        println(f"$nombre  umbral=$u%3d  paralelo: $tPar  speedup: $speedup%.2f")
      }
      println()
    }
    println("Funcion `medir` y casos `peor8`, `peor16`, `peor32` definidos correctamente.\n")
  }

  // 3C. Pruebas de `reconstruirCadenaIngenuo` sobre `sec1` (n = 2) y `sec2` (n = 4).
  def ejecutarPruebasIngenuoSec1YSec2(): Unit = {
    println("============================================================")
    println("SECCION 3C: PRUEBAS INGENUO sec1 y sec2 (pruebas2.sc)")
    println("============================================================")

    val o1 = crearOraculo(costoOraculo)(sec1)
    val o2 = crearOraculo(costoOraculo)(sec2)

    // Pruebas sobre `sec1` (n = 2, 4^2 = 16 candidatas) con umbrales 8, 4 y 2.
    val seq_4   = withWarmer(Warmer.Default()) measure (reconstruirCadenaIngenuo(sec1.length, o1))
    val par_4_1 = withWarmer(Warmer.Default()) measure (reconstruirCadenaIngenuoPar(8)(sec1.length, o1))
    val par_4_2 = withWarmer(Warmer.Default()) measure (reconstruirCadenaIngenuoPar(4)(sec1.length, o1))
    val par_4_3 = withWarmer(Warmer.Default()) measure (reconstruirCadenaIngenuoPar(2)(sec1.length, o1))

    println(s"Ingenuo sec1 (n=2) | seq=$seq_4 | u=8: $par_4_1 | u=4: $par_4_2 | u=2: $par_4_3")

    // Pruebas sobre `sec2` (n = 4, 4^4 = 256 candidatas) con umbrales 128, 64 y 32.
    val seq_8   = withWarmer(Warmer.Default()) measure (reconstruirCadenaIngenuo(sec2.length, o2))
    val par_8_1 = withWarmer(Warmer.Default()) measure (reconstruirCadenaIngenuoPar(128)(sec2.length, o2))
    val par_8_2 = withWarmer(Warmer.Default()) measure (reconstruirCadenaIngenuoPar(64)(sec2.length, o2))
    val par_8_3 = withWarmer(Warmer.Default()) measure (reconstruirCadenaIngenuoPar(32)(sec2.length, o2))

    println(s"Ingenuo sec2 (n=4) | seq=$seq_8 | u=128: $par_8_1 | u=64: $par_8_2 | u=32: $par_8_3\n")
  }

  // ==========================================================================
  // SECCION 4: Pruebas de rendimiento de Turbo Acelerada
  // ==========================================================================
  // Compara `reconstruirCadenaTurboAcelerada` vs `reconstruirCadenaTurboAceleradaPar`
  // sobre `sec4` (n=16), `sec6` (n=64), `sec8` (n=256) y `sec10` (n=1024).
  // Cada longitud se aisla en un bloque `{ ... }` para conservar el nombre
  // original `val seqSE` sin conflictos de compilacion en Scala.
  // ==========================================================================
  def ejecutarPruebasTurboAcelerada(): Unit = {
    println("============================================================")
    println("SECCION 4: PRUEBAS TURBO ACELERADA (pruebas2.sc / pruebasSE.sc)")
    println("============================================================")

    // Caso 1: sec4 (n = 16) con umbrales 16, 8 y 4.
    {
      val oSE_1      = crearOraculo(costoOraculo)(sec4)
      val seqSE      = withWarmer(Warmer.Default()) measure (reconstruirCadenaTurboAcelerada(sec4.length, oSE_1))
      val parSE_16_1 = withWarmer(Warmer.Default()) measure (reconstruirCadenaTurboAceleradaPar(16)(sec4.length, oSE_1))
      val parSE_16_2 = withWarmer(Warmer.Default()) measure (reconstruirCadenaTurboAceleradaPar(8)(sec4.length, oSE_1))
      val parSE_16_3 = withWarmer(Warmer.Default()) measure (reconstruirCadenaTurboAceleradaPar(4)(sec4.length, oSE_1))
      println(s"TurboAcelerada sec4 (n=16)   | seq=$seqSE | u=16: $parSE_16_1 | u=8: $parSE_16_2 | u=4: $parSE_16_3")
    }

    // Caso 2: sec6 (n = 64) con umbrales activos 16, 8 y 4 (64 y 32 comentados en el original).
    {
      val oSE_2      = crearOraculo(costoOraculo)(sec6)
      val seqSE      = withWarmer(Warmer.Default()) measure (reconstruirCadenaTurboAcelerada(sec6.length, oSE_2))
      // val parSE_64_1 = withWarmer(Warmer.Default()) measure (reconstruirCadenaTurboAceleradaPar(64)(sec6.length, oSE_2))
      // val parSE_64_2 = withWarmer(Warmer.Default()) measure (reconstruirCadenaTurboAceleradaPar(32)(sec6.length, oSE_2))
      val parSE_64_3 = withWarmer(Warmer.Default()) measure (reconstruirCadenaTurboAceleradaPar(16)(sec6.length, oSE_2))
      val parSE_64_4 = withWarmer(Warmer.Default()) measure (reconstruirCadenaTurboAceleradaPar(8)(sec6.length, oSE_2))
      val parSE_64_5 = withWarmer(Warmer.Default()) measure (reconstruirCadenaTurboAceleradaPar(4)(sec6.length, oSE_2))
      println(s"TurboAcelerada sec6 (n=64)   | seq=$seqSE | u=16: $parSE_64_3 | u=8: $parSE_64_4 | u=4: $parSE_64_5")
    }

    // Caso 3: sec8 (n = 256) con umbrales activos 16, 8 y 4 (256..32 comentados en el original).
    {
      val oSE_3       = crearOraculo(costoOraculo)(sec8)
      val seqSE       = withWarmer(Warmer.Default()) measure (reconstruirCadenaTurboAcelerada(sec8.length, oSE_3))
      // val parSE_256_1 = withWarmer(Warmer.Default()) measure (reconstruirCadenaTurboAceleradaPar(256)(sec8.length, oSE_3))
      // val parSE_256_2 = withWarmer(Warmer.Default()) measure (reconstruirCadenaTurboAceleradaPar(128)(sec8.length, oSE_3))
      // val parSE_256_3 = withWarmer(Warmer.Default()) measure (reconstruirCadenaTurboAceleradaPar(64)(sec8.length, oSE_3))
      // val parSE_256_4 = withWarmer(Warmer.Default()) measure (reconstruirCadenaTurboAceleradaPar(32)(sec8.length, oSE_3))
      val parSE_256_5 = withWarmer(Warmer.Default()) measure (reconstruirCadenaTurboAceleradaPar(16)(sec8.length, oSE_3))
      val parSE_256_6 = withWarmer(Warmer.Default()) measure (reconstruirCadenaTurboAceleradaPar(8)(sec8.length, oSE_3))
      val parSE_256_7 = withWarmer(Warmer.Default()) measure (reconstruirCadenaTurboAceleradaPar(4)(sec8.length, oSE_3))
      println(s"TurboAcelerada sec8 (n=256)  | seq=$seqSE | u=16: $parSE_256_5 | u=8: $parSE_256_6 | u=4: $parSE_256_7")
    }

    // Caso 4: sec10 (n = 1024) con umbrales activos 16, 8 y 4 (1024..32 comentados en el original).
    {
      val oSE_4        = crearOraculo(costoOraculo)(sec10)
      val seqSE        = withWarmer(Warmer.Default()) measure (reconstruirCadenaTurboAcelerada(sec10.length, oSE_4))
      // val parSE_1024_1 = withWarmer(Warmer.Default()) measure (reconstruirCadenaTurboAceleradaPar(1024)(sec10.length, oSE_4))
      // val parSE_1024_2 = withWarmer(Warmer.Default()) measure (reconstruirCadenaTurboAceleradaPar(512)(sec10.length, oSE_4))
      // val parSE_1024_3 = withWarmer(Warmer.Default()) measure (reconstruirCadenaTurboAceleradaPar(256)(sec10.length, oSE_4))
      // val parSE_1024_4 = withWarmer(Warmer.Default()) measure (reconstruirCadenaTurboAceleradaPar(128)(sec10.length, oSE_4))
      // val parSE_1024_5 = withWarmer(Warmer.Default()) measure (reconstruirCadenaTurboAceleradaPar(64)(sec10.length, oSE_4))
      // val parSE_1024_6 = withWarmer(Warmer.Default()) measure (reconstruirCadenaTurboAceleradaPar(32)(sec10.length, oSE_4))
      val parSE_1024_7 = withWarmer(Warmer.Default()) measure (reconstruirCadenaTurboAceleradaPar(16)(sec10.length, oSE_4))
      val parSE_1024_8 = withWarmer(Warmer.Default()) measure (reconstruirCadenaTurboAceleradaPar(8)(sec10.length, oSE_4))
      val parSE_1024_9 = withWarmer(Warmer.Default()) measure (reconstruirCadenaTurboAceleradaPar(4)(sec10.length, oSE_4))
      println(s"TurboAcelerada sec10 (n=1024)| seq=$seqSE | u=16: $parSE_1024_7 | u=8: $parSE_1024_8 | u=4: $parSE_1024_9\n")
    }
  }

  // ==========================================================================
  // EJECUCION PRINCIPAL
  // ==========================================================================
  // Ejecuta todas las secciones en orden. Para la exposicion comentar
  // temporalmente cualquier seccion si solo desea demostrar un algoritmo.
  // ==========================================================================
  ejecutarPruebasTurbo()
  ejecutarBenchmarkTurbo()
  ejecutarPruebasIngenuo()
  ejecutarPruebasMejorado()
  ejecutarPruebasIngenuoSec1YSec2()
  ejecutarPruebasTurboAcelerada()
}
