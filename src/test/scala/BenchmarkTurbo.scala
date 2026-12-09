import Oraculo._
import ReconstCadenas._
import ReconstCadenasPar._
import org.scalameter._
import secuencias._
import java.util.Locale

object BenchmarkTurbo extends App {

  val costoOraculo = 1

  val medidor = config(
    Key.exec.minWarmupRuns -> 2,
    Key.exec.maxWarmupRuns -> 4,
    Key.exec.benchRuns -> 3,
    Key.verbose -> false
  ) withWarmer (new Warmer.Default)

  def fmt(v: Double): String = String.format(Locale.US, "%.4f", Double.box(v))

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

  // 1. Comparacion de consultas al oraculo sobre secuencias compartidas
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

  // 2. Tabla 6.2.3: reconstruirCadenaTurbo vs. reconstruirCadenaTurboPar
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

  // 3. Tabla 6.2.4: reconstruirCadenaTurboMejorada vs. reconstruirCadenaTurboMejoradaPar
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
}
