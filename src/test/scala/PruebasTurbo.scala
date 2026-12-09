import Oraculo._
import ReconstCadenas._
import ReconstCadenasPar._
import scala.util.Random

object PruebasTurbo extends App {

  def cadenaAleatoria(n: Int, seed: Long): Seq[Char] = {
    val rnd = new Random(seed)
    Vector.fill(n)(alfabeto(rnd.nextInt(alfabeto.length)))
  }

  def oraculoContando(c: Seq[Char]): (Oraculo, () => Int) = {
    val contador = new java.util.concurrent.atomic.AtomicInteger(0)
    val o: Oraculo = (s: Seq[Char]) => {
      contador.incrementAndGet()
      c.containsSlice(s)
    }
    (o, () => contador.get())
  }

  // 1. Prueba directa de filtrar (ejemplo CAAC de la seccion 2.3.4)
  val sc2 = Seq(Seq('a', 'c'), Seq('c', 'a'), Seq('c', 'c'))
  val filtradas = filtrar(sc2, 2)
  assert(!filtradas.contains("caac".toSeq), "CAAC debio ser descartada porque AA no esta en SC2")
  assert(filtradas.contains("acca".toSeq), "ACCA debio conservarse porque CC esta en SC2")
  assert(filtradas.contains("cacc".toSeq), "CACC debio conservarse porque AC esta en SC2")
  assert(filtradas.contains("cccc".toSeq), "CCCC debio conservarse")
  println(s"[OK] filtrar(SC2, 2) = ${filtradas.map(_.mkString)}")

  // 2. Casos de prueba funcionales (n = 1, 2, 4, 8, 16, 32, 64) con delay = 0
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

  val umbrales = Seq(0, 1, 2, 4, 8, 16, 64, 1000)

  for ((nombre, objetivo) <- casos) {
    val n = objetivo.length
    val (oTurbo, cTurbo) = oraculoContando(objetivo)
    val (oMej, cMej) = oraculoContando(objetivo)

    val rTurbo = reconstruirCadenaTurbo(n, oTurbo)
    val rMej = reconstruirCadenaTurboMejorada(n, oMej)
    assert(rTurbo == objetivo, s"Fallo Turbo en $nombre: obtuvo ${rTurbo.mkString}")
    assert(rMej == objetivo, s"Fallo TurboMejorada en $nombre: obtuvo ${rMej.mkString}")

    for (u <- umbrales) {
      val oPar = crearOraculo(0)(objetivo)
      val rTurboPar = reconstruirCadenaTurboPar(u)(n, oPar)
      val rMejPar = reconstruirCadenaTurboMejoradaPar(u)(n, oPar)
      assert(rTurboPar == objetivo, s"Fallo TurboPar(u=$u) en $nombre")
      assert(rMejPar == objetivo, s"Fallo TurboMejoradaPar(u=$u) en $nombre")
    }

    println(f"[OK] $nombre%-16s | consultas Turbo=${cTurbo()}%5d | TurboMejorada=${cMej()}%4d")
  }

  // 3. Prueba con n = 256 para TurboMejorada y TurboMejoradaPar (delay = 0)
  val s256 = cadenaAleatoria(256, 999L)
  assert(reconstruirCadenaTurboMejorada(256, crearOraculo(0)(s256)) == s256)
  assert(reconstruirCadenaTurboMejoradaPar(16)(256, crearOraculo(0)(s256)) == s256)
  println("[OK] n=256 aleatoria (TurboMejorada y TurboMejoradaPar)")

  // 4. Verificacion rapida de aceleracion con delay = 1 ms
  val s32 = cadenaAleatoria(32, 1234L)
  val o32 = crearOraculo(1)(s32)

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
  println("TODAS LAS PRUEBAS PASARON EXITOSAMENTE.")
}
