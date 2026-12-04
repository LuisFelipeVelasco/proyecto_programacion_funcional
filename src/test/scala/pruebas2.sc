import Oraculo._
import ReconstCadenas._
import ReconstCadenasPar._
import org.scalameter._

val costoOraculo = 1
val sec1=Seq('t', 't')
val sec2=Seq('t', 't', 't', 't')
val o1=crearOraculo(costoOraculo)(sec1)
val o2=crearOraculo(costoOraculo)(sec2)

//ReconstruirCadenaIngenuo Tests

val seq_4=withWarmer(Warmer.Default())measure(reconstruirCadenaIngenuo(sec1.length,o1))
val par_4_1=withWarmer(Warmer.Default())measure(reconstruirCadenaIngenuoPar(8)(sec1.length,o1))
val par_4_2=withWarmer(Warmer.Default())measure(reconstruirCadenaIngenuoPar(4)(sec1.length,o1))
val par_4_3=withWarmer(Warmer.Default())measure(reconstruirCadenaIngenuoPar(2)(sec1.length,o1))

val seq_4=withWarmer(Warmer.Default())measure(reconstruirCadenaIngenuo(sec2.length,o2))
val par_4_1=withWarmer(Warmer.Default())measure(reconstruirCadenaIngenuoPar(128)(sec2.length,o2))
val par_4_2=withWarmer(Warmer.Default())measure(reconstruirCadenaIngenuoPar(64)(sec2.length,o2))
val par_4_3=withWarmer(Warmer.Default())measure(reconstruirCadenaIngenuoPar(32)(sec2.length,o2))
val par_4_4=withWarmer(Warmer.Default())measure(reconstruirCadenaIngenuoPar(16)(sec2.length,o2))
val par_4_5=withWarmer(Warmer.Default())measure(reconstruirCadenaIngenuoPar(8)(sec2.length,o2))
val par_4_6=withWarmer(Warmer.Default())measure(reconstruirCadenaIngenuoPar(4)(sec2.length,o2))
val par_4_7=withWarmer(Warmer.Default())measure(reconstruirCadenaIngenuoPar(2)(sec2.length,o2))



////ReconstruirCadenaMejorado Tests
//

// ---------- Worst cases (no repeated bigrams/trigrams) ----------

// n = 8: 7 distinct bigrams
val peor8 = "aaccggtt".toSeq

// n = 16: de Bruijn B(4,2), 15 distinct bigrams
val peor16 = "aacagatccgctggtt".toSeq

// n = 32: window of de Bruijn B(4,3), all 16 bigrams and 30 distinct trigrams
val peor32 = "gtctgcttgggtgtttaaacaagaataccacg".toSeq

val o8  = crearOraculo(costoOraculo)(peor8)
val o16 = crearOraculo(costoOraculo)(peor16)
val o32 = crearOraculo(costoOraculo)(peor32)

val umbrales = Seq(32, 16, 8, 4, 2)

// ---------- Measurement helper ----------

def medir(nombre: String, sec: Seq[Char], o: Oraculo): Unit = {
  val n = sec.length

  // Sanity check: both versions must reconstruct the string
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

// ---------- Run ----------

medir("n=8 ", peor8,  o8)
medir("n=16", peor16, o16)
medir("n=32", peor32, o32)
