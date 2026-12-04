import Oraculo._
import ReconstCadenas._
import ReconstCadenasPar._
import org.scalameter._

val costoOraculo = 1
val sec1=Seq('a', 'c')
val sec2=Seq('a', 'c', 'g', 'g')
val o1=crearOraculo(costoOraculo)(sec1)
val o2=crearOraculo(costoOraculo)(sec2)
val seq_4=withWarmer(Warmer.Default())measure(reconstruirCadenaIngenuo(sec1.length,o1))
val par_4_1=withWarmer(Warmer.Default())measure(reconstruirCadenaIngenuoPar(8)(sec1.length,o1))
val par_4_2=withWarmer(Warmer.Default())measure(reconstruirCadenaIngenuoPar(4)(sec1.length,o1))
val par_4_3=withWarmer(Warmer.Default())measure(reconstruirCadenaIngenuoPar(2)(sec1.length,o1))


val seq_8=withWarmer(Warmer.Default())measure(reconstruirCadenaIngenuo(sec2.length,o2))
val par_8_1=withWarmer(Warmer.Default())measure(reconstruirCadenaIngenuoPar(128)(sec2.length,o2))
val par_8_2=withWarmer(Warmer.Default())measure(reconstruirCadenaIngenuoPar(64)(sec2.length,o2))
val par_8_3=withWarmer(Warmer.Default())measure(reconstruirCadenaIngenuoPar(32)(sec2.length,o2))
