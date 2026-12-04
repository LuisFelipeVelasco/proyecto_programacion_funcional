import Oraculo._
import ReconstCadenas._
import ReconstCadenasPar._
import org.scalameter._
import secuencias._

//costo oraculo
val costoOraculo = 1

//Pruebas Lucho
val o1=crearOraculo(costoOraculo)(sec1)
val o2=crearOraculo(costoOraculo)(sec2)

//ReconstruirCadenaIngenuo Tests

val seq_4=withWarmer(Warmer.Default())measure(reconstruirCadenaIngenuo(sec1.length,o1))
val par_4_1=withWarmer(Warmer.Default())measure(reconstruirCadenaIngenuoPar(8)(sec1.length,o1))
val par_4_2=withWarmer(Warmer.Default())measure(reconstruirCadenaIngenuoPar(4)(sec1.length,o1))
val par_4_3=withWarmer(Warmer.Default())measure(reconstruirCadenaIngenuoPar(2)(sec1.length,o1))


val seq_8=withWarmer(Warmer.Default())measure(reconstruirCadenaIngenuo(sec2.length,o2))
val par_8_1=withWarmer(Warmer.Default())measure(reconstruirCadenaIngenuoPar(128)(sec2.length,o2))
val par_8_2=withWarmer(Warmer.Default())measure(reconstruirCadenaIngenuoPar(64)(sec2.length,o2))
val par_8_3=withWarmer(Warmer.Default())measure(reconstruirCadenaIngenuoPar(32)(sec2.length,o2))

//Pruebas SE para recontruirCadenaTurboAceleradaPar

val oSE_1=crearOraculo(costoOraculo)(sec4)
val seqSE=withWarmer(Warmer.Default())measure(reconstruirCadenaTurboAcelerada(sec4.length,oSE_1))
val parSE_16_1=withWarmer(Warmer.Default())measure(reconstruirCadenaTurboAceleradaPar(16)(sec4.length,oSE_1))
val parSE_16_2=withWarmer(Warmer.Default())measure(reconstruirCadenaTurboAceleradaPar(8)(sec4.length,oSE_1))
val parSE_16_3=withWarmer(Warmer.Default())measure(reconstruirCadenaTurboAceleradaPar(4)(sec4.length,oSE_1))

val oSE_2=crearOraculo(costoOraculo)(sec6)
val seqSE=withWarmer(Warmer.Default())measure(reconstruirCadenaTurboAcelerada(sec6.length,oSE_2))
// val parSE_64_1=withWarmer(Warmer.Default())measure(reconstruirCadenaTurboAceleradaPar(64)(sec6.length,oSE_2))
// val parSE_64_2=withWarmer(Warmer.Default())measure(reconstruirCadenaTurboAceleradaPar(32)(sec6.length,oSE_2))
val parSE_64_3=withWarmer(Warmer.Default())measure(reconstruirCadenaTurboAceleradaPar(16)(sec6.length,oSE_2))
val parSE_64_4=withWarmer(Warmer.Default())measure(reconstruirCadenaTurboAceleradaPar(8)(sec6.length,oSE_2))
val parSE_64_5=withWarmer(Warmer.Default())measure(reconstruirCadenaTurboAceleradaPar(4)(sec6.length,oSE_2))

val oSE_3=crearOraculo(costoOraculo)(sec8)
val seqSE=withWarmer(Warmer.Default())measure(reconstruirCadenaTurboAcelerada(sec8.length,oSE_3))
// val parSE_256_1=withWarmer(Warmer.Default())measure(reconstruirCadenaTurboAceleradaPar(256)(sec8.length,oSE_3))
// val parSE_256_2=withWarmer(Warmer.Default())measure(reconstruirCadenaTurboAceleradaPar(128)(sec8.length,oSE_3))
// val parSE_256_3=withWarmer(Warmer.Default())measure(reconstruirCadenaTurboAceleradaPar(64)(sec8.length,oSE_3))
// val parSE_256_4=withWarmer(Warmer.Default())measure(reconstruirCadenaTurboAceleradaPar(32)(sec8.length,oSE_3))
val parSE_256_5=withWarmer(Warmer.Default())measure(reconstruirCadenaTurboAceleradaPar(16)(sec8.length,oSE_3))
val parSE_256_6=withWarmer(Warmer.Default())measure(reconstruirCadenaTurboAceleradaPar(8)(sec8.length,oSE_3))
val parSE_256_7=withWarmer(Warmer.Default())measure(reconstruirCadenaTurboAceleradaPar(4)(sec8.length,oSE_3))

val oSE_4=crearOraculo(costoOraculo)(sec10)
val seqSE=withWarmer(Warmer.Default())measure(reconstruirCadenaTurboAcelerada(sec10.length,oSE_4))
// val parSE_1024_1=withWarmer(Warmer.Default())measure(reconstruirCadenaTurboAceleradaPar(1024)(sec10.length,oSE_4))
// val parSE_1024_2=withWarmer(Warmer.Default())measure(reconstruirCadenaTurboAceleradaPar(512)(sec10.length,oSE_4))
// val parSE_1024_3=withWarmer(Warmer.Default())measure(reconstruirCadenaTurboAceleradaPar(256)(sec10.length,oSE_4))
// val parSE_1024_4=withWarmer(Warmer.Default())measure(reconstruirCadenaTurboAceleradaPar(128)(sec10.length,oSE_4))
// val parSE_1024_5=withWarmer(Warmer.Default())measure(reconstruirCadenaTurboAceleradaPar(64)(sec10.length,oSE_4))
// val parSE_1024_6=withWarmer(Warmer.Default())measure(reconstruirCadenaTurboAceleradaPar(32)(sec10.length,oSE_4))
val parSE_1024_7=withWarmer(Warmer.Default())measure(reconstruirCadenaTurboAceleradaPar(16)(sec10.length,oSE_4))
val parSE_1024_8=withWarmer(Warmer.Default())measure(reconstruirCadenaTurboAceleradaPar(8)(sec10.length,oSE_4))
val parSE_1024_9=withWarmer(Warmer.Default())measure(reconstruirCadenaTurboAceleradaPar(4)(sec10.length,oSE_4))

