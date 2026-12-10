import main.scala.ReconstCadenas._
import main.scala.ReconstCadenasPar._
import main.scala.Oraculo._
import scala.util.Random
import org.scalameter._

val rnd = new scala.util.Random(67) // semilla six - seven
val rnd1 = new scala.util.Random(69)
val rnd2 = new scala.util.Random(666)
def cadenaAleatoria(n1: Int , semilla:Random): Seq[Char] = Seq.fill(n1)(alfabeto(semilla.nextInt(alfabeto.length)))
def crearMegaOraculo(n:Int, s:Seq[Char]): Oraculo = {
 
  val ultimaSeq: Seq[Char] =  s
  crearOraculo(1)(ultimaSeq)
}

val longitud: Int = 4

val string: Seq[Char] = cadenaAleatoria(longitud, rnd)
val o:Oraculo = crearMegaOraculo(longitud, string)

val string1: Seq[Char] = cadenaAleatoria(longitud, rnd1)
val o1:Oraculo = crearMegaOraculo(longitud, string)

val string2: Seq[Char] = cadenaAleatoria(longitud, rnd2)
val o2:Oraculo = crearMegaOraculo(longitud, string)

def medir(bloque: => Any): Double = {
  val tiempo =
    config(
      KeyValue(Key.exec.minWarmupRuns -> 3),  // calentamiento min
      KeyValue(Key.exec.maxWarmupRuns -> 6),  // calentamiento max
      KeyValue(Key.exec.benchRuns -> 5), // cuantas veces se va a correr
      KeyValue(Key.verbose -> false) // quita los mensajes de debug
    )
  .withWarmer(new Warmer.Default).measure {
    bloque
  }
  tiempo.value
}
def comparacion(uno:Double , dos:Double): String = {
    "la diferencia fue de: "+ (uno - dos)
}

//Mediciones Secuenciales
medir(reconstruirCadenaIngenuo(longitud, o))
medir(reconstruirCadenaMejorado(longitud ,o))
medir(reconstruirCadenaTurbo(longitud, o))
medir(reconstruirCadenaTurboMejorada(longitud ,o))
medir(reconstruirCadenaTurboAcelerada(longitud, o))

// Mediciones Paralelas
medir(reconstruirCadenaIngenuoPar(20)(longitud, o ))
medir(reconstruirCadenaMejoradoPar(20)(longitud, o))
medir(reconstruirCadenaTurboPar(20)(longitud, o))
medir(reconstruirCadenaTurboMejoradaPar(20)(longitud, o))
medir(reconstruirCadenaTurboAceleradaPar(20)(longitud, o))

//Comparaciones

//INGENUO:
comparacion(medir(reconstruirCadenaIngenuo(longitud, o)), medir(reconstruirCadenaIngenuoPar(20)(longitud, o )))
comparacion(medir(reconstruirCadenaIngenuo(longitud, o1)), medir(reconstruirCadenaIngenuoPar(20)(longitud, o1 )))
comparacion(medir(reconstruirCadenaIngenuo(longitud, o2)), medir(reconstruirCadenaIngenuoPar(20)(longitud, o2 )))

//MEJORADO:
comparacion(medir(reconstruirCadenaMejorado(longitud, o)), medir(reconstruirCadenaMejoradoPar(20)(longitud, o)))
comparacion(medir(reconstruirCadenaMejorado(longitud, o1)), medir(reconstruirCadenaMejoradoPar(20)(longitud, o1)))
comparacion(medir(reconstruirCadenaMejorado(longitud, o2)), medir(reconstruirCadenaMejoradoPar(20)(longitud, o2)))

//TURBO:
comparacion(medir(reconstruirCadenaTurbo(longitud, o)), medir(reconstruirCadenaTurboPar(20)(longitud, o)))
comparacion(medir(reconstruirCadenaTurbo(longitud, o1)), medir(reconstruirCadenaTurboPar(20)(longitud, o1)))
comparacion(medir(reconstruirCadenaTurbo(longitud, o2)), medir(reconstruirCadenaTurboPar(20)(longitud, o2)))

//TURBO MEJORADO:
comparacion(medir(reconstruirCadenaTurboMejorada(longitud, o)), medir(reconstruirCadenaTurboMejoradaPar(20)(longitud, o)))
comparacion(medir(reconstruirCadenaTurboMejorada(longitud, o1)), medir(reconstruirCadenaTurboMejoradaPar(20)(longitud, o1)))
comparacion(medir(reconstruirCadenaTurboMejorada(longitud, o2)), medir(reconstruirCadenaTurboMejoradaPar(20)(longitud, o2)))

//TURBO ACELERADO:
comparacion(medir(reconstruirCadenaTurboAcelerada(longitud, o)), medir(reconstruirCadenaTurboAceleradaPar(20)(longitud, o)))
comparacion(medir(reconstruirCadenaTurboAcelerada(longitud, o1)), medir(reconstruirCadenaTurboAceleradaPar(20)(longitud, o1)))
comparacion(medir(reconstruirCadenaTurboAcelerada(longitud, o2)), medir(reconstruirCadenaTurboAceleradaPar(20)(longitud, o2)))


