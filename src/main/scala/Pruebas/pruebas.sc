import main.scala.ReconstCadenas._
import main.scala.ReconstCadenasPar._
import main.scala.Oraculo._
import scala.util.Random
import org.scalameter._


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
val o1:Oraculo = crearMegaOraculo(longitud, string1)

val string2: Seq[Char] = cadenaAleatoria(longitud, rnd2)
val o2:Oraculo = crearMegaOraculo(longitud, string2)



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

//preliminares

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
import scala.util.Try
def cadenaConSemilla(n: Int, semilla: Int): Seq[Char] = {
  val rnd = new scala.util.Random(semilla)
  Seq.fill(n)(alfabeto(rnd.nextInt(alfabeto.length)))
}

// (nombre, longitudes a probar, versión secuencial, versión paralela)
val funciones = Seq(
  ("Ingenuo", Seq(4),
    (n: Int, o: Oraculo) => reconstruirCadenaIngenuo(n, o),
    (u: Int, n: Int, o: Oraculo) => reconstruirCadenaIngenuoPar(u)(n, o)),
  ("Mejorado", Seq(4, 8),
    (n: Int, o: Oraculo) => reconstruirCadenaMejorado(n, o),
    (u: Int, n: Int, o: Oraculo) => reconstruirCadenaMejoradoPar(u)(n, o)),
  ("Turbo", Seq(4, 8),
    (n: Int, o: Oraculo) => reconstruirCadenaTurbo(n, o),
    (u: Int, n: Int, o: Oraculo) => reconstruirCadenaTurboPar(u)(n, o)),
  ("TurboMejorada", Seq(4, 8),
    (n: Int, o: Oraculo) => reconstruirCadenaTurboMejorada(n, o),
    (u: Int, n: Int, o: Oraculo) => reconstruirCadenaTurboMejoradaPar(u)(n, o)),
  ("TurboAcelerada", Seq(4, 8),
    (n: Int, o: Oraculo) => reconstruirCadenaTurboAcelerada(n, o),
    (u: Int, n: Int, o: Oraculo) => reconstruirCadenaTurboAceleradaPar(u)(n, o))
)

val filas = for {
  (nombre, ns, fSeq, fPar) <- funciones
  n       <- ns
  semilla <- Seq(1, 2, 3)
  sec      = cadenaConSemilla(n, semilla)
  o        = crearOraculo(1)(sec)
  tSeq     = medir(fSeq(n, o))
  umbral  <- Seq(1, 20, 1000)
  ok       = Try(fPar(umbral, n, o) == sec).getOrElse(false)
  tPar     = if (ok) medir(fPar(umbral, n, o)) else Double.NaN
  acel     = tSeq / tPar
} yield (nombre, n, semilla, umbral, tSeq, tPar, acel, ok)

println(f"${"funcion"}%-15s ${"n"}%3s ${"sem"}%4s ${"umbral"}%7s ${"t_seq"}%9s ${"t_par"}%9s ${"acel"}%7s  ok")
filas.foreach { case (nombre, n, semilla, umbral, tSeq, tPar, acel, ok) =>
  println(f"$nombre%-15s $n%3d $semilla%4d $umbral%7d $tSeq%9.1f $tPar%9.1f $acel%7.2f  $ok")
}