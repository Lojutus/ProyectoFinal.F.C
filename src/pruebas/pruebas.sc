

import main.scala.ReconstCadenas.*
import main.scala.ReconstCadenasPar.*
import main.scala.Oraculo.*
import org.scalameter._

val rnd = new scala.util.Random(67) // semilla six - seven

def cadenaAleatoria(n1: Int): Seq[Char] = Seq.fill(n1)(alfabeto(rnd.nextInt(alfabeto.length)))
def crearMegaOraculo(n:Int, s:Seq[Char]): Oraculo = {
 
  val ultimaSeq: Seq[Char] =  s
  crearOraculo(1)(ultimaSeq)
}

val longitud: Int = 4
val string: Seq[Char] = cadenaAleatoria(longitud)
val o:Oraculo = crearMegaOraculo(longitud, string)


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


medir(reconstruirCadenaIngenuo(longitud, o))
medir(reconstruirCadenaMejorado(longitud ,o))
medir(reconstruirCadenaTurbo(longitud, o))
medir(reconstruirCadenaTurboMejorada (longitud ,o))

// paralelas
medir(reconstruirCadenaIngenuoPar(20)(longitud, o))

/*
todasSubcadenas(2, Seq('a', 'b' , 'c'))
reconstruirCadenaIngenuo(4, o)
reconstruirCadenaMejorado(4 , o)
reconstruirCadenaTurbo(4, o)
reconstruirCadenaTurboMejorada (4 ,o) */