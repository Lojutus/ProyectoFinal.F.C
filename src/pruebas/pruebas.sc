// aqui colocalere pruebas puntutlaers, no deben de ir en el proyecto


import main.scala.ReconstCadenas.*
import main.scala.Oraculo.*
val o:Oraculo = crearOraculo(1)(Seq('a', 'c', 'c', 'a'));
todasSubcadenas(2, Seq('a', 'b' , 'c'))
reconstruirCadenaIngenuo(4, o)
reconstruirCadenaMejorado(4 , o)
reconstruirCadenaTurbo(4, o)
reconstruirCadenaTurboMejorada (4 ,o)