// aqui colocalere pruebas puntutlaers, no debn de ir en el proyecto


import main.scala.ReconstCadenas.*
import main.scala.Oraculo.*
val o:Oraculo = crearOraculo(1)(Seq('a', 'c', 'c', 'a'));
todasSubcadenas(2, Seq('a', 'b' , 'c'))
reconstruirCadenaIngenuo(4, o)
reconstruirCadenaMejorado(4 , o)