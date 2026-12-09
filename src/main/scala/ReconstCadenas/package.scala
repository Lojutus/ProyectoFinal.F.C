package main.scala
import Oraculo._
import ArbolSufijos._

import scala.annotation.tailrec

package object ReconstCadenas {
  // FUNCIONES AUXILIARES

  /* NOMBRE: todasSubcadenas
    Se encarga de generar todas las subcadenas de una longitud N que se pueden generar con un determinado alfabeto.
    recursión: Sí (resto <- todasSubcadenas(n - 1, seq))
    pattern matching: Sí (n match)
    mecanismos de encapsulación: No
    funciones de orden superior: No
    iteradores: No
    colecciones: Sí (Seq(Seq.empty[Char]))
    expresiones For: Sí
   */
  def todasSubcadenas( n:Int , seq: Seq[Char]):  Seq[Seq[Char]]= {
    n match {
      case 0 => Seq(Seq.empty[Char]) // caso base: si el tamaño es 0, no hay combinaciones posibles
      case _ =>
        for {
          x <- seq
          resto <- todasSubcadenas(n - 1, seq)
        } yield x +: resto // se usa un for para hacer las combinaciones
    }

  }
  
  /* NOMBRE: filtrar
    En base a unas subcadenas suministradas, se encarga de combinarlas. Después de la combinación, verifica que la combinación
    contenga únicamente subcadenas que fueron suministradas antes sobre la ventana central.
    recursión: No
    pattern matching: Sí (k match)
    mecanismos de encapsulación: No
    funciones de orden superior: No
    iteradores: No
    colecciones: Sí (Seq[Seq[Char]])
    expresiones For: Sí
   */
  def filtrar(sc: Seq[Seq[Char]], k: Int): Seq[Seq[Char]] ={
    k match{ // k es el tamaño de las cadenas actuales
      case k1 if k1 ==1 =>
        val sobrevivientes: Seq[Seq[Char]] = for {
          x1 <- sc
          x2 <- sc
        } yield x1 ++ x2 // juntamos cada elemento entre sí
        sobrevivientes //   Con k = 1 no hay ventana central que revisar 
        case _ =>
        val sobrevivientes: Seq[Seq[Char]] = for {
          x1 <- sc
          x2 <- sc
          if sc.contains(x1.takeRight(k / 2) ++ x2.take(k / 2)) // un guard que descarta la combinación si su ventana central no está en sc
        } yield x1 ++ x2 // los que pasan el guard se devuelven
        sobrevivientes

    }

  /* NOMBRE: reconstruirCadenaIngenuo
  Esta función arma todas las posibles combinaciones que pueden construirse de tamaño n y le pregunta una a una al oráculo si
  son la cadena buscada. Se detiene si la encuentra.
    recursión: Sí (buscar)
    pattern matching: Sí (y match)
    mecanismos de encapsulación: Sí (tiene una función interna buscar)
    funciones de orden superior: Si ( el oraculo )
    iteradores: No
    colecciones: Sí (Seq[Seq[Char]])
    expresiones For: No
   */

  }

  def reconstruirCadenaIngenuo( n:Int , o:Oraculo):Seq[Char]={
    val all = todasSubcadenas(n , alfabeto) // aquí estarían todas las posibilidades
    @tailrec
    def buscar(y :Seq[Seq[Char]]): Seq[Char] = {
      y match
      {
        case Seq() => Seq()
        case x +: xs => if (o(x)) x else buscar(xs)
      }
    } // le pregunta al oráculo uno por uno, quitando la cabeza en cada llamada recurisva
    buscar(all)
  }
  /* NOMBRE: reconstruirCadenaMejorado
    Esta función tiene una implementación incremental: busca primero las subcadenas más pequeñas y con ellas construye subcadenas más grandes hasta llegar
    al tamaño buscado (y, por ende, a la cadena buscada).
    recursión: Sí
    pattern matching: Sí (n1 match)
    mecanismos de encapsulación: Sí (construcción)
    funciones de orden superior: Si ( el oraculo )
    iteradores: No
    colecciones: Sí (Seq[Seq[Char]])
    expresiones For: Sí
   */
  def reconstruirCadenaMejorado( n:Int , o:Oraculo):Seq[Char]={

    def construccion(n1:Int ,candidatos:Seq[Seq[Char]] ): Seq[Seq[Char]] = {
      n1 match {
        case k if k==n => for{
          x<-candidatos
          if o(x) // guard para que solo quede uno
        } yield x // caso base: si el tamaño es el esperado, el que pase el guard es el elegido
        case _ =>
          val sobrevivientes: Seq[Seq[Char]] = for{
            x<-candidatos
            if o(x) // filtra los candidatos
          } yield x
          val sobrevivientes2: Seq[Seq[Char]] = for{
            w <- sobrevivientes
            d <- alfabeto // le agrega a cada uno de los candidatos cada una de las letras del alfabeto (esto aumenta la longitud)
          } yield w :+ d
          construccion(n1+1 , sobrevivientes2) // como se aumentó en uno el tamaño, se vuelve a llamar con nuevos candidatos
      }

    }

    construccion(0, Seq(Seq.empty[Char])).head

  }
/* NOMBRE: reconstruirCadenaTurbo
  Aquí se sigue la idea implementando una mejora principal. Antes, las cadenas se mezclaban con los elementos del alfabeto, lo que generaba que se perdieran
  cálculos; ahora solamente se mezclan con mas sobrevivientes que sabemos que sí son parte de la cadena final, por ende n debe de ser potencia de dos.
    recursión: Sí
    pattern matching: Sí (n1 match)
    mecanismos de encapsulación: Sí (construcción)
    funciones de orden superior: Si ( el oraculo ; alfabeto.map )
    iteradores: No
    colecciones: Sí (Seq[Seq[Char]])
    expresiones For: Sí
   */
  def reconstruirCadenaTurbo( n:Int , o:Oraculo):Seq[Char]={

    def construccion(n1:Int ,candidatos:Seq[Seq[Char]] ): Seq[Seq[Char]] = {
      n1 match {
        case k if k==n => for{
          x<-candidatos
          if o(x)
        } yield x // cuando la longitud sea la esperada, aquí solo debe haber una subcadena que haya pasado el filtro
        case _ =>
          val sobrevivientes: Seq[Seq[Char]] = for{
            x<-candidatos
            if o(x)
          } yield x // aquí solo quedan los que el oráculo confirme que sí son subcadenas
          val sobrevivientes2: Seq[Seq[Char]] = for{
            w <- sobrevivientes
            d <- sobrevivientes
          } yield w ++ d // se mezclan los sobrevivientes con los sobrevivientes (sobrevivientes concatenados con sobrevivientes hacen que la longitud sea siempre potencia de dos)
          construccion(n1+n1 , sobrevivientes2)
      }

    }

    construccion(1,alfabeto.map(c => Seq(c))).head
  }
  /* NOMBRE: reconstruirCadenaTurboMejorada
    Esta es casi igual que reconstruirCadenaTurbo, con la diferencia de que implementa la función filtrar para que la cantidad de candidatos disminuya
  sin la necesidad de preguntarle al oráculo. N necesita ser potencia de dos.
    recursión: Sí
    pattern matching: Sí (n1 match)
    mecanismos de encapsulación: Sí (construcción)
    funciones de orden superior: Si ( el oraculo ; alfabeto.map )
    iteradores: No
    colecciones: Sí (Seq[Seq[Char]])
    expresiones For: Sí
   */

  def reconstruirCadenaTurboMejorada(n: Int, o: Oraculo): Seq[Char] = {
        def construccion(n1: Int, candidatos: Seq[Seq[Char]]): Seq[Seq[Char]] = {
          n1 match {
            case k if k == n => for {
              x <- candidatos
              if o(x)
            } yield x // cuando la longitud sea la esperada, aquí solo debe haber una subcadena que haya pasado el filtro
            case _ =>
              val sobrevivientes: Seq[Seq[Char]] = for {
                x <- candidatos
                if o(x) // aquí solo quedan los que el oráculo deje pasar
              } yield x
              val sobrevivientes2: Seq[Seq[Char]] = filtrar(sobrevivientes , n1) // ahora los sobrevivientes serán combinados Y filtrados antes de volver a llamar a la función
              construccion(n1 + n1, sobrevivientes2)
          }

        }

        construccion(1, alfabeto.map(c => Seq(c))).head

  }
  /* NOMBRE: reconstruirCadenaTurboAcelerada
    Reconstruye una cadena de longitud n duplicando subcadenas ya validadas.
    Antes de consultar al oráculo por cada concatenación, usa un árbol de sufijos
    para descartar las que contienen ventanas de longitud k que no aparecen en
    las subcadenas conocidas. Para completar la reconstrucción, n debe ser una
    potencia de dos.
    recursión: Sí, construcción es recursiva de cola (anotada con @tailrec)
    pattern matching: No
    mecanismos de encapsulación: Sí, construcción es una función local
    funciones de orden superior: Sí (map, filter, forall y el oráculo)
    iteradores: No explícitamente en esta función
    colecciones: Sí (Seq[Seq[Char]] y el árbol de sufijos)
    expresiones For: Sí, para generar las concatenaciones candidatas
   */

  def reconstruirCadenaTurboAcelerada(n: Int, o: Oraculo): Seq[Char] = {
    // sc: subcadenas de longitud k que el oráculo ya validó
    @tailrec
    def construccion(k: Int, sc: Seq[Seq[Char]]): Seq[Char] = {
      if (k >= n) sc.headOption.getOrElse(Seq.empty[Char])
      else {
        val trie = arbolDeSufijos(sc)
        val candidatos: Seq[Seq[Char]] = for {
          s1 <- sc
          s2 <- sc
          w = s1 ++ s2
          if w.sliding(k).forall(v => pertenece(v, trie))
        } yield w
        // el oráculo solo se consulta para los que sobrevivieron al filtro del árbol
        construccion(2 * k, candidatos.filter(o))
      }
    }

    if (n <= 0) Seq.empty[Char]
    else construccion(1, alfabeto.map(c => Seq(c)).filter(o))
  }
}
