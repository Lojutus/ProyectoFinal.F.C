package main.scala
import Oraculo.*

import scala.:+
import scala.annotation.tailrec

package object ReconstCadenas {
  def todasSubcadenas( n:Int , seq: Seq[Char]):  Seq[Seq[Char]]= {
    n match {
      case 0 => Seq(Seq.empty[Char])
      case _ =>
        for {
          x <- seq
          resto <- todasSubcadenas(n - 1, seq)
        } yield x +: resto
    }

  }


  def reconstruirCadenaIngenuo( n:Int , o:Oraculo):Seq[Char]={
    val all = todasSubcadenas(n , alfabeto)
    @tailrec
    def buscar(y :Seq[Seq[Char]]): Seq[Char] = {
      y match
      {
        case Seq() => Seq()
        case x +: xs => if (o(x)) x else buscar(xs)
      }
    }
    buscar(all)
  }
  
  def reconstruirCadenaMejorado( n:Int , o:Oraculo):Seq[Char]={

    def construccion(n1:Int ,candidatos:Seq[Seq[Char]] ): Seq[Seq[Char]] = {
      n1 match {
        case k if k==n => for{
          x<-candidatos
          if o(x)
        } yield x
        case _ =>
          val sobrevivientes: Seq[Seq[Char]] = for{
            x<-candidatos
            if o(x)
          } yield x
          val sobrevivientes2: Seq[Seq[Char]] = for{
            w <- sobrevivientes
            d <- alfabeto
          } yield w :+ d 
          construccion(n1+1 , sobrevivientes2)
      }

    }
    
    construccion(0, Seq(Seq.empty[Char])).head

  }
  /*
  def reconstruirCadenaTurbo( n:Int , o:Oraculo):Seq[Char]={

  }

  def reconstruirCadenaTurboMejorada(n: Int, o: Oraculo): Seq[Char] = {

  }

  def reconstruirCadenaTurboAcelerada(n: Int, o: Oraculo): Seq[Char] = {

  }*/
}
