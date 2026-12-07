package main.scala

import main.scala.Oraculo.*

import scala.:+
import scala.annotation.tailrec
import main.scala.common.*
import scala.collection.parallel.CollectionConverters.*
package object ReconstCadenasPar {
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
  def filtrar(sc: Seq[Seq[Char]], k: Int): Seq[Seq[Char]] ={
    k match{
      case k1 if k1 ==1 =>
        val sobrevivientes: Seq[Seq[Char]] = for {
          x1 <- sc
          x2 <- sc
        } yield x1 ++ x2
        sobrevivientes
      case _ =>
        val sobrevivientes: Seq[Seq[Char]] = for {
          x1 <- sc
          x2 <- sc
          if sc.contains(x1.takeRight(k / 2) ++ x2.take(k / 2))
        } yield x1 ++ x2
        sobrevivientes

    }



  }

  def reconstruirCadenaIngenuoPar(umbral:Int)( n:Int , o:Oraculo):Seq[Char]={
    val all = todasSubcadenas(n , alfabeto)
    
    def buscar(y :Seq[Seq[Char]], umbral1:Int): Seq[Char] = {
      if (y.length <= umbral)
        val resultado = y.par.find( o)
        resultado match {
          case Some(resultado) => resultado      // encontró algo: devuélvelo
          case None    => Seq()  // no encontró nada
        }
      else {
        val (a, b) = y.splitAt(y.length / 2)
        val (sa, sb) = common.parallel(buscar(a, umbral), buscar(b, umbral))
        if sa.nonEmpty then sa
        else{
          sb
        }
      }
      
    }
    
    buscar(all, umbral)
  }

  def reconstruirCadenaMejoradoPar(umbral:Int)( n:Int , o:Oraculo):Seq[Char]={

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

  def reconstruirCadenaTurboPar(umbral:Int)( n:Int , o:Oraculo):Seq[Char]={

    def construccion(n1:Int ,candidatos:Seq[Seq[Char]] ): Seq[Seq[Char]] = {
      n1 match {
        case k if k==n => for{
          x<-candidatos
          if o(x)
        } yield x //cuando la longitud sea la esperada, aqui solo debe de haber una subcadena que haya pasado el filtro
        case _ =>
          val sobrevivientes: Seq[Seq[Char]] = for{
            x<-candidatos
            if o(x)
          } yield x
          val sobrevivientes2: Seq[Seq[Char]] = for{
            w <- sobrevivientes
            d <- sobrevivientes
          } yield w ++ d
          construccion(n1+n1 , sobrevivientes2)
      }

    }

    construccion(1,alfabeto.map(c => Seq(c))).head
  }

  def reconstruirCadenaTurboMejoradaPar(umbral:Int)(n: Int, o: Oraculo): Seq[Char] = {
        def construccion(n1: Int, candidatos: Seq[Seq[Char]]): Seq[Seq[Char]] = {
          n1 match {
            case k if k == n => for {
              x <- candidatos
              if o(x)
            } yield x //cuando la longitud sea la esperada, aqui solo debe de haber una subcadena que haya pasado el filtro
            case _ =>
              val sobrevivientes: Seq[Seq[Char]] = for {
                x <- candidatos
                if o(x)
              } yield x
              val sobrevivientes2: Seq[Seq[Char]] = filtrar(sobrevivientes , n1)
              construccion(n1 + n1, sobrevivientes2)
          }

        }

        construccion(1, alfabeto.map(c => Seq(c))).head

  }
/*
  def reconstruirCadenaTurboAcelerada(n: Int, o: Oraculo): Seq[Char] = {

  }*/
}
