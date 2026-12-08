package main.scala
import Oraculo.*
import ArbolSufijos.*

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

  def reconstruirCadenaTurbo( n:Int , o:Oraculo):Seq[Char]={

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

  def reconstruirCadenaTurboMejorada(n: Int, o: Oraculo): Seq[Char] = {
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
        // el oráculo sólo se consulta para los que sobrevivieron al filtro del árbol
        construccion(2 * k, candidatos.filter(o))
      }
    }

    if (n <= 0) Seq.empty[Char]
    else construccion(1, alfabeto.map(c => Seq(c)).filter(o))
  }
}
