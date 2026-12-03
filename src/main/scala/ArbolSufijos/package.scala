import scala.annotation.tailrec

package object ArbolSufijos {
  abstract class Trie
  case class Nodo(car: Char, marcada: Boolean,
                  hijos: List[Trie]) extends Trie
  case class Hoja(car: Char, marcada: Boolean) extends Trie

  def raiz(t: Trie): Char = {
    t match {
      case Nodo(c, _, _) => c
      case Hoja(c, _) => c
    }
  }

  def cabezas(t: Trie): Seq[Char] = {
    t match {
      case Nodo(_, _, lt) => lt.map(t => raiz(t))
      case Hoja(c, _) => Seq[Char](c)
    }
  }

  private def esMarcada(t: Trie): Boolean = t match {
    case Nodo(_, m, _) => m
    case Hoja(_, m) => m
  }

  private def hijosDe(t: Trie): List[Trie] = t match {
    case Nodo(_, _, hs) => hs
    case Hoja(_, _) => Nil
  }

  private def marcar(t: Trie): Trie = t match {
    case Nodo(c, _, hs) => Nodo(c, true, hs)
    case Hoja(c, _) => Hoja(c, true)
  }

  private def conHijos(t: Trie, hijos: List[Trie]): Trie = t match {
    case Nodo(c, m, _) => Nodo(c, m, hijos)
    case Hoja(c, m) => Nodo(c, m, hijos)
  }

  private def ramaNueva(c: Char, resto: Seq[Char]): Trie = {
    val cs = c +: resto
    cs.init.foldRight[Trie](Hoja(cs.last, true))((ch, acc) => Nodo(ch, false, List(acc)))
  }


  def pertenece(s: Seq[Char], t: Trie): Boolean = {
    @tailrec
    def aux(s: Seq[Char], t: Trie): Boolean = s match {
      case Seq() => esMarcada(t)
      case c +: resto => hijosDe(t).find(h => raiz(h) == c) match {
        case Some(h) => aux(resto, h)
        case None => false
      }
    }
    aux(s, t)
  }

  def adicionar(s: Seq[Char], t: Trie): Trie = {
    s match {
      case Seq() => marcar(t)
      case c +: resto =>
        val hijos = hijosDe(t)
        val (antes, desde) = hijos.span(h => raiz(h) != c)
        desde match {
          case h :: despues => conHijos(t, antes ::: (adicionar(resto, h) :: despues))
          case Nil => conHijos(t, hijos :+ ramaNueva(c, resto))
        }
    }
  }

  def arbolDeSufijos(ss: Seq[Seq[Char]]): Trie = {
    ss.iterator
      .flatMap(s => s.tails)
      .filter(suf => suf.nonEmpty)
      .foldLeft[Trie](Nodo('_', false, Nil))((t, suf) => adicionar(suf, t))
  }
}
