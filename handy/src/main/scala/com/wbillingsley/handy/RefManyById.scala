package com.wbillingsley.handy

import Ref._

/**
 * Refers to many items by their ID.
 */
case class RefManyById[K, T](ids: K)(using lu:EagerLookUpMany[K, T]) extends RefMany[T] {

  final lazy val lookedUp = lu(ids)

  export lookedUp.flatMapOne
  export lookedUp.flatMapOpt
  export lookedUp.flatMapMany
  export lookedUp.recoverManyWith
  export lookedUp.withFilter
  export lookedUp.map
  export lookedUp.whenReady
  export lookedUp.iterator

  override def first:RefOpt[T] = lookedUp.first
  override def foldLeft[B](initial: => B)(each: (B, T) => B):Ref[B] = lookedUp.foldLeft(initial)(each)
  override def foreach[U](func: T => U):Unit = lookedUp.foreach(func)
  override def toSeq:Ref[Seq[T]] = lookedUp.toSeq
  override def take(n:Int):RefMany[T] = lookedUp.take(n)
  override def drop(n:Int):RefMany[T] = lookedUp.drop(n)

}

object RefManyById {

  /**
   * An empty RefMany that always resolves to nothing.
   *
   * Note that it takes two type parameters as RefManyById is invariant in K (so we can't just
   * return a RefManyById[T, Any]
   */
  def empty[K, T] = RefManyById(Seq.empty[T])(using (_) => RefEmpty)
  
}
