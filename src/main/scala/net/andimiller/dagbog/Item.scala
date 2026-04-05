package net.andimiller.dagbog

case class Item[A](identifier: String, body: A, metadata: Metadata, sourceIdentifier: Option[String] = None):
  def mapBody[B](f: A => B): Item[B] = copy(body = f(body))
