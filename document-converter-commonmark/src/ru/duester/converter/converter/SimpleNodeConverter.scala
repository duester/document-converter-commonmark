package ru.duester.converter.converter

import org.commonmark.node.Node
import ru.duester.converter.model.IntermediateNode

import scala.collection.mutable.ListBuffer
import scala.reflect.ClassTag

trait SimpleNodeConverter[T <: Node]:
  def convert(node: T): Option[IntermediateNode]

object SimpleNodeConverter:
  private val converters: ListBuffer[Node => Option[IntermediateNode]] =
    ListBuffer.empty

  def registerConverter[T <: Node: ClassTag](using
      converter: SimpleNodeConverter[T]
  ): Unit =
    converters += (node =>
      node match
        case n: T => converter.convert(n)
        case _    => None
    )

  def convert(node: Node): Option[IntermediateNode] =
    converters.flatMap(_(node)).headOption
