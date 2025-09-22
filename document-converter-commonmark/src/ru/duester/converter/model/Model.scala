package ru.duester.converter.model

import org.commonmark.node.Node
import scala.annotation.tailrec

extension (node: Node)
  def getChildren: List[Node] =
    @tailrec
    def getChildrenRec(node: Option[Node], acc: List[Node]): List[Node] =
      node match
        case None        => acc
        case Some(value) =>
          getChildrenRec(Option(value.getNext()), value :: acc)

    getChildrenRec(Option(node.getFirstChild()), Nil).reverse
