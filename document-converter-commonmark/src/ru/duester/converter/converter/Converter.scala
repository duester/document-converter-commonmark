package ru.duester.converter.converter

import org.commonmark.node.Document
import org.commonmark.node.Heading
import org.commonmark.node.Node
import ru.duester.converter.converter.FromIntermediateNodeConverter
import ru.duester.converter.converter.ToIntermediateConverter
import ru.duester.converter.error.ConversionError
import ru.duester.converter.model.*
import zio.IO

object Converter:
  import SimpleNodeConverter.given

  given toIntermediateConverter: ToIntermediateConverter[Document]:
    def toIntermediateDocument(document: Document): IntermediateDocument =
      def toIntermediateRec(
          unprocessedNodes: List[Node],
          currentSectionNode: IntermediateNode
      ): (List[Node], IntermediateNode) =
        unprocessedNodes match
          case Nil =>
            (Nil, currentSectionNode)
          case (heading: Heading) :: _
              if heading.getLevel() <= currentSectionNode
                .attributes("level")
                .toInt => // new section after another
            (unprocessedNodes, currentSectionNode)
          case (heading: Heading) :: tail
              if heading.getLevel() > currentSectionNode
                .attributes("level")
                .toInt => // subsection
            val (newUnprocessedNodes, newIntermediateNode) =
              toIntermediateRec(tail, SimpleNodeConverter.convert(heading).get)
            val newParentSection = currentSectionNode.copy(children =
              currentSectionNode.children :+ newIntermediateNode
            )
            toIntermediateRec(
              newUnprocessedNodes,
              newParentSection
            )
          case node :: tail =>
            val newParentSection =
              SimpleNodeConverter
                .convert(node)
                .fold(currentSectionNode)(newNode =>
                  currentSectionNode
                    .copy(children = currentSectionNode.children :+ newNode)
                )
            toIntermediateRec(
              tail,
              newParentSection
            )

      val (_, intermediateNode) =
        toIntermediateRec(
          document.getChildren,
          IntermediateNode("section", Nil, Map("level" -> "0"))
        )
      IntermediateDocument(intermediateNode.children)

  given fromIntermediateNodeConverter
      : FromIntermediateNodeConverter[Document, Node]:
    def fromIntermediateNodes(
        node: IntermediateNode,
        childrenNodes: List[Node]
    ): IO[ConversionError, List[Node]] =
      ???

    def getDocument(
        nodes: List[Node],
        metadata: Map[String, String]
    ): IO[ConversionError, Document] =
      ???
