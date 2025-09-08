package ru.duester.converter.converter

import org.commonmark.node.BlockQuote
import org.commonmark.node.BulletList
import org.commonmark.node.Code
import org.commonmark.node.Document
import org.commonmark.node.Emphasis
import org.commonmark.node.FencedCodeBlock
import org.commonmark.node.HardLineBreak
import org.commonmark.node.Heading
import org.commonmark.node.HtmlBlock
import org.commonmark.node.HtmlInline
import org.commonmark.node.Image
import org.commonmark.node.IndentedCodeBlock
import org.commonmark.node.Link
import org.commonmark.node.ListItem
import org.commonmark.node.Node
import org.commonmark.node.OrderedList
import org.commonmark.node.Paragraph
import org.commonmark.node.StrongEmphasis
import org.commonmark.node.Text
import org.commonmark.node.ThematicBreak
import ru.duester.converter.converter.FromIntermediateNodeConverter
import ru.duester.converter.converter.ToIntermediateConverter
import ru.duester.converter.error.ConversionError
import ru.duester.converter.model.IntermediateDocument
import ru.duester.converter.model.IntermediateNode
import zio.IO
import zio.ZIO

import scala.annotation.tailrec

object Converter:
  given toIntermediateConverter: ToIntermediateConverter[Document]:
    def toIntermediateDocument(document: Document): IntermediateDocument =
      def getChildrenNodes(node: Node): List[Node] =
        @tailrec
        def getChildrenRec(node: Option[Node], acc: List[Node]): List[Node] =
          node match
            case None        => acc
            case Some(value) =>
              getChildrenRec(Option(value.getNext()), value :: acc)

        getChildrenRec(Option(node.getFirstChild()), Nil).reverse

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
              toIntermediateRec(tail, toIntermediateNode(heading).get)
            val newParentSection = currentSectionNode.copy(children =
              currentSectionNode.children :+ newIntermediateNode
            )
            toIntermediateRec(
              newUnprocessedNodes,
              newParentSection
            )
          case node :: tail =>
            val newParentSection =
              toIntermediateNode(node).fold(currentSectionNode)(newNode =>
                currentSectionNode.copy(children =
                  currentSectionNode.children :+ newNode
                )
              )
            toIntermediateRec(
              tail,
              newParentSection
            )

      def toIntermediateNode(node: Node): Option[IntermediateNode] =
        node match
          case h: Heading =>
            val level = Option(h.getLevel()).getOrElse(0)
            val titleOpt = getChildrenNodes(h) match
              case Nil   => None
              case nodes =>
                nodes.map(toIntermediateNode).flatten match
                  case Nil        => None
                  case titleNodes =>
                    Some(
                      IntermediateNode("heading.title", titleNodes, Map.empty)
                    )
            Some(
              IntermediateNode(
                "section",
                titleOpt.fold(Nil)(List(_)),
                Map("level" -> level.toString())
              )
            )
          case p: Paragraph =>
            val chunks = getChildrenNodes(p).map(toIntermediateNode)
            chunks match
              case chunk :: Nil => chunk
              case _            =>
                Some(IntermediateNode("block.text", chunks.flatten, Map.empty))
          case t: Text =>
            Some(IntermediateNode("text", Nil, Map("data" -> t.getLiteral())))
          case h: HtmlBlock =>
            Some(
              IntermediateNode(
                "code",
                Nil,
                Map("data" -> h.getLiteral(), "language" -> "html")
              )
            )
          case h: HtmlInline =>
            Some(
              IntermediateNode(
                "code",
                Nil,
                Map("data" -> h.getLiteral(), "language" -> "html")
              )
            )
          case c: Code =>
            Some(IntermediateNode("code", Nil, Map("data" -> c.getLiteral())))
          case f: FencedCodeBlock =>
            val attributes = Map("data" -> f.getLiteral())
            Some(
              IntermediateNode(
                "code",
                Nil,
                Option(f.getInfo()).fold(attributes) {
                  case language if language.nonEmpty =>
                    attributes + ("language" -> language)
                  case _ => attributes
                }
              )
            )
          case i: IndentedCodeBlock =>
            Some(IntermediateNode("code", Nil, Map("data" -> i.getLiteral())))
          case l: BulletList =>
            val items = getChildrenNodes(l).map(toIntermediateNode)
            Some(
              IntermediateNode(
                "list",
                items.flatten,
                Map("type" -> "unordered")
              )
            )
          case l: OrderedList =>
            val items = getChildrenNodes(l).map(toIntermediateNode)
            Some(
              IntermediateNode(
                "list",
                items.flatten,
                Map(
                  "type" -> "ordered",
                  "startNumber" -> l.getStartNumber().toString()
                )
              )
            )
          case l: ListItem =>
            val chunks = getChildrenNodes(l).map(toIntermediateNode)
            Some(IntermediateNode("block.list.item", chunks.flatten, Map.empty))
          case l: Link =>
            val textOpt = getChildrenNodes(l) match
              case Nil   => None
              case nodes =>
                nodes.map(toIntermediateNode).flatten match
                  case Nil       => None
                  case textNodes =>
                    Some(
                      IntermediateNode("link.text", textNodes, Map.empty)
                    )
            val attributes = Map(
              "destination" -> l.getDestination()
            )
            Some(
              IntermediateNode(
                "link",
                textOpt.fold(Nil)(List(_)),
                Option(l.getTitle()).fold(attributes)(title =>
                  attributes + ("title" -> title)
                )
              )
            )
          case i: Image =>
            val textOpt = getChildrenNodes(i) match
              case Nil   => None
              case nodes =>
                nodes.map(toIntermediateNode).flatten match
                  case Nil       => None
                  case textNodes =>
                    Some(
                      IntermediateNode("image.text", textNodes, Map.empty)
                    )
            val attributes = Map(
              "destination" -> i.getDestination()
            )
            Some(
              IntermediateNode(
                "image",
                textOpt.fold(Nil)(List(_)),
                Option(i.getTitle()).fold(attributes)(title =>
                  attributes + ("title" -> title)
                )
              )
            )
          case e: Emphasis =>
            val chunks = getChildrenNodes(e).map(toIntermediateNode)
            Some(
              IntermediateNode(
                "emphasis",
                chunks.flatten,
                Map("type" -> "simple")
              )
            )
          case s: StrongEmphasis =>
            val chunks = getChildrenNodes(s).map(toIntermediateNode)
            Some(
              IntermediateNode(
                "emphasis",
                chunks.flatten,
                Map("type" -> "strong")
              )
            )
          case b: BlockQuote =>
            val chunks = getChildrenNodes(b).map(toIntermediateNode)
            Some(
              IntermediateNode(
                "block.quote",
                chunks.flatten,
                Map.empty
              )
            )
          case h: HardLineBreak =>
            Some(IntermediateNode("text", Nil, Map.empty))
          case _ => None

      val (_, intermediateNode) =
        toIntermediateRec(
          getChildrenNodes(document),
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
