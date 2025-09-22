package ru.duester.converter.converter

import org.commonmark.node.BlockQuote
import org.commonmark.node.BulletList
import org.commonmark.node.Code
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
import org.commonmark.node.OrderedList
import org.commonmark.node.Paragraph
import org.commonmark.node.StrongEmphasis
import org.commonmark.node.Text
import ru.duester.converter.model.IntermediateNode
import ru.duester.converter.model.getChildren

object ConvertersRegistrator:
  def registerConverters(): Unit =
    SimpleNodeConverter.registerConverter[Heading]
    SimpleNodeConverter.registerConverter[Paragraph]
    SimpleNodeConverter.registerConverter[Text]
    SimpleNodeConverter.registerConverter[HtmlBlock]
    SimpleNodeConverter.registerConverter[HtmlInline]
    SimpleNodeConverter.registerConverter[Code]
    SimpleNodeConverter.registerConverter[FencedCodeBlock]
    SimpleNodeConverter.registerConverter[IndentedCodeBlock]
    SimpleNodeConverter.registerConverter[BulletList]
    SimpleNodeConverter.registerConverter[OrderedList]
    SimpleNodeConverter.registerConverter[ListItem]
    SimpleNodeConverter.registerConverter[Link]
    SimpleNodeConverter.registerConverter[Image]
    SimpleNodeConverter.registerConverter[Emphasis]
    SimpleNodeConverter.registerConverter[StrongEmphasis]
    SimpleNodeConverter.registerConverter[BlockQuote]
    SimpleNodeConverter.registerConverter[HardLineBreak]

  given SimpleNodeConverter[Heading]:
    def convert(node: Heading): Option[IntermediateNode] =
      val level = Option(node.getLevel()).getOrElse(0)
      val titleOpt = node.getChildren match
        case Nil   => None
        case nodes =>
          nodes
            .map(SimpleNodeConverter.convert)
            .flatten match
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

  given SimpleNodeConverter[Paragraph]:
    def convert(node: Paragraph): Option[IntermediateNode] =
      val chunks = node.getChildren.map(SimpleNodeConverter.convert)
      chunks match
        case chunk :: Nil => chunk
        case _            =>
          Some(IntermediateNode("block.text", chunks.flatten, Map.empty))

  given SimpleNodeConverter[Text]:
    def convert(node: Text): Option[IntermediateNode] =
      Some(IntermediateNode("text", Nil, Map("data" -> node.getLiteral())))

  given SimpleNodeConverter[HtmlBlock]:
    def convert(node: HtmlBlock): Option[IntermediateNode] =
      Some(
        IntermediateNode(
          "code",
          Nil,
          Map("data" -> node.getLiteral(), "language" -> "html")
        )
      )

  given SimpleNodeConverter[HtmlInline]:
    def convert(node: HtmlInline): Option[IntermediateNode] =
      Some(
        IntermediateNode(
          "code",
          Nil,
          Map("data" -> node.getLiteral(), "language" -> "html")
        )
      )

  given SimpleNodeConverter[Code]:
    def convert(node: Code): Option[IntermediateNode] =
      Some(IntermediateNode("code", Nil, Map("data" -> node.getLiteral())))

  given SimpleNodeConverter[FencedCodeBlock]:
    def convert(node: FencedCodeBlock): Option[IntermediateNode] =
      val attributes = Map("data" -> node.getLiteral())
      Some(
        IntermediateNode(
          "code",
          Nil,
          Option(node.getInfo()).fold(attributes) {
            case language if language.nonEmpty =>
              attributes + ("language" -> language)
            case _ => attributes
          }
        )
      )

  given SimpleNodeConverter[IndentedCodeBlock]:
    def convert(node: IndentedCodeBlock): Option[IntermediateNode] =
      Some(IntermediateNode("code", Nil, Map("data" -> node.getLiteral())))

  given SimpleNodeConverter[BulletList]:
    def convert(node: BulletList): Option[IntermediateNode] =
      val items = node.getChildren.map(SimpleNodeConverter.convert)
      Some(
        IntermediateNode(
          "list",
          items.flatten,
          Map("type" -> "unordered")
        )
      )

  given SimpleNodeConverter[OrderedList]:
    def convert(node: OrderedList): Option[IntermediateNode] =
      val items = node.getChildren.map(SimpleNodeConverter.convert)
      Some(
        IntermediateNode(
          "list",
          items.flatten,
          Map(
            "type" -> "ordered",
            "startNumber" -> node.getStartNumber().toString()
          )
        )
      )

  given SimpleNodeConverter[ListItem]:
    def convert(node: ListItem): Option[IntermediateNode] =
      val chunks = node.getChildren.map(SimpleNodeConverter.convert)
      Some(IntermediateNode("block.list.item", chunks.flatten, Map.empty))

  given SimpleNodeConverter[Link]:
    def convert(node: Link): Option[IntermediateNode] =
      val textOpt = node.getChildren match
        case Nil   => None
        case nodes =>
          nodes.map(SimpleNodeConverter.convert).flatten match
            case Nil       => None
            case textNodes =>
              Some(
                IntermediateNode("link.text", textNodes, Map.empty)
              )
      val attributes = Map(
        "destination" -> node.getDestination()
      )
      Some(
        IntermediateNode(
          "link",
          textOpt.fold(Nil)(List(_)),
          Option(node.getTitle()).fold(attributes)(title =>
            attributes + ("title" -> title)
          )
        )
      )

  given SimpleNodeConverter[Image]:
    def convert(node: Image): Option[IntermediateNode] =
      val textOpt = node.getChildren match
        case Nil   => None
        case nodes =>
          nodes.map(SimpleNodeConverter.convert).flatten match
            case Nil       => None
            case textNodes =>
              Some(
                IntermediateNode("image.text", textNodes, Map.empty)
              )
      val attributes = Map(
        "destination" -> node.getDestination()
      )
      Some(
        IntermediateNode(
          "image",
          textOpt.fold(Nil)(List(_)),
          Option(node.getTitle()).fold(attributes)(title =>
            attributes + ("title" -> title)
          )
        )
      )

  given SimpleNodeConverter[Emphasis]:
    def convert(node: Emphasis): Option[IntermediateNode] =
      val chunks = node.getChildren.map(SimpleNodeConverter.convert)
      Some(
        IntermediateNode(
          "emphasis",
          chunks.flatten,
          Map("type" -> "simple")
        )
      )

  given SimpleNodeConverter[StrongEmphasis]:
    def convert(node: StrongEmphasis): Option[IntermediateNode] =
      val chunks = node.getChildren.map(SimpleNodeConverter.convert)
      Some(
        IntermediateNode(
          "emphasis",
          chunks.flatten,
          Map("type" -> "strong")
        )
      )

  given SimpleNodeConverter[BlockQuote]:
    def convert(node: BlockQuote): Option[IntermediateNode] =
      val chunks = node.getChildren.map(SimpleNodeConverter.convert)
      Some(
        IntermediateNode(
          "block.quote",
          chunks.flatten,
          Map.empty
        )
      )

  given SimpleNodeConverter[HardLineBreak]:
    def convert(node: HardLineBreak): Option[IntermediateNode] =
      Some(IntermediateNode("text", Nil, Map.empty))
