package ru.duester.converter

import org.commonmark.node.Document
import org.commonmark.parser.Parser
import ru.duester.converter.converter.*
import zio.Unsafe

import Converter.given
import converter.Converter

object Main:
  def main(args: Array[String]): Unit =
    ConvertersRegistrator.registerConverters()
    val parser = Parser.builder().build()
    val text = os.read(os.resource / "test.md")
    val document = parser.parse(text).asInstanceOf[Document]
    val intermediateDocument = document.toIntermediateFull
    println(intermediateDocument)
