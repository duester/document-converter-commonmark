//| mill-version: 1.0.3

import mill.*
import mill.scalalib.*
import mill.scalalib.publish.*

object `document-converter-commonmark`
    extends ScalaModule,
      SonatypeCentralPublishModule {
  def scalaVersion = "3.7.1"

  def publishVersion = "0.1.0"

  def mvnDeps = Seq(
    mvn"dev.zio::zio:2.1.20",
    mvn"io.github.duester::document-converter:0.1.4",
    mvn"org.commonmark:commonmark:0.25.1",
    mvn"com.lihaoyi::os-lib:0.11.4"
  )

  object test extends ScalaTests, TestModule.ZioTest {
    def mvnDeps = Seq(
      mvn"dev.zio::zio-test:2.1.20"
    )
  }

  def pomSettings = PomSettings(
    description =
      "Converter between markdown (common mark) and intermediary document format",
    organization = "io.github.duester",
    url = "https://github.com/duester/document-converter-commonmark",
    licenses = Seq(License.MIT),
    versionControl =
      VersionControl.github("duester", "document-converter-commonmark"),
    developers =
      Seq(Developer("duester", "Maxim Duester", "https://github.com/duester"))
  )
}
