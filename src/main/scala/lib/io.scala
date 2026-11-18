package org.merlin.aoc
package lib

import scala.io.Source
import scala.quoted.*

object io:
  def load(name: String)(using SF: SourceFile): String =
    Source.fromResource(s"${SF.path}/$name").mkString

  def loadv(name: String)(using SF: SourceFile): Vector[String] =
    Source.fromResource(s"${SF.path}/$name").mkString.linesIterator.toVector

  def loadf(path: String): String =
    Source.fromResource(path).mkString

  inline given instance: SourceFile =
    ${ SourceFile.sourceFile_impl }
end io

private case class SourceFile(file: String):
  def path: String =
    """[a-z]+\d{4}/[a-z]+\d{2}""".r // .../src/main/scala/year20xx/dayxx.scala
      .findFirstIn(file)
      .getOrElse(throw Error(s"Path $file does not match regex"))

private object SourceFile:
  def sourceFile_impl(using ctx: Quotes): Expr[SourceFile] =
    val rootPosition = ctx.reflect.Position.ofMacroExpansion
    val file         = Expr(rootPosition.sourceFile.path)
    '{ SourceFile($file) }
