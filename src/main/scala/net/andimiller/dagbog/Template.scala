package net.andimiller.dagbog

import cats.effect.IO
import cats.parse.{Parser, Parser0}
import cats.parse.Parser.*
import cats.syntax.all.*
import io.circe.Json

enum FunctionArg:
  case Literal(value: String)
  case VarRef(name: String)

enum TemplateExpr:
  case Literal(text: String)
  case Variable(name: String)
  case If(field: String, thenBranch: List[TemplateExpr], elseBranch: List[TemplateExpr])
  case For(field: String, body: List[TemplateExpr], separator: Option[List[TemplateExpr]])
  case Partial(path: String)
  case Body
  case FunctionCall(name: String, args: List[FunctionArg])

object Template:
  // --- Parser ---

  private val dollar: Parser[Unit] = char('$')

  /** Any text not containing $ */
  private val literalText: Parser[TemplateExpr] =
    charsWhile(c => c != '$').map(TemplateExpr.Literal(_))

  /** A single literal $ (escaped as $$) */
  private val escapedDollar: Parser[TemplateExpr] =
    string("$$").as(TemplateExpr.Literal("$"))

  /** An identifier: letters, digits, hyphens, underscores */
  private val ident: Parser[String] =
    charIn(('a' to 'z') ++ ('A' to 'Z') ++ ('0' to '9') ++ Seq('-', '_')).rep.map(_.toList.mkString)

  /** Keywords that should NOT be parsed as variable names */
  private val keywords = Set("else", "endif", "endfor", "sep")

  /** $body$ special variable */
  private val bodyExpr: Parser[TemplateExpr] =
    (dollar *> string("body") <* dollar).backtrack.as(TemplateExpr.Body)

  /** $partial("path")$ */
  private val partialExpr: Parser[TemplateExpr] =
    (dollar *> string("partial(\"") *> charsWhile(c => c != '"') <* string("\")") <* dollar).backtrack
      .map(TemplateExpr.Partial(_))

  /** A quoted string literal argument: "..." */
  private val quotedString: Parser[String] =
    (char('"') *> charsWhile0(c => c != '"') <* char('"'))

  /** A single function argument: quoted string or bare identifier (var ref) */
  private val functionArg: Parser[FunctionArg] =
    quotedString.map(FunctionArg.Literal(_)).backtrack |
      ident.map(FunctionArg.VarRef(_))

  /** Comma-separated argument list (possibly empty) */
  private val functionArgList: Parser0[List[FunctionArg]] =
    functionArg.repSep0(char(',').surroundedBy(charsWhile0(_ == ' ')))

  /** $name(args...)$ — function call expression */
  private val functionCallExpr: Parser[TemplateExpr] =
    (dollar *> ident ~ (char('(') *> functionArgList <* char(')')) <* dollar).backtrack
      .map { case (name, args) => TemplateExpr.FunctionCall(name, args) }

  /** $variable$ where variable is NOT a keyword - uses filter which backtracks on failure */
  private val variableExpr: Parser[TemplateExpr] =
    (dollar *> ident <* dollar).backtrack
      .filter(name => !keywords.contains(name) && !name.startsWith("if(") && !name.startsWith("for("))
      .backtrack
      .map(TemplateExpr.Variable(_))

  // Helpers for if/for open/close tags
  private val ifOpen: Parser[String] =
    (dollar *> string("if(") *> ident <* char(')') <* dollar).backtrack

  private val elseTag: Parser[Unit] =
    (dollar *> string("else") <* dollar).backtrack.void

  private val endifTag: Parser[Unit] =
    (dollar *> string("endif") <* dollar).backtrack.void

  private val forOpen: Parser[String] =
    (dollar *> string("for(") *> ident <* char(')') <* dollar).backtrack

  private val sepTag: Parser[Unit] =
    (dollar *> string("sep") <* dollar).backtrack.void

  private val endforTag: Parser[Unit] =
    (dollar *> string("endfor") <* dollar).backtrack.void

  /** $if(field)$...$else$...$endif$ or $if(field)$...$endif$ */
  private lazy val ifExpr: Parser[TemplateExpr] =
    (ifOpen ~ Parser.defer0(bodyExprs) ~ (elseTag *> Parser.defer0(bodyExprs)).backtrack.? <* endifTag).map {
      case ((field, thenBranch), elseBranch) =>
        TemplateExpr.If(field, thenBranch, elseBranch.getOrElse(Nil))
    }

  /** $for(field)$...$sep$...$endfor$ or $for(field)$...$endfor$ */
  private lazy val forExpr: Parser[TemplateExpr] =
    (forOpen ~ Parser.defer0(bodyExprs) ~ (sepTag *> Parser.defer0(bodyExprs)).backtrack.? <* endforTag).map { case ((field, body), sep) =>
      TemplateExpr.For(field, body, sep)
    }

  /** A single template expression including structural ones */
  private lazy val templateExpr: Parser[TemplateExpr] =
    escapedDollar.backtrack | partialExpr | bodyExpr | ifExpr.backtrack | forExpr.backtrack | functionCallExpr | variableExpr | literalText

  /** Body expressions inside if/for blocks */
  private lazy val bodyExprs: Parser0[List[TemplateExpr]] =
    Parser.defer(templateExpr).rep0

  /** Top-level: zero or more template expressions */
  private lazy val templateExprs: Parser0[List[TemplateExpr]] =
    Parser.defer(templateExpr).rep0

  def parse(input: String): Either[String, List[TemplateExpr]] =
    templateExprs
      .parseAll(input)
      .left
      .map(e => s"Template parse error at offset ${e.failedAtOffset}: ${e.expected.toList.mkString(", ")}")

  // --- Renderer ---

  def render(
      exprs: List[TemplateExpr],
      ctx: Context,
      item: Item[String],
      loadTemplate: String => IO[List[TemplateExpr]],
      functions: TemplateFunctions = Map.empty
  ): IO[String] =
    exprs.traverse(renderExpr(_, ctx, item, loadTemplate, functions)).map(_.mkString)

  private def renderExpr(
      expr: TemplateExpr,
      ctx: Context,
      item: Item[String],
      loadTemplate: String => IO[List[TemplateExpr]],
      functions: TemplateFunctions
  ): IO[String] =
    expr match
      case TemplateExpr.Literal(text) =>
        IO.pure(text)

      case TemplateExpr.Body =>
        IO.pure(item.body)

      case TemplateExpr.Variable(name) =>
        ctx
          .lookup(name, item)
          .map:
            case Some(ContextValue.StringVal(v))  => v
            case Some(ContextValue.BoolVal(v))    => v.toString
            case Some(ContextValue.ListVal(_, _)) => ""
            case None                             => ""

      case TemplateExpr.If(field, thenBranch, elseBranch) =>
        ctx
          .lookup(field, item)
          .flatMap:
            case Some(ContextValue.BoolVal(false)) =>
              render(elseBranch, ctx, item, loadTemplate, functions)
            case Some(ContextValue.StringVal(""))  =>
              render(elseBranch, ctx, item, loadTemplate, functions)
            case Some(_)                           =>
              render(thenBranch, ctx, item, loadTemplate, functions)
            case None                              =>
              render(elseBranch, ctx, item, loadTemplate, functions)

      case TemplateExpr.For(field, body, separator) =>
        ctx
          .lookup(field, item)
          .flatMap:
            case Some(ContextValue.ListVal(items, itemCtx)) =>
              items.zipWithIndex
                .traverse { case (listItem, idx) =>
                  val combinedCtx = itemCtx |+| ctx
                  render(body, combinedCtx, listItem, loadTemplate, functions).map { rendered =>
                    if idx > 0 then
                      separator match
                        case Some(sepExprs) =>
                          val sepStr = sepExprs.map {
                            case TemplateExpr.Literal(t) => t
                            case _                       => ""
                          }.mkString
                          sepStr + rendered
                        case None           => rendered
                    else rendered
                  }
                }
                .map(_.mkString)
            case _                                          =>
              IO.pure("")

      case TemplateExpr.Partial(path) =>
        loadTemplate(path).flatMap(exprs => render(exprs, ctx, item, loadTemplate, functions))

      case TemplateExpr.FunctionCall(name, args) =>
        functions.get(name) match
          case None     => IO.pure("")
          case Some(fn) =>
            args
              .traverse {
                case FunctionArg.Literal(v) => IO.pure(Json.fromString(v))
                case FunctionArg.VarRef(n)  =>
                  ctx.lookup(n, item).map {
                    case Some(ContextValue.StringVal(v))  => Json.fromString(v)
                    case Some(ContextValue.BoolVal(v))    => Json.fromBoolean(v)
                    case Some(ContextValue.ListVal(_, _)) => Json.Null
                    case None                             => Json.Null
                  }
              }
              .map(resolved => Json.arr(resolved*))
              .flatMap(fn.apply)
              .map(TemplateFunction.renderResult)
