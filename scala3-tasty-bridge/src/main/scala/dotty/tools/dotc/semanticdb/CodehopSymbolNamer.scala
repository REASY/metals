package dotty.tools.dotc.semanticdb

import dotty.tools.dotc.core.Contexts.Context
import dotty.tools.dotc.core.Symbols.Symbol

/** Public accessor for Dotty's package-private SemanticSymbolBuilder. */
final class CodehopSymbolNamer {
  private val underlying = new SemanticSymbolBuilder()
  def symbolName(sym: Symbol)(using Context): String =
    underlying.symbolName(sym)
}
