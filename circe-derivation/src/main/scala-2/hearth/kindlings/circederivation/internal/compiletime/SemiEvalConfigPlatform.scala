package hearth.kindlings.circederivation
package internal.compiletime

import hearth.MacroCommons

/** On Scala 2 a local implicit configuration is a plain `val`, which `semiEval` already follows. */
trait SemiEvalConfigPlatform { this: MacroCommons => }
