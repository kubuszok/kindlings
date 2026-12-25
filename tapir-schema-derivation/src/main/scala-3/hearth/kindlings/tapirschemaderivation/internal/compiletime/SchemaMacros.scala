package hearth.kindlings.tapirschemaderivation
package internal.compiletime

import hearth.MacroCommonsScala3
import hearth.kindlings.jsonschemaconfigs.JsonSchemaConfigs
import scala.quoted.*

final private[tapirschemaderivation] class SchemaMacros(q: Quotes)
    extends MacroCommonsScala3(using q),
      AnnotationSupport,
      JsonSchemaConfigs,
      SchemaMacrosImpl {}
