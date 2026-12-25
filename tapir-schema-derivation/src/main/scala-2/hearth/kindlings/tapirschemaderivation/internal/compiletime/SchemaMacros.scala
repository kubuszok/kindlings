package hearth.kindlings.tapirschemaderivation
package internal.compiletime

import hearth.MacroCommonsScala2
import hearth.kindlings.jsonschemaconfigs.JsonSchemaConfigs
import scala.reflect.macros.blackbox

final private[tapirschemaderivation] class SchemaMacros(val c: blackbox.Context)
    extends MacroCommonsScala2
    with AnnotationSupport
    with JsonSchemaConfigs
    with SchemaMacrosImpl {}
