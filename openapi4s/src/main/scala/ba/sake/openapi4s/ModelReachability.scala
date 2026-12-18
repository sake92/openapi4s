package ba.sake.openapi4s

import scala.collection.mutable

/** Computes the minimal set of named models needed by a set of operations.
  *
  * Roots are everything the selected operations reference (path/query/header params, request and response bodies, or
  * JSON-RPC params and results), plus all error response schemas of the whole spec (those are always kept). From the
  * roots, `$ref`s are followed transitively (object properties, arrays, maps, oneOf/anyOf/allOf branches, discriminator
  * mappings).
  */
object ModelReachability {

  def minimize(
      definition: OpenApiDefinition,
      operations: List[PathDefinition],
      rpcMethods: List[RpcMethodDefinition] = List.empty
  ): OpenApiDefinition = {
    val namedByName = definition.namedSchemaDefinitions.defs.map(d => d.name -> d).toMap

    val roots = operations.flatMap(operationSchemas) ++ rpcMethods.flatMap(rpcMethodSchemas) ++ definition.errorSchemas
    val reachable = mutable.LinkedHashSet.empty[String]
    val queue = mutable.Queue.empty[String]
    def enqueue(names: Iterable[String]): Unit =
      names.foreach { name =>
        if (namedByName.contains(name) && reachable.add(name)) queue.enqueue(name)
      }

    enqueue(roots.flatMap(refNames))
    while (queue.nonEmpty) {
      val name = queue.dequeue()
      enqueue(refNames(namedByName(name).schema))
    }

    definition.copy(
      namedSchemaDefinitions = definition.namedSchemaDefinitions.copy(
        defs = definition.namedSchemaDefinitions.defs.filter(d => reachable.contains(d.name))
      )
    )
  }

  private def operationSchemas(op: PathDefinition): List[SchemaDefinition] =
    op.pathSegments.collect { case PathSegment.Param(_, schema) => schema } ++
      op.queryParams.map(_.schema) ++
      op.headerParams.map(_.schema) ++
      op.reqBody.map(_.schema) ++
      op.resBody.map(_.schema)

  private def rpcMethodSchemas(method: RpcMethodDefinition): List[SchemaDefinition] =
    method.params.map(_.schema) ++ (method.result match {
      case RpcResultDefinition.Value(schema) => List(schema)
      case _                                 => List.empty
    })

  /** Names of named schemas directly referenced by `schema` (not following refs). */
  private[openapi4s] def refNames(schema: SchemaDefinition): List[String] = schema match {
    case SchemaDefinition.Ref(name)                  => List(name)
    case SchemaDefinition.Named(name, inner)         => name :: refNames(inner)
    case SchemaDefinition.Opt(inner)                 => refNames(inner)
    case SchemaDefinition.Arr(inner, _, _, _)        => refNames(inner)
    case SchemaDefinition.MapObj(valueSchema)        => valueSchema.toList.flatMap(refNames)
    case SchemaDefinition.Obj(properties, _)         => properties.flatMap(p => refNames(p.schema))
    case SchemaDefinition.AnyOf(schemas)             => schemas.flatMap(refNames)
    case SchemaDefinition.AllOf(schemas)             => schemas.flatMap(refNames)
    case SchemaDefinition.OneOf(schemas, _, mapping) =>
      schemas.flatMap(refNames) ++ mapping.values.map(_.split("/").last)
    case _ => Nil
  }
}
