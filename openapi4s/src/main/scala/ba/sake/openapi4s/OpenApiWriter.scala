package ba.sake.openapi4s

import com.typesafe.scalalogging.LazyLogging

import java.nio.file.Path
import ba.sake.regenesca.{GeneratedFileSource, RegenescaGenerator, SourceMerger}
import scala.meta.contrib.implicits.TreeExtensions
import scala.meta.dialects.Scala34

class OpenApiWriter private (
    config: OpenApiWriter.Config,
    modelBackend: ModelBackend,
    frameworkBackend: FrameworkBackend,
    validationBackend: ValidationBackend,
    clientBackend: ClientBackend,
    private val openapiDefinition: OpenApiDefinition
) extends LazyLogging {

  def this(
      config: OpenApiWriter.Config,
      modelBackend: ModelBackend,
      frameworkBackend: FrameworkBackend,
      validationBackend: ValidationBackend,
      clientBackend: ClientBackend
  ) = this(
    config,
    modelBackend,
    frameworkBackend,
    validationBackend,
    clientBackend,
    OpenApiDefinition.parse(config.url, OpenApiWriter.inlineBodies(config))
  )

  private val merger = SourceMerger(mergeDefBodies = true)
  private val regenescaGenerator = RegenescaGenerator(merger)
  // clients are not edited by hand, so their methods are replaced whole, e.g. after a param is renamed
  private val clientRegenescaGenerator = RegenescaGenerator(SourceMerger(mergeDefBodies = false))

  def write(): Seq[GeneratedFileSource] = {
    logger.debug(
      s"Started generating OpenApi for '${config.url}' with models='${config.models}', framework='${config.framework}', validation='${config.validation}', client='${config.client}' ..."
    )
    val serverDefinition = OpenApiWriter.filterByTags(
      openapiDefinition,
      config.serverTags.orElse(config.tags),
      config.serverExcludeTags.orElse(config.excludeTags)
    )
    val clientDefinition = OpenApiWriter.filterByTags(
      openapiDefinition,
      config.clientTags.orElse(config.tags),
      config.clientExcludeTags.orElse(config.excludeTags)
    )
    val modelDefinition = OpenApiWriter.modelDefinition(config, openapiDefinition)
    val (validationSources, validationTypeMap) = validationBackend.generate(config, modelDefinition)
    val modelSources = modelBackend.generator(config, modelDefinition, validationTypeMap).generate()
    val modelContract = modelBackend.contract(config)
    val frameworkSources = frameworkBackend.generator(config, serverDefinition, modelContract).generate()
    val clientSources = clientBackend.generator(config, clientDefinition, modelContract).generate()
    val packagePath = config.basePackage.replaceAll("\\.", "/")
    def adapt(sources: Seq[GeneratedFileSource]) = sources.map { gsf =>
      gsf.copy(file = config.baseFolder.resolve(packagePath).resolve(gsf.file.toString))
    }
    val adaptedSources = adapt(validationSources ++ modelSources ++ frameworkSources)
    val adaptedClientSources = adapt(clientSources)
    regenescaGenerator.generate(adaptedSources)
    clientRegenescaGenerator.generate(adaptedClientSources)
    val adaptedGenSourceFiles = adaptedSources ++ adaptedClientSources
    logger.debug(
      s"Finished generating OpenApi for '${config.url}' with models='${config.models}', framework='${config.framework}', client='${config.client}'."
    )
    adaptedGenSourceFiles
  }
}

object OpenApiWriter extends LazyLogging {

  private val modelBackends = ModelBackend.byId
  private val frameworkBackends = FrameworkBackend.byId
  private val clientBackends = ClientBackend.byId

  def apply(config: Config): OpenApiWriter = {
    val modelId = ModelBackendId.fromString(config.models)
    val frameworkId = FrameworkBackendId.fromString(config.framework)
    val clientId = ClientBackendId.fromString(config.client)

    if (
      modelId == ModelBackendId.NoModel && frameworkId == FrameworkBackendId.NoFramework && clientId == ClientBackendId.NoClient
    ) {
      throw new RuntimeException(
        "Invalid config: models=none, framework=none and client=none means nothing to generate."
      )
    }

    val parsedInput = OpenApiDefinition.parseInput(config.url, inlineBodies(config))
    validateInputKind(parsedInput.kind, modelId, frameworkId, clientId)

    val modelBackend = modelBackends(modelId)
    val frameworkBackend = frameworkBackends(frameworkId)
    val clientBackend = clientBackends(clientId)

    if (!frameworkBackend.supportedModelIds.contains(modelBackend.id)) {
      logger.warn(
        s"Potentially incompatible backend combination: models='${config.models}', framework='${config.framework}'. " +
          s"Framework '${frameworkBackend.id}' may not fully support model backend '${modelBackend.id}'. " +
          s"Generated sources may require manual import/type adjustments; prefer compatible model/framework combinations when possible."
      )
    }

    if (!clientBackend.supportedModelIds.contains(modelBackend.id)) {
      logger.warn(
        s"Potentially incompatible backend combination: models='${config.models}', client='${config.client}'. " +
          s"Client '${clientBackend.id}' may not fully support model backend '${modelBackend.id}'. " +
          s"Generated sources may require manual import/type adjustments; prefer compatible model/client combinations when possible."
      )
    }

    val validationId = ValidationBackendId.fromString(config.validation)
    val validationBackend = ValidationBackend.byId(validationId)

    if (!validationBackend.supportedModelIds.contains(modelId)) {
      throw new RuntimeException(
        s"Incompatible config: --models ${config.models} does not support --validation ${config.validation}. " +
          s"Validation '${validationId}' is only compatible with model backends: ${validationBackend.supportedModelIds.mkString(", ")}"
      )
    }

    if (config.enumFallback && modelId != ModelBackendId.Tupson) {
      throw new RuntimeException(
        s"Incompatible config: --enumFallback needs --models tupson, not '${config.models}'."
      )
    }

    new OpenApiWriter(
      config,
      modelBackend,
      frameworkBackend,
      validationBackend,
      clientBackend,
      parsedInput.definition
    )
  }

  /** Each kind of input has its own server and client backends: Ekser is JSON-RPC, the others are HTTP. */
  private def validateInputKind(
      kind: OpenApiDefinition.InputKind,
      modelId: ModelBackendId,
      frameworkId: FrameworkBackendId,
      clientId: ClientBackendId
  ): Unit = {
    import OpenApiDefinition.InputKind
    val generatesServerOrClient =
      frameworkId != FrameworkBackendId.NoFramework || clientId != ClientBackendId.NoClient
    kind match {
      case InputKind.JsonSchema if generatesServerOrClient =>
        throw new RuntimeException(
          "JSON Schema input supports model generation only; omit --framework and --client."
        )
      case InputKind.OpenRpc =>
        if (!Set[FrameworkBackendId](FrameworkBackendId.NoFramework, FrameworkBackendId.Ekser).contains(frameworkId))
          throw new RuntimeException(
            s"OpenRPC input supports only --framework ekser, not '${frameworkId.toString.toLowerCase}'."
          )
        if (!Set[ClientBackendId](ClientBackendId.NoClient, ClientBackendId.Ekser).contains(clientId))
          throw new RuntimeException(
            s"OpenRPC input supports only --client ekser, not '${clientId.toString.toLowerCase}'."
          )
        if (generatesServerOrClient && modelId != ModelBackendId.Tupson)
          throw new RuntimeException("Ekser servers and clients need --models tupson.")
      case InputKind.OpenApi | InputKind.JsonSchema =>
        if (frameworkId == FrameworkBackendId.Ekser || clientId == ClientBackendId.Ekser)
          throw new RuntimeException("--framework ekser and --client ekser need an OpenRPC document as input.")
    }
  }

  /** Tupson renders inline body objects as named tuples, so it can keep them. */
  private[openapi4s] def inlineBodies(config: Config): Boolean =
    ModelBackendId.fromString(config.models) == ModelBackendId.Tupson

  case class Config(
      url: String,
      baseFolder: Path,
      basePackage: String,
      models: String,
      framework: String,
      validation: String = "none",
      client: String = "none",
      tags: Option[List[String]] = None,
      excludeTags: Option[List[String]] = None,
      serverTags: Option[List[String]] = None,
      serverExcludeTags: Option[List[String]] = None,
      clientTags: Option[List[String]] = None,
      clientExcludeTags: Option[List[String]] = None,
      /** When tag filters are set, only models reachable from the selected operations (plus error response models) are
        * generated. Set to `true` to generate all models regardless of tag filters.
        */
      allModels: Boolean = false,
      /** Add a Tupson `@fallback` case to each named string enum and discriminated `oneOf`, so values a newer server
        * adds parse instead of failing. Meant for clients: a server would accept unknown values too. Tupson only.
        */
      enumFallback: Boolean = false
  )

  /** The definition used for model (and validation) generation.
    *
    * Without any effective tag filter (or with `allModels`), all models are kept. Otherwise only models reachable from
    * the selected operations are kept: the union of server and client operations (or the `tags`/`excludeTags` selection
    * when generating models only), plus models of error responses, which are always needed.
    */
  private[openapi4s] def modelDefinition(config: Config, definition: OpenApiDefinition): OpenApiDefinition = {
    val serverActive = FrameworkBackendId.fromString(config.framework) != FrameworkBackendId.NoFramework
    val clientActive = ClientBackendId.fromString(config.client) != ClientBackendId.NoClient
    val serverFilter = (config.serverTags.orElse(config.tags), config.serverExcludeTags.orElse(config.excludeTags))
    val clientFilter = (config.clientTags.orElse(config.tags), config.clientExcludeTags.orElse(config.excludeTags))
    val activeFilters =
      if (!serverActive && !clientActive) List((config.tags, config.excludeTags))
      else List(serverFilter).filter(_ => serverActive) ++ List(clientFilter).filter(_ => clientActive)
    val isFiltered = activeFilters.exists { case (include, exclude) => include.isDefined || exclude.isDefined }
    if (config.allModels || !isFiltered) definition
    else {
      val filtered = activeFilters.map { case (include, exclude) => filterByTags(definition, include, exclude) }
      val operations = filtered.flatMap(_.pathDefinitions.defs).distinctBy(op => (op.method, op.path))
      val rpcMethods = filtered.flatMap(_.rpcMethodDefinitions).distinctBy(_.name)
      val minimized = ModelReachability.minimize(definition, operations, rpcMethods)
      logger.info(
        s"Generating ${minimized.namedSchemaDefinitions.defs.size} of ${definition.namedSchemaDefinitions.defs.size} " +
          "models (reachable from selected tags + error responses). Use allModels to generate all."
      )
      minimized
    }
  }

  /** Keeps only path definitions whose tag is in `include` (if set) and not in `exclude` (exclude wins).
    * Case-insensitive.
    */
  private[openapi4s] def filterByTags(
      definition: OpenApiDefinition,
      include: Option[List[String]],
      exclude: Option[List[String]]
  ): OpenApiDefinition =
    if (include.isEmpty && exclude.isEmpty) definition
    else {
      def matches(tags: List[String], tag: String) = tags.exists(_.equalsIgnoreCase(tag))
      def selected(tag: String) = !exclude.exists(matches(_, tag)) && include.forall(matches(_, tag))
      definition.copy(
        pathDefinitions = PathDefinitions(definition.pathDefinitions.defs.filter(d => selected(d.getTag))),
        rpcMethodDefinitions = definition.rpcMethodDefinitions.filter(d => selected(d.getTag))
      )
    }

}
