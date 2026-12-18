package ba.sake.openapi4s.cli

import ba.sake.openapi4s.OpenApiWriter

import java.nio.file.Paths
import mainargs.{main, arg, Flag, ParserForMethods}

object OpenApi4sMain {

  @main
  def run(
      @arg(doc = "Model backend: 'circe' or 'tupson'. Defaults to 'tupson'.")
      models: String = "tupson",
      @arg(doc =
        "Server framework backend: 'http4s' or 'sharaf' for OpenAPI, 'ekser' for OpenRPC. If unset, no server is generated."
      )
      framework: Option[String] = None,
      @arg(doc = "Client backend: 'sttp' for OpenAPI, 'ekser' for OpenRPC. If unset, no client is generated.")
      client: Option[String] = None,
      @arg(
        doc =
          "OpenAPI or OpenRPC URL/file path, or a JSON Schema HTTP(S) URL/.json file/.json directory. Default is 'openapi.json'"
      )
      url: String = "openapi.json",
      @arg(doc = "Base folder for generated sources. Default is 'src/main/scala'")
      baseFolder: String = "src/main/scala",
      @arg(doc = "Base package for generated sources")
      basePackage: String,
      @arg(doc = "Validation backend: 'none', 'iron' or 'validson'. If unset, defaults to 'none'.")
      validation: String = "none",
      @arg(doc = "Comma-separated tags to generate server and client code for.")
      tags: String = "",
      @arg(doc = "Comma-separated tags to exclude from server and client. Wins over --tags.")
      excludeTags: String = "",
      @arg(doc = "Comma-separated tags for the server only. Overrides --tags.")
      serverTags: String = "",
      @arg(doc = "Comma-separated tags to exclude from the server only. Overrides --excludeTags.")
      serverExcludeTags: String = "",
      @arg(doc = "Comma-separated tags for the client only. Overrides --tags.")
      clientTags: String = "",
      @arg(doc = "Comma-separated tags to exclude from the client only. Overrides --excludeTags.")
      clientExcludeTags: String = "",
      @arg(doc =
        "Generate all models even when tag filters are set. By default, with tag filters only models used by the selected operations (plus error response models) are generated."
      )
      allModels: Flag,
      @arg(doc =
        "Add a @fallback case to named string enums and discriminated oneOfs, so unknown values parse instead of failing. Meant for clients. Tupson only."
      )
      enumFallback: Flag,
      @arg(doc = "Log level: trace, debug, info, warn, error or off. Default is info; logs go to stderr.")
      logLevel: String = "info"
  ) = {
    val normalizedLogLevel = logLevel.toLowerCase(java.util.Locale.ROOT)
    val logLevels = Set("trace", "debug", "info", "warn", "error", "off")
    require(
      logLevels.contains(normalizedLogLevel),
      s"Invalid --log-level '$logLevel'. Expected: trace, debug, info, warn, error or off."
    )
    // Configure the backend before any generator logger is initialized.
    System.setProperty("org.slf4j.simpleLogger.defaultLogLevel", normalizedLogLevel)
    val (modelsResolved, frameworkResolved, clientResolved) = resolveBackends(models, framework, client)
    val writer = OpenApiWriter(
      config = OpenApiWriter.Config(
        url = url,
        baseFolder = Paths.get(baseFolder),
        basePackage = basePackage,
        models = modelsResolved,
        framework = frameworkResolved,
        validation = validation,
        client = clientResolved,
        tags = parseTags(tags),
        excludeTags = parseTags(excludeTags),
        serverTags = parseTags(serverTags),
        serverExcludeTags = parseTags(serverExcludeTags),
        clientTags = parseTags(clientTags),
        clientExcludeTags = parseTags(clientExcludeTags),
        allModels = allModels.value,
        enumFallback = enumFallback.value
      )
    )
    writer.write()
  }

  private def parseTags(value: String): Option[List[String]] =
    value.split(",").toList.map(_.trim).filter(_.nonEmpty) match {
      case Nil  => None
      case list => Some(list)
    }

  /** Resolves the optional `--framework` and `--client` flags to library backend ids. `--models` is mandatory (always
    * generated). The library's internal "none" is not accepted from the CLI anymore — to generate no server/client,
    * omit the flag.
    */
  private[cli] def resolveBackends(
      models: String,
      framework: Option[String],
      client: Option[String]
  ): (String, String, String) = {

    val m = models.toLowerCase match {
      case "circe"  => "circe"
      case "tupson" => "tupson"
      case "none"   =>
        throw new RuntimeException(
          "Invalid --models value 'none'. Models are mandatory; use 'circe' or 'tupson'."
        )
      case other =>
        throw new RuntimeException(
          s"Unknown model backend '$other'. Available model backends: 'circe', 'tupson'."
        )
    }

    val f = framework.map(_.toLowerCase) match {
      case None           => "none"
      case Some("http4s") => "http4s"
      case Some("sharaf") => "sharaf"
      case Some("ekser")  => "ekser"
      case Some("none")   =>
        throw new RuntimeException(
          "Invalid --framework value 'none'. To generate no server, omit --framework entirely. Available server frameworks: 'http4s', 'sharaf', 'ekser'."
        )
      case Some(other) =>
        throw new RuntimeException(
          s"Unknown framework backend '$other'. Available framework backends: 'http4s', 'sharaf', 'ekser'."
        )
    }

    val c = client.map(_.toLowerCase) match {
      case None          => "none"
      case Some("sttp")  => "sttp"
      case Some("ekser") => "ekser"
      case Some("none")  =>
        throw new RuntimeException(
          "Invalid --client value 'none'. To generate no client, omit --client entirely. Available client backends: 'sttp', 'ekser'."
        )
      case Some(other) =>
        throw new RuntimeException(
          s"Unknown client backend '$other'. Available client backends: 'sttp', 'ekser'."
        )
    }

    (m, f, c)
  }

  def main(args: Array[String]): Unit = ParserForMethods(this).runOrExit(args)
}
