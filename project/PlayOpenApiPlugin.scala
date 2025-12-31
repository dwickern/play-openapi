import play.routes.compiler.*
import play.routes.compiler.InjectedRoutesGenerator.Dependency
import play.sbt.routes.{RoutesCompiler, RoutesKeys}
import sbt.*
import sbt.Keys.*

object PlayOpenApiPlugin extends AutoPlugin {
  override def trigger = allRequirements
  override def requires = RoutesCompiler

  object autoImport {
    val openApiRoutes = TaskKey[Seq[File]]("playOpenApiRoutes", "Compile the OpenAPI route")
  }
  import autoImport.*

  override def projectSettings: Seq[Setting[_]] = Seq(
    openApiRoutes := {
      val log = streams.value.log
      val routesFiles = (Compile / RoutesKeys.routesCompilerTasks).value
      val routesImportValue = RoutesKeys.routesImport.value
      val managedDir = (Compile / sourceManaged).value / "openapi"
      val generatedFile = managedDir / "GeneratedRouteInfo.scala"

      val rules = routesFiles.toList
        .flatMap(task => RoutesFileParser.parse(task.file).right.get)

      @annotation.tailrec
      def prepare(
        rules: List[Rule],
        includes: Seq[Include],
        routes: Seq[Route]
      ): (Seq[Include], Seq[Route]) = rules match {
        case (inc: Include) :: rs =>
          prepare(rs, inc +: includes, routes)

        case (rte: Route) :: rs =>
          prepare(rs, includes, rte +: routes)

        case _ => includes.reverse -> routes.reverse
      }

      val (includes, routes) = prepare(rules, Seq.empty, Seq.empty)

      // Generate dependency descriptors for all includes
      val includesDeps: Map[String, Dependency[Include]] =
        includes
          .groupBy(_.router)
          .zipWithIndex
          .flatMap {
            case ((router, includes), index) =>
              includes.headOption.map { inc => router -> Dependency(router.replace('.', '_') + "_" + index, router, inc) }
          }

      // Generate dependency descriptors for all routes
      val routesDeps: Map[(Option[String], String, Boolean), Dependency[Route]] =
        routes
          .groupBy { r => (r.call.packageName, r.call.controller, r.call.instantiate) }
          .zipWithIndex
          .flatMap {
            case ((key @ (packageName, controller, instantiate), routes), index) =>
              routes.headOption.map { route =>
                val clazz = packageName.map(_ + ".").getOrElse("") + controller
                // If it's using the @ syntax, we depend on the provider (ie, look it up each time)
                val dep   = if (instantiate) s"javax.inject.Provider[$clazz]" else clazz
                val ident = controller + "_" + index

                key -> Dependency(ident, dep, route)
              }
          }

      // Get the distinct dependency descriptors in the same order as defined in the routes file
      val orderedDeps = rules.map {
        case include: Include =>
          includesDeps(include.router)
        case route: Route =>
          routesDeps((route.call.packageName, route.call.controller, route.call.instantiate))
      }.distinct

      // Map all the rules to dependency descriptors
      val rulesWithDeps = rules.map {
        case include: Include =>
          includesDeps(include.router).copy(rule = include)
        case route: Route =>
          routesDeps((route.call.packageName, route.call.controller, route.call.instantiate)).copy(rule = route)
      }

      val (identifiers, operations) = rulesWithDeps.zipWithIndex.map {
        case (Dependency(ident, _, route @ Route(HttpVerb(verb), pathPattern, call @ HandlerCall(_, _, _, method, parameters), _, modifiers)), idx) =>
          val path = pathPattern.parts.map {
            case StaticPart(path) => path
            case DynamicPart(name, constraint, encode) => s"{$name}"
          }.mkString("/", "", "")

          val macroInvocation = parameters match {
            case None => s"Operation.fromAction($ident.$method)"
            case Some(Nil) => s"Operation.fromAction(() => $ident.$method())"
            case Some(params) =>
              val placeholders = params.map(p => s"_: ${p.typeName}").mkString(", ")
              s"Operation.fromAction($ident.$method($placeholders))"
          }
          val updateParams = parameters.toList.flatten.zipWithIndex.map { case (param, idx) =>
            val in = if (pathPattern.has(param.name)) ".inPath" else ".inQuery"
            val required = if (param.default.isEmpty) ".required" else ""
            s""".updateParam[${param.typeName}]($idx, _$in$required.name("${param.name}"))"""
          }.mkString("\n")

          val identifier = play.routes.compiler.templates.baseIdentifier(route, idx)
          val body =
            s"""//$route
               |private val $identifier = $macroInvocation
               |  .path("$path")
               |  .verb(HttpVerb.$verb)
               |${updateParams.indent(2)}
               |""".stripMargin

          identifier -> body

        case (Dependency(_, _, Include(prefix, router)), idx) =>
          // TODO route includes
          ???
      }.unzip

      val additionalImports = routesImportValue
        .map { imp => s"import $imp" }
        .mkString("\n")

      val constructorArgs = orderedDeps
        .map { case Dependency(ident, clazz, _) => s"  $ident: $clazz," }
        .mkString("\n", "\n", "\n")

      val appendOperations = identifiers
        .map(id => s".operation($id)")
        .mkString("\n")

      val body =
        s"""${operations.mkString("\n")}
           |
           |val openApi: OpenApi = OpenApi.empty
           |${appendOperations.indent(2)}
           |""".stripMargin

      val fileContent =
        s"""
           |package openapi
           |
           |import com.github.dwickern.openapi.*
           |
           |$additionalImports
           |
           |class GeneratedRouteInfo @javax.inject.Inject() ($constructorArgs) {
           |${body.indent(2)}
           |}
           |""".stripMargin

      // TODO only generate if the inputs have changed
      IO.write(generatedFile, fileContent)
      log.info(s"Generated OpenAPI route info in ${generatedFile.getPath}")

      Seq(generatedFile)
    },
    Compile / sourceGenerators += Def.task(openApiRoutes.value).taskValue,
  )
}
