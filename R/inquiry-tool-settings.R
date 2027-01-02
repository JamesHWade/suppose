inquiry_tool_bundles <- function() {
  list(
    files = list(
      label = "Read files and data",
      detail = "Explore local documents and CSV data. Find files and search their contents.",
      tools = c(
        "read_file",
        "read_markdown",
        "read_csv",
        "list_files",
        "glob_files",
        "grep_files"
      )
    ),
    write = list(
      label = "Write and edit files",
      detail = "Create and edit files inside the working folder.",
      tools = c("write_file", "edit_file", "multi_edit")
    ),
    web = list(
      label = "Search and read the web",
      detail = "Find information online and read web pages.",
      tools = c("web_search", "web_fetch")
    ),
    console = list(
      label = "Run R, Python and SQL in a sandbox",
      detail = "Run calculations, queries and simulations, create plots, and revise them in conversation. Code can read local files, but cannot change them or use the network. Chat can offer you files that the code makes, to add to your record.",
      tools = c("send", "stage_console_artifact")
    ),
    r = list(
      label = "Run R code",
      detail = "Run calculations and simulations, create plots, and revise them in conversation. Can also change files and access the network.",
      tools = "run_r_code"
    ),
    shell = list(
      label = "Run shell commands",
      detail = "Run local programs and terminal commands. Can change files and access the network.",
      tools = "run_bash"
    )
  )
}

inquiry_extra_tools <- function(bundles) {
  if (
    !is.character(bundles) ||
      anyNA(bundles) ||
      !all(bundles %in% names(inquiry_tool_bundles()))
  ) {
    abort_suppose("Choose supported tool bundles.", "tools")
  }
  names <- inquiry_bundle_tool_names(bundles)
  Filter(function(tool) tool@name %in% names, deputy::tools_all())
}

inquiry_bundle_tool_names <- function(bundles) {
  unlist(
    lapply(inquiry_tool_bundles()[unique(bundles)], `[[`, "tools"),
    use.names = FALSE
  )
}

# Deputy decides from a tool's annotations whether a policy allows it, and
# treats a tool without them as destructive and open-world. The inquiry tools
# read the record or stage a suggestion for the person to review: none of them
# changes the record, and none reaches beyond this R process.
inquiry_read_annotations <- function() {
  ellmer::tool_annotations(
    read_only_hint = TRUE,
    open_world_hint = FALSE,
    idempotent_hint = TRUE
  )
}

inquiry_draft_annotations <- function() {
  ellmer::tool_annotations(
    read_only_hint = FALSE,
    destructive_hint = FALSE,
    open_world_hint = FALSE
  )
}

# The inquiry tools are allowed by their own annotations. There is no
# permission callback: Deputy lets one narrow what the capabilities allow,
# never widen it. Deputy exempts its own reader for large offloaded results
# from the allowlist, so listing it here is only explicit.
inquiry_permissions <- function(bundles, working_dir) {
  core <- c(
    "read_inquiry",
    "show_evidence",
    "propose_interpretation",
    "propose_normal_contrast",
    "preview_proposal",
    "draft_model_extension",
    "draft_sensitivity",
    "draft_regression",
    "draft_measurements",
    "draft_research_design",
    "draft_regression_test",
    "draft_regression_sensitivity",
    "draft_forecast",
    "ask_user",
    "deputy_read_tool_result"
  )
  deputy::Permissions(
    mode = "standard",
    file_read = "files" %in% bundles,
    file_write = if ("write" %in% bundles) working_dir else FALSE,
    bash = "shell" %in% bundles,
    r_code = "r" %in% bundles,
    web = "web" %in% bundles,
    install_packages = FALSE,
    tool_allowlist = c(core, inquiry_bundle_tool_names(bundles))
  )
}

inquiry_agent_config <- function(agent) {
  if (is.null(agent) || !is.function(agent$inquiry_config)) {
    return(NULL)
  }
  agent$inquiry_config()
}

inquiry_agent_tools <- function(agent, assistant) {
  core <- assistant$tools(NULL)
  extras <- if (!is.null(agent) && is.function(agent$inquiry_extra_tools)) {
    agent$inquiry_extra_tools()
  } else {
    list()
  }
  tools <- c(core, extras)
  stats::setNames(tools, vapply(tools, function(tool) tool@name, character(1)))
}
