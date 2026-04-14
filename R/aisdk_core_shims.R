# Internal shim helpers for bridging aisdk.bench to aisdk core during the
# package split. These are intentionally undocumented.

`%||%` <- function(x, y) {
  if (is.null(x)) y else x
}

chat_session_class <- function() {
  getFromNamespace("ChatSession", "aisdk")
}

language_model_v1_class <- function() {
  getFromNamespace("LanguageModelV1", "aisdk")
}

agent_class <- function() {
  getFromNamespace("Agent", "aisdk")
}

create_semantic_adapter_registry <- function(...) {
  getFromNamespace("create_semantic_adapter_registry", "aisdk")(...)
}

create_generic_semantic_adapter <- function(...) {
  getFromNamespace("create_generic_semantic_adapter", "aisdk")(...)
}

create_default_semantic_adapter_registry <- function(...) {
  getFromNamespace("create_default_semantic_adapter_registry", "aisdk")(...)
}

is_semantic_class <- function(...) {
  getFromNamespace("is_semantic_class", "aisdk")(...)
}

call_object_accessor <- function(...) {
  getFromNamespace("call_object_accessor", "aisdk")(...)
}

validate_semantic_action <- function(...) {
  getFromNamespace("validate_semantic_action", "aisdk")(...)
}

clear_semantic_action_events <- function(...) {
  getFromNamespace("clear_semantic_action_events", "aisdk")(...)
}

get_semantic_action_events <- function(...) {
  getFromNamespace("get_semantic_action_events", "aisdk")(...)
}

create_telemetry <- function(...) {
  getFromNamespace("create_telemetry", "aisdk")(...)
}

create_step <- function(...) {
  getFromNamespace("create_step", "aisdk")(...)
}

execute_tool_calls <- function(...) {
  getFromNamespace("execute_tool_calls", "aisdk")(...)
}

create_mission <- function(...) {
  getFromNamespace("create_mission", "aisdk")(...)
}

generate_text <- function(...) {
  getFromNamespace("generate_text", "aisdk")(...)
}

describe_semantic_object <- function(...) {
  getFromNamespace("describe_semantic_object", "aisdk")(...)
}

tool <- function(...) {
  getFromNamespace("tool", "aisdk")(...)
}
