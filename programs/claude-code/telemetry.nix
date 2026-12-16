# Claude Code exports each model request as an OTLP log event to `state
# listener`, which stores its exact usage. 4318 is the OTLP/HTTP default. The
# flavors' settings, claude-kategory's listener start, the context cuts and
# the hook contract probe all read it.
let
  port = 4318;
in
{
  inherit port;
  env = {
    CLAUDE_CODE_ENABLE_TELEMETRY = "1";
    OTEL_LOGS_EXPORTER = "otlp";
    OTEL_EXPORTER_OTLP_LOGS_PROTOCOL = "http/json";
    OTEL_EXPORTER_OTLP_LOGS_ENDPOINT = "http://127.0.0.1:${toString port}/v1/logs";
  };
}
