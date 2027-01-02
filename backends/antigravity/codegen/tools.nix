# agy 1.6.5's tools by their vendor-free name (frontend/hooks' vocabulary.json,
# every name but `other`): the one table a role's `tools:`, the glossary and
# the hook adapter read.
#
# [ ]: agy has no such tool. A skill loads by `read_file` of its listed path,
# and a subagent's last text is its hand-back.
#
# agy ends a run that lists an unknown tool or one tool twice, so no tool stands
# under two names here. It adds `manage_task`, for background shell tasks, and
# `send_message` to every agent by itself. It has no tool that lists or searches files: that is
# `rg` in the shell.
{
  shell = [ "run_command" ];
  read = [ "read_file" ];
  edit = [ "edit_file" ];
  write = [ "write_file" ];
  # Not `read_url_content`: agy accepts it and never offers it to the model.
  web = [ "search_web" ];
  delegate = [ "invoke_subagent" ];
  skill = [ ];
  handback = [ ];
  stopAgent = [ "manage_subagents" ];
  continueAgent = [ "send_message" ];
}
