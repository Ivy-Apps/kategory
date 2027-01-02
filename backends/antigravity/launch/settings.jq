# A flavor's settings.json made ready for one start: $home is the user's home,
# $cwd the folder agy starts in, its real path. agy compares paths as text.
.trustedWorkspaces = [$cwd]
| .permissions.deny |= map(split("@HOME@") | join($home))
