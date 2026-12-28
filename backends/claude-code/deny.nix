# The permission rules claude-kategory denies: a push to main and a read of a
# credential. The software factory's managed settings deny the same list.
[
  "Bash(git push * main)"
  # `main:<dst>`. Not `main:*`, which never matches (the software factory's
  # check.nix says why), nor `main*`, which denies a branch like `maintenance`.
  "Bash(git push * main:**)"
  # `<src>:main`, `HEAD:main` included. Not `feature:maintenance`.
  "Bash(git push * *:main)"
  "Read(~/.claude/.credentials.json)"
  "Read(~/.ssh/id_*)"
  "Read(//run/secrets/**)"
]
