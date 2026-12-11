#!/usr/bin/env bats
# zsh-50-prompt.bats — tests for conf.d/50-prompt.zsh

load "helpers/zsh-helper"

setup() { setup_zsh_env; }
teardown() { teardown_zsh_env; }

MODULE="${BATS_TEST_DIRNAME}/../shell/zsh/conf.d/50-prompt.zsh"

@test "starship cache file created" {
  run_zsh_raw "
    export PATH=\"${BATS_TEST_DIRNAME}/mocks/zsh:/usr/bin:/bin\"
    source \"${MODULE}\"
    [[ -f \"\$XDG_CACHE_HOME/zsh/starship-init.zsh\" ]]
  "
  (( status == 0 ))
}

@test "starship cache reused when fresh" {
  mkdir -p "${HOME}/.cache/zsh"
  echo '# cached' > "${HOME}/.cache/zsh/starship-init.zsh"
  touch "${HOME}/.cache/zsh/starship-init.zsh"

  run_zsh_raw "
    export PATH=\"${BATS_TEST_DIRNAME}/mocks/zsh:/usr/bin:/bin\"
    source \"${MODULE}\"
    cat \"\$XDG_CACHE_HOME/zsh/starship-init.zsh\"
  "
  [[ "$output" == *"# cached"* ]]
}

@test "precmd hook registered for terminal title" {
  run_zsh_raw "
    export TERM_PROGRAM=\"ghostty\"
    export PATH=\"${BATS_TEST_DIRNAME}/mocks/zsh:/usr/bin:/bin\"
    source \"${MODULE}\"
    print -l \${precmd_functions} | grep -q _omw_set_window_title
  "
  (( status == 0 ))
}

@test "no title hook for unknown terminal" {
  run_zsh_raw "
    export TERM_PROGRAM=\"unknown-terminal\"
    export TERM=\"dumb\"
    export PATH=\"${BATS_TEST_DIRNAME}/mocks/zsh:/usr/bin:/bin\"
    unset TMUX
    source \"${MODULE}\"
    print -l \${precmd_functions} | grep -q _omw_set_window_title
  "
  (( status != 0 ))
}

@test "title hook registered for iTerm" {
  run_zsh_raw "
    export TERM_PROGRAM=\"iTerm.app\"
    export PATH=\"${BATS_TEST_DIRNAME}/mocks/zsh:/usr/bin:/bin\"
    source \"${MODULE}\"
    print -l \${precmd_functions} | grep -q _omw_set_window_title
  "
  (( status == 0 ))
}

@test "title hook registered for tmux" {
  run_zsh_raw "
    export TERM_PROGRAM=\"tmux\"
    export PATH=\"${BATS_TEST_DIRNAME}/mocks/zsh:/usr/bin:/bin\"
    source \"${MODULE}\"
    print -l \${precmd_functions} | grep -q _omw_set_window_title
  "
  (( status == 0 ))
}

@test "vcs_info fallback when starship unavailable" {
  run_zsh_raw "
    export PATH=\"/usr/bin:/bin\"
    source \"${MODULE}\"
    print \$PROMPT
  "
  [[ "$output" == *"%~"* ]]
}

@test "vcs_info fallback sets RPROMPT" {
  run_zsh_raw "
    export PATH=\"/usr/bin:/bin\"
    source \"${MODULE}\"
    print \$RPROMPT
  "
  [[ "$output" == *"%*"* ]]
}

@test "vcs_info precmd hook registered in fallback" {
  run_zsh_raw "
    export PATH=\"/usr/bin:/bin\"
    source \"${MODULE}\"
    print -l \${precmd_functions} | grep -q _omw_vcs_info_precmd
  "
  (( status == 0 ))
}
