##############################################################################
# aliases
##############################################################################
alias pb='ps -ef | grep beam.smp | grep -v grep'
alias kb='killall -9 beam.smp'
alias ver='. ~/bin/version.sh'
#alias vim='nvim'

##############################################################################
# environment
##############################################################################
set -xg WEBUI_SKIP true
# this means don't build OTP in fish
set -xg TYPE debug
# edbg coloring
set -xg EDBG_COLOR "att=blue warn=magenta"
# fix ls dir color for dark bg (default is "exfxcxdxbxegedabagacad")
#set -xg LSCOLORS "gxfxcxdxbxegedabagacad"
set -xg LSCOLORS "Exfxcxdxcxegedabagacad"
set -xg LS_COLORS "di=1;34:ln=35:so=32:pi=33:ex=31:bd=34;46:cd=34;43:su=30;41:sg=30;46:tw=30;42:ow=30;43"

##############################################################################
# fish git prompt
##############################################################################
set __fish_git_prompt_showdirtystate 'yes'
# set __fish_git_prompt_showstashstate 'yes'
# set __fish_git_prompt_showuntrackedfiles 'yes'
# set __fish_git_prompt_showupstream 'yes'
set __fish_git_prompt_color_branch 8c2d6a
# set __fish_git_prompt_color_upstream_ahead green
# set __fish_git_prompt_color_upstream_behind red

set __fish_git_prompt_char_dirtystate '*'
# set __fish_git_prompt_char_dirtystate '⚡'
# set __fish_git_prompt_char_stagedstate '→'
# set __fish_git_prompt_char_untrackedfiles '☡'
# set __fish_git_prompt_char_stashstate '↩'
# set __fish_git_prompt_char_upstream_ahead '+'
# set __fish_git_prompt_char_upstream_behind '-'

function fish_prompt
    # Capture the exit status of the last command immediately
    set -l last_status $status
    # Palette definitions (matching #fbf7f0 warm light theme and dark backgrounds)
    set -l c_normal   (set_color normal)
    set -l c_dir      (set_color --bold 439e5c) # Mid leaf green
    set -l c_git      (set_color c74c9b)        # Vibrant plum
    set -l c_dirty    (set_color d96b14)        # Bright burnt orange
    set -l c_user     (set_color 1a85ba)        # Bright ocean blue
    set -l c_host     (set_color 149e9e)        # Bright teal
    set -l c_root     (set_color --bold e03c3c) # Vivid crimson red
    set -l c_err      (set_color --bold e03c3c) # Vivid crimson red
    set -l c_muted    (set_color 8c8277)        # Warm stone gray

    set -l prompt_color (set_color normal)
    set -l prompt_text ''
    if test $last_status -ne 0
       set prompt_color (set_color b31b1b)
       set prompt_text "($last_status) "
    end
    printf '%s%s %s%s%s$ ' (__fish_git_prompt '(%s) ') (prompt_pwd) $prompt_color $prompt_text (set_color normal)
end

##############################################################################
# fish coloring
##############################################################################
# Universal Warm Theme (Works on both #fbf7f0 and dark backgrounds)
set fish_color_normal 857a70          # Warm mid-taupe (or 'normal' to use terminal foreground)
set fish_color_command 1a85ba         # Bright ocean blue
set fish_color_keyword c74c9b         # Vibrant plum
set fish_color_quote 439e5c           # Mid leaf green
set fish_color_redirection d96b14     # Bright burnt orange
set fish_color_end 968174             # Warm umber
set fish_color_error e03c3c           # Vivid crimson red
set fish_color_param 7a6e63           # Medium warm gray-brown
set fish_color_comment 8c8277         # Stone gray
set fish_color_operator 149e9e        # Bright teal
set fish_color_escape d96b14          # Bright burnt orange
set fish_color_autosuggestion 8c8277  # Stone gray
set fish_color_cwd 439e5c             # Mid leaf green
set fish_color_cwd_root e03c3c        # Vivid crimson red
set fish_color_user 1a85ba            # Bright ocean blue
set fish_color_host 149e9e            # Bright teal
set fish_color_host_remote c74c9b     # Vibrant plum
set fish_color_status e03c3c          # Vivid crimson red
set fish_color_cancel -r

# Selection & Search (High contrast on both light and dark)
set fish_color_selection --background=6e6359
set fish_color_search_match --background=b87a14

# Pager colors
set fish_pager_color_progress 8c8277
set fish_pager_color_prefix 1a85ba --bold --underline
set fish_pager_color_completion 857a70
set fish_pager_color_description 968174
set fish_pager_color_selected_background --background=595047
