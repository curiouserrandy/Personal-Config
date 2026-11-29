# Prefix because I want the M1 versions to be ahead of the intel versions.
export HOMEBREW_PREFIX="/opt/homebrew";
export HOMEBREW_CELLAR="/opt/homebrew/Cellar";
export HOMEBREW_REPOSITORY="/opt/homebrew";
prefix_path_with_dirlist PATH /opt/homebrew/bin /opt/homebrew/sbin
suffix_path_with_dirlist INFOPATH /opt/homebrew/share/info
suffix_path_with_dirlist MANPATH /opt/homebrew/manpages  # May be wrong
