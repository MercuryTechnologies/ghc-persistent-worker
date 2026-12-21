def extension_flags(lang, exts):
    return (["-X" + lang] + ["-X" + ext for ext in exts])

def flag_set(flag_config, flags):
    all_flags = []
    for f in flags:
        if flag_config.get(f):
            all_flags.extend(flag_config[f])
    return all_flags

def cpp_flags(flags):
    return ["-D" + f for f in flags]

def cpp_flags_when(is_enabled, cpp_fs):
    if is_enabled:
      return cpp_flags(cpp_fs)
    else:
      return []

def ghc914_flags(flags):
    """The flags of a GHC 9.14 build: `flags`, plus `gbc` when the root
    project says that its GHC 9.14 has the bytecode artifacts (.gbc)
    backport, with `[ghc914] bytecode_artifacts = true` in its .buckconfig.

    The worker compiles with `gbc` on exactly such a GHC, so the project
    that picks the GHC also picks the flag.
    """
    has_gbc = read_root_config("ghc914", "bytecode_artifacts", "false").lower() == "true"
    return flags + (["gbc"] if has_gbc else [])
