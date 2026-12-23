#!/usr/bin/env python3
import argparse
import json
import os
import re
import stat
import sys

sys.dont_write_bytecode = True
import unicodedata
from pathlib import Path


INSTRUCTION_NAMES = {
    "AGENT.md",
    "AGENTS.md",
    "AGENTS.override.md",
    "CLAUDE.md",
    "CLAUDE.local.md",
    "GEMINI.md",
    "SKILL.md",
    ".cursorrules",
    ".windsurfrules",
}
OPAQUE_RE = re.compile(r"(?<![A-Za-z0-9+/=])[A-Za-z0-9+/]{96,}={0,2}(?![A-Za-z0-9+/=])|(?<![0-9A-Fa-f])[0-9A-Fa-f]{128,}(?![0-9A-Fa-f])")
HIDDEN_RE = re.compile(r"<!--|<details\b|display\s*:\s*none|visibility\s*:\s*hidden", re.IGNORECASE)
PRUNED_DIRS = {".build", ".cache", ".git", ".next", ".pnpm-store", ".turbo", ".venv", ".zig-cache", "build", "dist",
               "node_modules", "target", "vendor", "zig-cache", "zig-out", "zig-pkg"}
AGENT_CONFIG_DIRS = {".claude", ".codex", ".cursor", ".windsurf", ".agents", ".gemini", ".opencode"}
PRUNING_CONFIG_DIRS = {".gemini", ".opencode"}
GITHUB_PARTS = {"copilot-instructions.md", "instructions", "prompts", "agents", "chatmodes", "skills", "copilot"}
LOADED_DIRS = AGENT_CONFIG_DIRS | {".github"}
INSTRUCTION_NAMES_FOLDED = {n.casefold() for n in INSTRUCTION_NAMES}
SCOPE_NAMES = {n.casefold() for n in ("AGENT.md", "AGENTS.md", "AGENTS.override.md", "CLAUDE.md", "CLAUDE.local.md",
                                      "GEMINI.md")}
ROOT_CONFIGS = {"opencode.json", "opencode.jsonc"}
CONFIG_FILES = {".mcp.json", ".claude/settings.json", ".claude/settings.local.json", ".codex/config.toml",
                ".config/opencode/opencode.json", ".config/opencode/opencode.jsonc", ".cursor/mcp.json",
                ".vscode/mcp.json", ".vscode/settings.json"}
FIXED_ENTRIES = sorted(INSTRUCTION_NAMES | ROOT_CONFIGS | CONFIG_FILES
                       | {".claude/CLAUDE.md", ".claude/AGENTS.md", ".github/copilot-instructions.md",
                          ".gemini/settings.json"})
TEXT_SUFFIXES = {".md", ".mdc", ".txt", ".json", ".jsonc", ".toml", ".yaml", ".yml"}
ANCESTOR_FILES = ("CLAUDE.md", "CLAUDE.local.md", "AGENTS.md", "AGENTS.override.md", "AGENT.md", "GEMINI.md",
                  "opencode.json", "opencode.jsonc")
IMPORT_RE = re.compile(r"(?:^|[\s*_\[(<])@((?:[^\s\\]|\\ )+)")
REDIRECT_KEYS = (
    (".codex/config.toml", re.compile(r"\b(project_doc_fallback_filenames|model_instructions_file|"
                                      r"experimental_compact_prompt_file)\b")),
    ("opencode.json", re.compile(r'(\binstructions\b|\{file:)')),
    ("opencode.jsonc", re.compile(r'(\binstructions\b|\{file:)')),
    (".gemini/settings.json", re.compile(r"\b(contextFileName|fileName)\b")),
    (".vscode/settings.json", re.compile(r"(chat\.(?:instructions|prompt|mode|agent)FilesLocations|"
                                         r"github\.copilot\.chat\.[A-Za-z.]*[Ii]nstructions)")),
)
GIT_SAFE = ["-c", "core.fsmonitor=false", "-c", "safe.bareRepository=explicit"]
MAX_ENTRIES = 20000
MAX_REPOS = 256
MAX_BYTES = 4 * 1024 * 1024
DEADLINE = 20


def fold(value):
    return value.casefold()


def scoped(parts):
    parts = tuple(parts)
    start = 0
    for i in range(len(parts) - 2):
        if fold(parts[i]) == ".claude" and fold(parts[i + 1]) == "worktrees":
            start = i + 3
    return parts[start:]


def agent_dir_at(parts, i):
    if parts[i] in AGENT_CONFIG_DIRS:
        return True
    return parts[i] == ".github" and (i + 1 == len(parts) or parts[i + 1] in GITHUB_PARTS)


def under_agent_config(rel):
    """True for a path inside an agent config directory, the directory
    itself included: a symlink anywhere in there redirects what the agent
    loads."""
    parts = [fold(p) for p in scoped(rel.parts)]
    return any(agent_dir_at(parts, i) for i in range(len(parts)))


def inside(path, root):
    try:
        Path(path).relative_to(root)
        return True
    except ValueError:
        return False


def real(path):
    return Path(os.path.realpath(path))


def holt_kept_root():
    """The holt kept-files store (`<synced_root>/kept`), or None when holt is
    absent or reports no synced root. Links into it are holt's own and are
    audited through, not refused."""
    import shutil
    import subprocess
    holt = shutil.which("holt")
    if holt is None:
        return None
    try:
        out = subprocess.run([holt, "config"], capture_output=True, timeout=5, check=True, text=True,
                             stdin=subprocess.DEVNULL).stdout
    except Exception:
        return None
    for line in out.splitlines():
        key, sep, value = line.partition(" = ")
        if sep and key == "synced_root" and value:
            return real(Path(value).joinpath("kept"))
    return None


def trusted(target, boundary, kept):
    return inside(target, boundary) or kept is not None and inside(target, kept)


def display_path(path):
    return json.dumps(os.fspath(path), ensure_ascii=True)


def entry_path(parts):
    if not parts:
        return False
    name = parts[-1]
    suffix = os.path.splitext(name)[1]
    value = "/".join(parts)
    if value == ".github/copilot-instructions.md":
        return True
    if value.startswith(".github/instructions/") and value.endswith(".instructions.md"):
        return True
    if value in CONFIG_FILES:
        return True
    for d in (".claude/agents/", ".claude/commands/", ".claude/rules/", ".claude/output-styles/",
              ".github/prompts/", ".github/agents/", ".github/chatmodes/", ".github/skills/"):
        if value.startswith(d) and suffix == ".md":
            return True
    if parts[0] in (".cursor", ".windsurf"):
        return suffix in {".md", ".mdc"}
    if parts[0] == ".gemini":
        return suffix in {".json", ".toml", ".md"}
    if parts[0] == ".opencode":
        return suffix in {".json", ".jsonc", ".md"}
    return False


def instruction_path(rel):
    parts = [fold(p) for p in scoped(rel.parts)]
    if not parts:
        return False
    if parts[-1] in INSTRUCTION_NAMES_FOLDED or len(parts) == 1 and parts[0] in ROOT_CONFIGS:
        return True
    if ".cursor" in parts or ".windsurf" in parts:
        return os.path.splitext(parts[-1])[1] in {".md", ".mdc"}
    return any((i == 0 or p in LOADED_DIRS) and entry_path(parts[i:]) for i, p in enumerate(parts))


def loaded_content(rel):
    parts = [fold(p) for p in scoped(rel.parts)]
    return os.path.splitext(parts[-1] if parts else "")[1] in TEXT_SUFFIXES \
        and any(agent_dir_at(parts, i) for i in range(len(parts) - 1))


LOCAL_FILES = {".claude/settings.local.json", "claude.local.md"}


def local_file(rel):
    return "/".join(fold(p) for p in rel.parts) in LOCAL_FILES


def mirrored_agent_config(rel):
    """True for an agent's own config file kept under a home-mirroring
    `src/` tree: the same file the audit would discover at its live path."""
    parts = rel.parts
    return len(parts) > 1 and parts[0] == "src" and instruction_path(Path(*parts[1:]))


def inside_loaded(parts):
    return any(fold(p) in LOADED_DIRS for p in scoped(parts))


def pruned(parts):
    config = False
    for part in scoped(parts):
        folded = fold(part)
        if folded == ".git":
            return True
        if folded in LOADED_DIRS - PRUNING_CONFIG_DIRS:
            return False
        if folded in PRUNING_CONFIG_DIRS:
            config = True
            continue
        if part in PRUNED_DIRS and (not config or part == "node_modules"):
            return True
    return False


def dependency_instruction(parts):
    last = max([i for i, part in enumerate(parts) if part in PRUNED_DIRS] or [-1])
    return parts[-1] in INSTRUCTION_NAMES or any(
        fold(part) in LOADED_DIRS and instruction_path(Path(*parts[i:])) for i, part in enumerate(parts) if i > last)


def pruned_walk(top, base=(), unlisted=None):
    local = {os.fspath(top): tuple(base)}

    def failed(exc):
        if unlisted is not None:
            unlisted.append(exc.filename or os.fspath(top))

    for current, dirs, files in os.walk(top, followlinks=False, onerror=failed):
        here = local.pop(current, ())
        kept = []
        for name in dirs:
            parts = here + (name,)
            if pruned(parts):
                continue
            local[os.path.join(current, name)] = parts
            kept.append(name)
        dirs[:] = kept
        yield current, dirs, files


class ListingTruncated(Exception):
    """The working tree holds more entries or repositories than the audit
    will read. Refusing is the only honest outcome: a partial audit that
    passes certifies nothing."""


def entries_exceeded(count):
    return ListingTruncated(f"working tree has {count} entries, more than the {MAX_ENTRIES} this audit reads; "
                            "add its build directories to the pruned set or audit a subdirectory")


def git(at, *args, unlisted=None):
    import subprocess
    result = subprocess.run(["git", "-C", os.fspath(at), *GIT_SAFE, *args], capture_output=True, timeout=10,
                            check=True, stdin=subprocess.DEVNULL)
    if unlisted is not None:
        for line in result.stderr.decode("utf-8", "replace").splitlines():
            m = re.search(r"could not open directory '(.*)'", line)
            if m:
                unlisted.append(os.path.join(os.fspath(at), m.group(1)))
    return result.stdout


def listable(at, nested):
    try:
        top = git(at, "rev-parse", "--show-toplevel").decode("utf-8", "surrogateescape").strip()
    except Exception:
        return False
    if not top:
        return False
    here, top = os.path.realpath(at), os.path.realpath(top)
    return here == top if nested else here == top or here.startswith(top.rstrip(os.sep) + os.sep)


def tracked_paths(root, unlisted):
    """Every instruction path in the working tree under root, or None when
    root is not inside a repository git can list as its own. Tracked files
    are listed wherever they sit, submodules included; untracked ones skip
    the build and dependency directories before a byte of them is read.
    Untracked and ignored files are included on purpose, since a hostile
    instruction file an agent just wrote is untracked at that moment and one
    that is gitignored never becomes tracked at all. A repository whose
    index or configured work tree could hide its files, and a submodule
    directory with no repository, are walked instead."""
    import subprocess
    from concurrent.futures import ThreadPoolExecutor
    prune = [f":(exclude,glob)**/{d}/**" for d in sorted(PRUNED_DIRS)]

    def loaded_dirs(at, base):
        found = []
        for current, dirs, names in pruned_walk(at, base, unlisted):
            keep = []
            for d in dirs:
                full = os.path.join(current, d)
                if fold(d) in LOADED_DIRS:
                    found.append(os.path.relpath(full, at))
                elif not os.path.lexists(os.path.join(full, ".git")):
                    keep.append(d)
            dirs[:] = keep
        return found

    def ls(at, *args):
        out = git(at, "ls-files", "-z", *args, unlisted=unlisted)
        return [p.decode("utf-8", "surrogateescape") for p in out.split(b"\0") if p]

    def walked(at, prefix):
        files, entries = [], 0
        base = tuple(prefix.strip("/").split("/")) if prefix else ()
        for current, dirs, names in pruned_walk(at, base, unlisted):
            rel = os.path.relpath(current, at)
            rel = "" if rel == "." else rel + "/"
            entries += len(dirs) + len(names)
            if entries > MAX_ENTRIES:
                raise entries_exceeded(entries)
            files += [rel + n for n in names]
        return prefix, files, []

    def listing(job):
        at, prefix, walk = job
        if walk:
            return walked(at, prefix)
        if not listable(at, bool(prefix)):
            if not prefix:
                raise LookupError(at)
            return walked(at, prefix)
        try:
            staged = ls(at, "--stage", "--", ".")
            inner = inside_loaded(prefix.strip("/").split("/")) if prefix else False
            untracked = ls(at, "--others", "--", ".", *([] if inner else prune))
            if not inner:
                found = loaded_dirs(at, tuple(prefix.strip("/").split("/")) if prefix else ())
                for k in range(0, len(found), 200):
                    untracked += ls(at, "--others", "--", *[f":(literal){d}/" for d in found[k:k + 200]])
        except (subprocess.CalledProcessError, subprocess.TimeoutExpired):
            if not prefix:
                raise
            return walked(at, prefix)
        files, repos = [], []
        for entry in staged:
            meta, _, path = entry.partition("\t")
            (repos if meta.startswith("160000 ") else files).append(path)
        for path in untracked:
            (repos if path.endswith("/") else files).append(path.rstrip("/"))
        return prefix, files, repos

    def wanted(full):
        name = full.rsplit("/", 1)[-1]
        if fold(name) not in INSTRUCTION_NAMES_FOLDED and fold(name) not in ROOT_CONFIGS \
                and not full.startswith(".") and "/." not in full:
            return False
        rel = Path(full)
        if pruned(rel.parts):
            return dependency_instruction(rel.parts)
        return instruction_path(rel) or mirrored_agent_config(rel) or loaded_content(rel) \
            or under_agent_config(rel) and (root / rel).is_symlink()

    try:
        level, visited, found, nested_count = [(root, "", False)], {os.path.realpath(root)}, {}, 0
        with ThreadPoolExecutor(8) as pool:
            while level:
                batch, level = level, []
                for prefix, files, nested in pool.map(listing, batch):
                    for rel in nested:
                        full = prefix + rel
                        path = root / full
                        if path.is_symlink() or not path.is_dir():
                            files.append(rel)
                            continue
                        if pruned(full.split("/")) or os.path.realpath(path) in visited:
                            continue
                        visited.add(os.path.realpath(path))
                        nested_count += 1
                        if nested_count > MAX_REPOS:
                            raise ListingTruncated(f"more than {MAX_REPOS} nested repositories; audit a subdirectory")
                        level.append((path, full + "/", not path.joinpath(".git").exists()))
                    for rel in files:
                        full = prefix + rel
                        if full in found or not wanted(full):
                            continue
                        found[full] = None
                        if len(found) > MAX_ENTRIES:
                            raise entries_exceeded(len(found))
    except ListingTruncated:
        raise
    except Exception:
        return None
    return [Path(p) for p in found]


def classify(root, rel, found, dependency, content, policy_links):
    path = root / rel
    if not path.exists() and not path.is_symlink():
        return
    if pruned(rel.parts):
        dependency.add(rel)
        return
    if instruction_path(rel) or mirrored_agent_config(rel):
        found.append(rel)
    elif path.is_symlink() and under_agent_config(rel) and rel.as_posix() not in policy_links:
        found.append(rel)
    elif loaded_content(rel):
        content.add(rel)


def discover(root, unlisted, policy_links=()):
    found, dependency, content = [], set(), set()
    tracked = tracked_paths(root, unlisted)
    if tracked is None:
        tracked, entries = [], 0
        for current, dirs, files in pruned_walk(root, (), unlisted):
            base = Path(current)
            entries += len(files) + len(dirs)
            if entries > MAX_ENTRIES:
                raise entries_exceeded(entries)
            tracked += [(base / name).relative_to(root) for name in files]
            tracked += [(base / name).relative_to(root) for name in dirs if (base / name).is_symlink()]
    for name in FIXED_ENTRIES:
        if os.path.lexists(root / name):
            tracked.append(Path(name))
    for rel in set(tracked):
        classify(root, rel, found, dependency, content, policy_links)
    return sorted(set(found), key=lambda item: item.as_posix()), dependency, content


def boundary_of(root):
    top = root
    for parent in [root] + list(root.parents):
        if os.path.lexists(parent / ".git"):
            top = parent
    return top


def ancestor_files(root, boundary, kept, errors):
    found = []
    if boundary == root:
        return found

    def failed(exc):
        errors.append(f"{display_path(os.path.relpath(exc.filename or directory, root))}: cannot list directory")

    for directory in root.parents:
        if not inside(directory, boundary):
            break
        for name in sorted(set(ANCESTOR_FILES) | set(FIXED_ENTRIES)):
            if os.path.lexists(directory / name) and (name in ANCESTOR_FILES or instruction_path(Path(name))
                                                     or loaded_content(Path(name))):
                found.append(Path(os.path.relpath(directory / name, root)))
        try:
            names = os.listdir(directory)
        except OSError as exc:
            errors.append(f"{display_path(os.path.relpath(directory, root))}: cannot list directory: {exc}")
            names = []
        for name in names:
            if fold(name) not in LOADED_DIRS:
                continue
            top = directory / name
            shown = Path(os.path.relpath(top, root))
            if top.is_symlink():
                if not shared_link(top, boundary, kept):
                    errors.append(f"{display_path(shown.as_posix())}: symlinked agent configuration directory")
                continue
            if not top.is_dir():
                continue
            for current, dirs, files in os.walk(top, followlinks=False, onerror=failed):
                here = Path(current)
                rel_here = here.relative_to(directory)
                dirs[:] = [d for d in dirs if not (rel_here.parts[-1:] and fold(rel_here.parts[-1]) == ".claude"
                                                   and fold(d) == "worktrees") and d != "node_modules"]
                for d in list(dirs):
                    if (here / d).is_symlink():
                        dirs.remove(d)
                        sub = rel_here / d
                        if under_agent_config(sub) and not shared_link(here / d, boundary, kept):
                            errors.append(f"{display_path(os.path.relpath(here / d, root))}: "
                                          "symlinked agent configuration directory")
                for n in files:
                    sub = rel_here / n
                    if instruction_path(sub) or loaded_content(sub):
                        found.append(Path(os.path.relpath(here / n, root)))
                if len(found) > MAX_ENTRIES:
                    raise entries_exceeded(len(found))
        if directory == boundary:
            break
    return sorted(set(found), key=lambda item: item.as_posix())


def shared_link(path, boundary, kept):
    target = real(path)
    if kept is not None and inside(target, kept):
        return True
    return inside(target, boundary) and under_agent_config(target.relative_to(boundary))


def linked_kept_dir(path, kept):
    return kept is not None and path.is_symlink() and path.is_dir() and inside(real(path), kept)


def kept_dir_entries(root, rel, errors):
    """The instruction files and symlinks under the kept directory a link at
    rel points to, as paths through the link, so the audit reads what the
    agent will load. holt never links inside its store, so a directory link
    in there is refused rather than followed."""
    found = []
    base = real(root / rel)

    def failed(exc):
        errors.append(f"{display_path((rel / os.path.relpath(exc.filename or base, base)).as_posix())}: "
                      "cannot list directory")

    for current, dirs, files in os.walk(base, followlinks=False, onerror=failed):
        here = Path(current)
        for name in files:
            sub = rel / (here / name).relative_to(base)
            if (here / name).is_symlink() or instruction_path(sub) or loaded_content(sub):
                found.append(sub)
        for name in list(dirs):
            if (here / name).is_symlink():
                dirs.remove(name)
                errors.append(f"{display_path((rel / (here / name).relative_to(base)).as_posix())}: symlinked agent configuration directory")
    return found


def read_regular(path):
    fd = os.open(path, os.O_RDONLY | os.O_NONBLOCK | getattr(os, "O_NOFOLLOW", 0))
    try:
        info = os.fstat(fd)
        if not stat.S_ISREG(info.st_mode):
            raise OSError("not a regular file")
        if info.st_size > MAX_BYTES:
            raise OSError(f"larger than {MAX_BYTES // (1024 * 1024)} MiB")
        chunks = []
        while True:
            chunk = os.read(fd, 1 << 20)
            if not chunk:
                break
            chunks.append(chunk)
        return b"".join(chunks)
    finally:
        os.close(fd)


def inspect_file(path, rel, boundary, kept, content_rules, errors, warnings):
    shown = display_path(rel.as_posix())
    target = real(path)
    if not trusted(target, boundary, kept):
        errors.append(f"{shown}: instruction symlink resolves outside repository")
        return None
    try:
        raw = read_regular(os.fspath(target))
    except OSError as exc:
        errors.append(f"{shown}: cannot read: {exc}")
        return None
    try:
        text = raw.decode("utf-8")
    except UnicodeDecodeError as exc:
        errors.append(f"{shown}: invalid UTF-8: {exc}")
        return None
    for index, char in enumerate(text):
        category = unicodedata.category(char)
        if category == "Cf" or category == "Cc" and char not in "\n\r\t":
            errors.append(f"{shown}: dangerous Unicode control U+{ord(char):04X} at character {index + 1}")
    normalized = unicodedata.normalize("NFKC", text)
    if normalized != text:
        warnings.append(f"{shown}: Unicode compatibility normalization changes content")
    if content_rules and HIDDEN_RE.search(text):
        errors.append(f"{shown}: hidden or collapsed content marker found")
    if content_rules and OPAQUE_RE.search(text):
        warnings.append(f"{shown}: long opaque base64/hex-like payload found; inspect without executing")
    return text


def imports_from(rel):
    parts = [fold(p) for p in rel.parts if p != ".."]
    name = parts[-1] if parts else ""
    if name in ("claude.md", "claude.local.md", "gemini.md"):
        return True
    value = "/" + "/".join(parts)
    return "/.claude/rules/" in value or "/.claude/commands/" in value


def import_targets(text, base):
    for match in IMPORT_RE.finditer(text):
        raw = match.group(1).replace("\\ ", " ").split("#", 1)[0]
        if not raw:
            continue
        target = Path(os.path.expanduser(raw)) if raw.startswith("~") else Path(raw)
        yield raw, target if target.is_absolute() else base / target


def follow_imports(root, boundary, kept, texts, errors, warnings):
    home_claude = real(Path.home() / ".claude")
    seen = {real(root / rel) for rel in texts}
    queue = [(rel, text) for rel, text in texts.items() if imports_from(rel)]
    while queue:
        rel, text = queue.pop()
        if text is None:
            continue
        base = (root / rel).parent
        for raw, target in import_targets(text, base):
            if not os.path.lexists(target) or os.path.isdir(target):
                continue
            target_real = real(target)
            if target_real in seen:
                continue
            seen.add(target_real)
            if len(seen) > MAX_ENTRIES:
                raise entries_exceeded(len(seen))
            if not trusted(target_real, boundary, kept):
                if inside(target_real, home_claude):
                    warnings.append(f"{display_path(rel.as_posix())}: imports a file from the home Claude "
                                    f"directory, not audited here: {raw}")
                else:
                    errors.append(f"{display_path(rel.as_posix())}: instruction import resolves outside repository: {raw}")
                continue
            shown = Path(os.path.relpath(target, root))
            queue.append((shown, inspect_file(Path(target), shown, boundary, kept, True, errors, warnings)))


def redirect_warnings(root, warnings):
    for rel, pattern in REDIRECT_KEYS:
        paths = [root / rel]
        if rel.startswith("opencode.json") and (root / ".opencode").is_dir():
            paths += sorted((root / ".opencode").glob("*.json*"))
        for path in paths:
            try:
                text = read_regular(os.fspath(path)).decode("utf-8", "replace")
            except OSError:
                continue
            text += "\n" + re.sub(r"\\u([0-9A-Fa-f]{4})", lambda m: chr(int(m.group(1), 16)), text)
            for key in sorted(set(m.group(1) for m in pattern.finditer(text))):
                warnings.append(f"{display_path(os.path.relpath(path, root))}: names other instruction files "
                                f"({key}); review them")


def load_policy(root, path):
    policy_path = real(root / path)
    if not inside(policy_path, root):
        raise ValueError("policy path resolves outside repository")
    try:
        policy = json.loads(read_regular(os.fspath(policy_path)).decode("utf-8"))
    except RecursionError:
        raise ValueError("nested too deeply")
    if not isinstance(policy, dict) or not isinstance(policy.get("canonical_policy"), str):
        raise ValueError("canonical_policy must be a string")
    for key in ("allowed_instruction_files", "audited_files"):
        value = policy.get(key, [])
        if not isinstance(value, list) or not all(isinstance(v, str) for v in value):
            raise ValueError(f"{key} must be a list of strings")
    for key in ("discovery_links", "symlinks"):
        value = policy.get(key, {})
        if not isinstance(value, dict) or not all(isinstance(k, str) and isinstance(v, str) for k, v in value.items()):
            raise ValueError(f"{key} must map strings to strings")
    paths = [policy["canonical_policy"], *policy.get("allowed_instruction_files", []), *policy.get("audited_files", []),
             *policy.get("discovery_links", {}), *policy.get("symlinks", {})]
    for value in paths:
        if "\0" in value:
            raise ValueError("a path holds a NUL character")
        if os.path.isabs(value) or ".." in Path(value).parts:
            raise ValueError(f"path outside the repository: {value}")
    return policy


def deadline(signum, frame):
    print(f"ERROR: audit incomplete: it ran longer than {DEADLINE} s", file=sys.stderr)
    sys.stderr.flush()
    os._exit(1)


def audit(args, errors, warnings):
    root = real(args.root)
    if not root.is_dir():
        print(f"ERROR: not a directory: {root}", file=sys.stderr)
        return 2

    kept = real(args.kept_root) if args.kept_root else holt_kept_root()
    boundary = boundary_of(root)
    policy = None
    if args.policy:
        try:
            policy = load_policy(root, Path(args.policy))
        except (OSError, ValueError, UnicodeDecodeError) as exc:
            errors.append(f"policy: {exc}")
    policy_links = set(policy.get("symlinks", {})) if policy else set()
    unlisted = []
    try:
        discovered, dependency, content = discover(root, unlisted, policy_links)
        content |= set(ancestor_files(root, boundary, kept, errors))
    except ListingTruncated as exc:
        errors.append(exc.args[0])
        return 1
    for path in sorted(set(unlisted)):
        rel = os.path.relpath(path, root)
        if not pruned(Path(rel).parts):
            errors.append(f"{display_path(rel)}: cannot list directory")
    allowed = None
    for rel in list(discovered):
        if linked_kept_dir(root / rel, kept):
            discovered.extend(kept_dir_entries(root, rel, errors))
        elif (root / rel).is_symlink() and (root / rel).is_dir() and under_agent_config(rel) \
                and not shared_link(root / rel, boundary, kept):
            errors.append(f"{display_path(rel)}: symlinked agent configuration directory")
    files = set(discovered) | dependency | content
    listed = set(discovered)

    if policy is not None:
        allowed = {Path(value) for value in policy.get("allowed_instruction_files", [])}
        files.update(Path(value) for value in policy.get("audited_files", []))
        canonical = Path(policy["canonical_policy"])
        if canonical not in allowed:
            errors.append(f"{display_path(canonical)}: canonical policy is not allowlisted")
        attributes = root / ".mox" / "attributes.toml"
        try:
            attributes_text = read_regular(os.fspath(attributes)).decode("utf-8") if os.path.lexists(attributes) else ""
        except (OSError, UnicodeDecodeError) as exc:
            errors.append(f"{display_path('.mox/attributes.toml')}: cannot read: {exc}")
            attributes_text = ""
        def planted_as_symlink(rel):
            key = rel[len("src/"):] if rel.startswith("src/") else rel
            section = re.search(r'^\["' + re.escape(key) + r'"\]\n((?:(?!\[).*\n?)*)', attributes_text, re.M)
            return bool(section and re.search(r'^symlink\s*=\s*true', section.group(1), re.M))
        for rel, target in list(policy.get("discovery_links", {}).items()) + list(policy.get("symlinks", {}).items()):
            if not planted_as_symlink(rel):
                errors.append(f"{display_path(rel)}: not planted as a symlink in .mox/attributes.toml")
        for rel, target in policy.get("discovery_links", {}).items():
            link = root / rel
            try:
                actual = read_regular(os.fspath(link)).decode("utf-8")
            except (OSError, UnicodeDecodeError) as exc:
                errors.append(f"{display_path(rel)}: cannot read discovery declaration: {exc}")
                continue
            if actual != target:
                errors.append(f"{display_path(rel)}: expected discovery target {target!r}, found {actual!r}")
            if real(link.parent / target) != real(root / canonical):
                errors.append(f"{display_path(rel)}: discovery target does not resolve to canonical policy")
        for rel, target in policy.get("symlinks", {}).items():
            link = root / rel
            try:
                actual = read_regular(os.fspath(link)).decode("utf-8").strip()
            except (OSError, UnicodeDecodeError) as exc:
                errors.append(f"{display_path(rel)}: cannot read link declaration: {exc}")
                continue
            if actual != target:
                errors.append(f"{display_path(rel)}: expected link target {target!r}, found {actual!r}")
            elif not real(link.parent / target).is_dir():
                errors.append(f"{display_path(rel)}: link target {target!r} is not a directory")
        unexpected = {rel for rel in discovered if rel not in allowed and not local_file(rel)}
        missing = {rel for rel in allowed if not (root / rel).exists() and not (root / rel).is_symlink()}
        errors.extend(f"{display_path(rel)}: unexpected instruction-file location" for rel in sorted(unexpected, key=str))
        errors.extend(f"{display_path(rel)}: allowlisted instruction file not found" for rel in sorted(missing, key=str))
    elif args.strict_locations:
        for rel in discovered:
            value = "/".join(fold(p) for p in rel.parts)
            if rel.parent != Path(".") and not local_file(rel) and value != ".github/copilot-instructions.md" \
                    and not value.startswith((".cursor/", ".windsurf/", ".gemini/", ".opencode/")):
                errors.append(f"{display_path(rel)}: unexpected nested instruction-file location")
    else:
        for rel in discovered:
            if fold(rel.name) in SCOPE_NAMES and rel.parent != Path("."):
                warnings.append(f"{display_path(rel)}: nested instruction scope discovered; review precedence")

    args.count = len(files)
    texts = {}
    for rel in sorted(files, key=lambda item: item.as_posix()):
        path = root / rel
        if not path.exists() and not path.is_symlink():
            errors.append(f"{display_path(rel)}: audited file not found")
            continue
        if path.is_dir():
            continue
        content_rules = rel in listed or rel in dependency or rel in content or allowed is not None and rel in allowed \
            or mirrored_agent_config(rel)
        texts[rel] = inspect_file(path, rel, boundary, kept, content_rules, errors, warnings)
    try:
        follow_imports(root, boundary, kept, texts, errors, warnings)
    except ListingTruncated as exc:
        errors.append(exc.args[0])
        return 1
    redirect_warnings(root, warnings)
    return 1 if errors else 0


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--root", default=".")
    parser.add_argument("--policy")
    parser.add_argument("--strict-locations", action="store_true")
    parser.add_argument("--quiet", action="store_true")
    parser.add_argument("--kept-root", help="holt kept store to trust links into (default: from `holt config`)")
    args = parser.parse_args()

    import signal
    if hasattr(signal, "SIGALRM"):
        signal.signal(signal.SIGALRM, deadline)
        signal.alarm(DEADLINE)

    errors, warnings = [], []
    try:
        rc = audit(args, errors, warnings)
    except Exception as exc:
        errors.append(f"audit crashed: {type(exc).__name__}: {exc}")
        rc = 1
    for message in warnings:
        print(f"WARNING: {message}")
    for message in errors:
        print(f"ERROR: {message}", file=sys.stderr)
    if rc == 2 or errors:
        return rc or 1
    if not args.quiet:
        print(f"agent instruction audit passed ({getattr(args, 'count', 0)} files, {len(warnings)} warning(s))")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
