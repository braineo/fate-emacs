![GitHub](https://img.shields.io/github/license/braineo/fate-emacs)

# Fate emacs

A personal Emacs configuration for Emacs 31 and later, used daily on Debian and macOS.

## Install

Move any existing `~/.emacs` and `~/.emacs.d` out of the way first: Emacs reads `~/.emacs` before `~/.emacs.d`.

```shell
git clone https://github.com/braineo/fate-emacs.git ~/.emacs.d
cd ~/.emacs.d && make prepare
```

`make prepare` installs the external tools with whichever of `cargo`, `npm`, `go`, `apt` and `uv` are on the machine: ripgrep, fd, the language servers, the formatters (prettier, ruff, shfmt) and the libraries the spell checker needs. Run it again to update them.

Then, inside Emacs:

- `M-x nerd-icons-install-fonts` for the icons in the mode line
- `M-x fate/treesit-install-language-grammars` for the tree-sitter grammars

On macOS, see [MACOS.md](MACOS.md) for the spell checker setup.

## What is in it

Besides the third-party packages, the configuration ships its own, in `user-lisp/`.

| Command               | What it does                                                                                                |
| --------------------- | ----------------------------------------------------------------------------------------------------------- |
| `fate/review`         | Review a GitHub or GitLab pull-request on top of Forgew with diffs side by side. `C-c C-d` in Magit         |
| `fate/rg`             | Project search and replace panel like VS Code's, driven by ripgrep, the replacement previewed inline        |
| `fate-portfolio-mode` | Live panel beside an Org roadmap: owners, effort, health and deadlines of each initiative                   |
| `fate-prose`          | Grammar checking in Markdown and Org through flycheck, by a local model, or by the system checker on macOS. |
| `fate/agents`         | The Claude sessions of this machine, and an alert when one needs you or is done. `M-m a`. Linux and macOS   |
| `fate/currency`       | Currency converter with rate charts                                                                         |
| `fate/worldtime`      | Compare time zones side by side                                                                             |
| `fate-calendar`       | China and Japan public holidays, and China's make-up working days, in the calendar                          |

Code intelligence comes from [fate-lsp](https://github.com/braineo/fate-lsp), set up in `modules/fate-langserver.el`. It is loaded from a working copy in `~/Develop/fate-lsp`; run `cargo build --release` there first, and again after each update, to build its core. Servers and languages beyond its built-in ones are in `langserver/fate-lsp.toml`.

## Local LLM

`gptel` and `fate-prose` talk to a local model: [Ollama](https://ollama.com) if it has any models installed, otherwise a [llama.cpp](https://github.com/ggml-org/llama.cpp) server at `localhost:8080`.

```shell
curl -fsSL https://ollama.com/install.sh | sh
ollama pull modelscope.cn/unsloth/gemma-4-E4B-it-GGUF:Q4_K_M
```

That is the model `fate-prose` uses by default (`fate-prose-lm-name`).

### Debug ollama failed running on Nvidia graphics card

If the system has an Nvidia graphics card but showing 100% CPU when running `ollama ps`

```text
NAME               ID              SIZE      PROCESSOR    UNTIL
deepseek-r1:14b    ea35dfe18182    9.9 GB    100% CPU     4 minutes from now
```

refer to https://github.com/ollama/ollama/blob/main/docs/troubleshooting.md#container-fails-to-run-on-nvidia-gpu and check logs from following

```shell
sudo systemctl stop ollama
OLLAMA_DEBUG=1 ollama serve 2>&1 | tee server.log
```

## Per-machine settings

On first start Emacs creates `custom.el` from `core/fate-custom-template.el`. Put what differs between machines there, such as paths. `exec-path-from-shell` is not used, so on macOS set them yourself:

```emacs-lisp
(setq exec-path (append exec-path '("/path/to/bin")))
(setenv "PATH" (concat "/path/to/bin:" (getenv "PATH")))
```

## Tips

### clangd

`clangd` needs `compile_commands.json` to know the compiler flags that are used to build the project, when some custom paths are used.

For cmake project, passing `-DCMAKE_EXPORT_COMPILE_COMMANDS=ON` to `cmake` can generate `compile_commands.json`. If it is not a cmake project,
[bear](https://github.com/rizsotto/Bear) is a right tool to generate it.

Pitfalls for `compile_commands.json`. By default `CMAKE_CXX_IMPLICIT_INCLUDE_DIRECTORIES` are not exported into `compile_commands.json`. With `compile_commands.json` clangd might still not able to figure out the include paths. In that case you can try adding following lines to the beginning of `CMakeLists.txt`. [See cmake issue](https://gitlab.kitware.com/cmake/cmake/-/issues/20912)

```cmake
if(CMAKE_EXPORT_COMPILE_COMMANDS)
    set(CMAKE_CXX_STANDARD_INCLUDE_DIRECTORIES ${CMAKE_CXX_IMPLICIT_INCLUDE_DIRECTORIES})
endif()
```

But again, if the project is using `gcc` instead of `clang`, you might see some errors like this from clangd. That's because the previous lines add `-isystem /usr/lib/gcc/x86_64-linux-gnu/14/include` and it is not compatible with clang. You can manually remove it and fine tune the CMake.

```text
E[12:12:01.769] [builtin_definition] Line 18: in included file: definition of builtin function '_mm_getcsr'
```

To manually verify if clangd works. You can run

```shell
clangd --compile-commands-dir="."  --query-driver="clang-tidy" --check="path/to/some.cpp"
```

### Build a tree-sitter grammar from source

`fate/treesit-install-language-grammars` covers the usual case. To try a local change to a grammar, build it yourself:

```shell
git clone https://github.com/tree-sitter/tree-sitter-rust.git
cd tree-sitter-rust/src
cc parser.c scanner.c -fPIC -I. --shared -o libtree-sitter-rust.so
mv libtree-sitter-rust.so ~/.emacs.d/tree-sitter/
```

### Keep Forge up to date

Pull issues and pull-requests of every Forge repository hourly with cron:

```crontab
@hourly ~/.emacs.d/bin/update_forge_repos
```

## Development

```shell
make test    # tests in .github/test-*.el
make prune   # remove packages no longer used
```
