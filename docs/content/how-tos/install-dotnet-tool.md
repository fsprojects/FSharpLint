---
title: Install Dotnet Tool
category: how-to
menu_order: 1
---

# Installing as dotnet tool

The linter can be [installed as a dotnet tool](https://docs.microsoft.com/en-us/dotnet/core/tools/dotnet-tool-install).

Install as a global tool: `dotnet tool install -g dotnet-fsharplint`.

Install as tool to specific directory: `dotnet tool install --tool-path <my_directory> dotnet-fsharplint`

## Running the Console Application

The console application is a wrapper around the linter. For basic usage, just run `dotnet fsharplint lint <input>`, where `input` can be an fsproj, sln, fs, fsx file, or a string of source code.

Run `dotnet fsharplint --help` for full usage information.

When linting a project (including as part of a solution), FSharpLint sizes the compiler's project cache for the project and its transitive F# project references.
