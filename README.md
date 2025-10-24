# Haskell Nano Interpreter

A miniature interpreter written in Haskell that implements a small functional programming language called *Nano*.  
The project demonstrates compiler front-end design: lexing, parsing, and evaluation of expressions using recursive data structures.

## Overview
The Nano language supports basic arithmetic, variable bindings, function definitions, and application.  
The interpreter’s structure mirrors that of real-world functional language interpreters — a clean pipeline from text to value.

### Core Components
- **Lexer.x** – Tokenizes source code into identifiers, operators, and keywords using Alex.
- **Parser.y** – Defines the Nano grammar and builds an abstract syntax tree (AST) using Happy.
- **Types.hs** – Declares the core data types and expression representation.
- **Eval.hs** – Implements evaluation semantics with recursion and lexical scoping.

## Features
- Arithmetic (`+`, `-`, `*`, `/`)
- Conditionals (`if`, `then`, `else`)
- Let bindings (`let x = ... in ...`)
- Function definitions and application
- Nested scopes with closures
- Error handling for unbound variables

## Build & Run
Build using Stack:
```bash
stack build
stack run