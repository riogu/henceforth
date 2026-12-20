# henceforth

> [!warning] 
> This branch contains the source code for the experimental `hfs-assert` compiler addon.

[![Build](https://github.com/riogu/henceforth/actions/workflows/rust.yml/badge.svg)](https://github.com/riogu/henceforth/actions/workflows/rust.yml)
[![crates.io](https://img.shields.io/crates/v/henceforth.svg)](https://crates.io/crates/henceforth)

#### A statically-typed stack-based programming language with an imperative twist.

For an overview of the language and how the compiler works, see the [v1.0 release writeup](https://riogu.github.io/posts/henceforth-v1).

## What Is Henceforth?

The stack-based language world can seem scary for most programmers. Henceforth aims to ease that transition by combining imperative language features with a stack-based approach.
This is achieved by several features, including:
1. Static typing and compile-time verified stack consistency
2. Move and copy semantics for assignments and function calls, made explicit at every use
3. Familiar control flow structure despite the stack-based core
4. Simple type system with primitive types (`i32`, `f32`, `bool`, `str`) and arrays

## What is `hfs-assert`?

`hfs-assert` is a compiler tool built to teach people new to stack-based languages how to manipulate the stack. This lets them write symbolic preconditions and postconditions, and `hfs-assert` will report if the result matches the expected behavior, and in case it doesn't, it will also tell them where it failed, and how to correct it.

It creates an SMT representation of the conditions and the program, and uses MARCO enumeration to enumerate all the minimal unsatisfiable subsets of that representation (where your program failed to match the intended behavior), and the minimal correction subsets (how to correct them, if only removal is needed).
In the cases where it can't find a removal-only correction, it uses an iterative deepening search over a subset of the possible operations that can correct your program.

> [!note] 
> This tool provides a single solution, and as such, might not always be the best one.
> Additionally, since it uses simple symbolic conditions, it might not even be what you intended. This does not necessarily mean you found a bug in the tool.

## How It Works

Internally, Henceforth has a hand-written frontend (lexer, recursive-descent parser, two-pass stack/semantic analyzer) that compiles to an SSA intermediate representation akin to LLVM IR, where optimization passes (Mem2Reg, DCE, CleanCFG, etc.) run before either backend sees it. A [Cranelift](https://cranelift.dev/) backend compiles that IR to a real native executable, and is the default (`--backend cranelift`). It was the main intended target of the compiler from the start, since Henceforth was designed with the goal of compiling a stack language, rather than interpreting it. The original tree-walking interpreter (`--backend interpret`) is kept as a reference implementation.

## Getting Started

Install Henceforth from crates.io:
```
$ cargo install henceforth --features hfs-assert
```
Or build it from source:
```
$ git clone https://github.com/riogu/henceforth.git
$ cd henceforth
$ cargo install --path . --features hfs-assert
```
Either way, this installs the `henceforth` binary to your path. Compiling programs also requires a C toolchain (`cc`, `clang` or `gcc`) for linking.

Then, you can write your code in a `.hfs` file and run it:
```v
$ cat helloworld.hfs
fn main: () -> () {
    @("Hello, world!\n") &> print;
}
$ henceforth helloworld.hfs
$ ./a.out
Hello, world!
```
## Example

```rust
fn bubble_sort: ([]i32 i32) -> ([]i32) {
    let N: i32; &= N;
    let arr: [N]i32; &= arr;

    let i: i32; @(0) &= i;
    while @(i N !=) {
        let j: i32; @(0) &= j;
        while @(j #(pre = j, post = j k) { N 1 - i - } !=) {
            if @(arr j [] arr j 1 + [] >) {
                let tmp: i32; @(arr j []) &= tmp;
                @(arr j 1 + [] j) [&]= arr;
                @(tmp j 1 +)      [&]= arr;
            }
            @(j 1 +) &= j;
        }
        @(i 1 +) &= i;
    }
    @(arr)
}

fn main: () -> () {
    let arr: [5]i32;
    @([5 3 4 1 2]) &= arr;
    @(arr 5) &> bubble_sort &> print;
}
```

## Documentation

Language reference and usage docs can be found [here](https://riogu.github.io/henceforth).
These do not contain documentation on `hfs-assert`.
