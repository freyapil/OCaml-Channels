# Channels on Shared Memory

Course: Programming Paradigms - Mini Project 11  
Student: Freya Pil Brammer - Aalborg University Copenhagen

## Explanation

Implementation of channels in OCaml inspired by Go using threads, locks
and condition variables. The project also contains tests in Go to compare with my OCaml implementation.

## Build OCaml Project

From the project root:

cd ocaml/channels  
dune build

## Run the OCaml tests

From the ocaml/channels directory:

dune runtest --force

## Run the Go tests

From the project root:

cd go  
go test -v