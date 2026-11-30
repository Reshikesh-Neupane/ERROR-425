# Overview
-----


Hi. If you are a mac user, please install homebrew (copy and paste the command below)


`brew install opam`


If you are a windows user, please install the following (copy and paste the command below)


`wsl --install`


`wsl --install -d Ubuntu`


`sudo apt update`


`sudo apt upgrade -y`


`sudo apt install -y zip unzip build-essential`


`sudo apt install opam`


Now, for all types, please follow the instructions below


`opam init --bare -a -y`


Don’t worry if you get a note about making sure .profile is “well-sourced” in .bashrc. You don’t need to do anything about that.


If you get a warning that OPAM is out of date, update it by running:


`opam update`


`opam switch create cs3110-2025sp ocaml-base-compiler.5.2.0`


`eval $(opam env)`


`opam install -y utop odoc ounit2 qcheck bisect_ppx menhir ocaml-lsp-server ocamlformat`


`opam install bogue`

To run the game run this command from the directory of the game:

`dune exec bin/main.exe`

test