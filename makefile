make:
	ocamlfind ocamlopt -package graphics,unix -linkpkg avions.ml io.ml traffic.ml rl.ml main.ml -o simu

clean:
	rm -f *.cmi *.cmo simu *.cmx *.o