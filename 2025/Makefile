main:   main.ml  dist.cmo boids.cmo
	ocamlfind ocamlc -g -o main -package graphics graphics.cma unix.cma dist.cmo boids.cmo main.ml
boids.cmo: dist.cmo
	ocamlfind ocamlc -package graphics graphics.cma dist.cmo -c boids.ml

dist.cmo:
	ocamlfind ocamlc -c dist.ml
clean:
	rm -rf *.cmx *.cmi *.cmo
