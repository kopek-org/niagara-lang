  $ OCAMLRUNPARAM=b niagara --test ../examples/proj_request.nga <<EOF
  > 1: x(A1) += 1000$
  > 2: x(A2) += 1000$
  > EOF
  Error on repartition: Pool x(A2) is too low (0%), needs a default
  [50]
