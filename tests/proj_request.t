  $ OCAMLRUNPARAM=b niagara --test ../examples/proj_request.nga <<EOF
  > 1: x(A1) += 1000$
  > 2: x(A2) += 1000$
  > EOF
  Awaiting inputs:
  ### OUTPUTS ###
  0: ++ no events:
       
     
  1: ++ no events:
       - i { 1000, 1000 }:
         - i[x] { 1000, 1000 }:
         
       - x { 1000, 1000 }:
         - x(A1) { 1000, 1000 }:
           1000 -> i[x]
         
       
     
  2: ++ no events:
       - x { 1000, 2000 }:
         - x(A2) { 1000, 1000 }:
         
       - test { 1000, 1000 }:
       
     
