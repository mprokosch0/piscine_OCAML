let main () =
  Random.self_init ();
  let array = Array.make 5 "" in
  Array.set array 0 "Que dit une imprimante dans l'eau ? « J'ai papier. »";
  Array.set array 1 "Quel est le comble pour un électricien ? Ne pas être au courant.";
  Array.set array 2 "Pourquoi les oiseaux volent-ils vers le sud ? Parce que c'est trop loin à pied.";
  Array.set array 3 "Pourquoi les plongeurs plongent-ils toujours en arrière ? Parce que sinon, ils tombent dans le bateau.";
  Array.set array 4 "Qu'est-ce qui est jaune et qui attend ? Jonathan.";
  print_endline array.(Random.int 5)

let () = main ()