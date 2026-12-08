listaAMelodía([N],N) :- nota(N).
listaAMelodía(L,sec(M1,M2)) :- append(A,B,L), A \= [], B \= [], listaAMelodía(A,M1), listaAMelodía(B,M2).