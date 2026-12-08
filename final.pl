%variablesLibres(+M, -L)
variablesLigadas(var(_),[]).
variablesLigadas(lam(X,M),[X|XS]) :- variablesLigadas(M,XS).
variablesLigadas(app(M,N),XS) :- variablesLigadas(M,A), variablesLigadas(N,B), append(A,B,XS).
variables(var(X),[X]).
variables(lam(_,M),XS) :- variables(M,XS).
variables(app(M,N),XS) :- variables(M,A), variables(N,B), append(A,B,XS).
variablesLibres(M,[]) :- variables(M,VS), variablesLigadas(M,VLigadas), not((member(V,VS), not((member(V,VLigadas))))).
variablesLibres(M,VS) :- variables(M,Vars), variablesLigadas(M,VLigadas), subtract(Vars,VLigadas,VS).

desde(X, X).
desde(X, Y) :- N is X+1, desde(N, Y).

tamano(var(_),1).
tamano(lam(_,M),T) :- tamano(M,T1), T is T1 + 1.
tamano(app(M,N),T) :- tamano(M,T1), tamano(N,T2), T is 1 + T1 + T2.

lambdaDeTamano(1,XS,var(X)) :- member(X,XS).
lambdaDeTamano(T,XS,lam(X,M)) :- T > 1, member(X,XS), T2 is T-1, lambdaDeTamano(T2,XS,M).  

generarLambdaTerminos(XS,M) :- desde(1,N), lambdaDeTamano(N,XS,M).

%--------------------------------

%formula(+F)
formula(X) :- atom(X).
formula(not(P)) :- formula(P).
formula(and(P,Q)) :- formula(P), formula(Q).
formula(or(P,Q)) :- formula(P), formula(Q).

formula(XS,var(X)) :- member(X,XS).
formula(XS,not(P)) :- formula(XS, P).
formula(XS,and(P,Q)) :- formula(XS, P), formula(XS, Q).
formula(XS,or(P,Q)) :- formula(XS,P), formula(XS,Q).

%El predicado es reversible

tautology(F) :- formula(F), not((valuation(F,V), not(eval(V,F)))).

%--------------------------------

%generarRompecabezas(+S,-R)
generarRompecabezas(S,[S]) :- length(S,LS), LS >= 2.
generarRompecabezas(S,[P|R]) :- append(P,Resto,S), length(P,LP), LP >= 2, last(P,X), generarRompecabezas([X|Resto],R).

%--------------------------------
estructuraDeTamaño(1,o).
estructuraDeTamaño(1,[]).
estructuraDeTamaño(T,[E | ES]) :- TE is T-1, between(1,TE,N), estructuraDeTamaño(N,E), TES is T-N, estructuraDeTamaño(TES,ES), ES \= o.

estructuraArborea(E) :- desde(1,N), estructuraDeTamaño(N,E).
%--------------------------------
progenitor(diego,dalma).
progenitor(diego,gianinna).
progenitor(tota,diego).
progenitor(chitoro,ana).
progenitor(ana,daniel).
progenitor(dalma, nieto).
progenitor(gianinna, nieto).
pareja(gianinna,osvaldo).
pareja(chitoro,tota).
pareja(diego,claudia).
pareja(ana,pedro).


pareja(X,Y) :- pareja(Y,X).
ancestro(A,X) :- progenitor(A,X).
ancestro(A,X) :- progenitor(A,Y), ancestro(Y,X).

descendientes(P,L) :- descendientesAux(P,[],L).

descendientesAux(P,LS,[]) :- not((ancestro(P,A), not(member(A,LS)))).
descendientesAux(P,LS,[D|DS]) :- ancestro(P,D), not(member(D,LS)), append(LS,[D],LS2), descendientesAux(P,LS2,DS).

ancestroComunMasCercano(P1,P2,A) :- setof(X, ancestroComunMasCercanoAux(P1,P2,X),L), member(A,L).

ancestroComunMasCercanoAux(P1,P2,A) :- ancestro(A,P1), ancestro(A,P2), not((ancestro(A2,P1),ancestro(A2,P2), A2 \= A, ancestro(A,A2))).