Demostración :
queremos ver que vale la siguiente propiedad es veradera ''' alternado . alternado = id '''

tenemos las siguientes definiciones:

alternado :: Circuito -> Circuito
{AC} alternado (Caja caja) = Caja (cajaAlternada caja)
{AS} alternado (Serie ci cf) = Serie (alternado ci) (alternado cf)
{AP} alternado (Paralelo ce ci cd cs) =
Paralelo (cajaAlternada ce) (alternado ci) (alternado cd) (cajaAlternada cs)
cajaAlternada :: Caja -> Caja
{CAN} cajaAlternada Nada = Nada
{CAB} cajaAlternada Bombilla booleano = Bombilla not booleano
(.) :: (b -> c) -> (a -> b) -> a -> c
{C} (f . f) x = f (f x)
id :: a -> a
{I} id x = x
not :: Bool -> Bool
{NT} not True = False
{NF} not False = True


entonces establecemos nuestro predicado unario:

P(c) = (alternado . alternado) c = id c

Aplicamos lema de generación para nuestro tipo de dato Circuito .

Circuito puede ser o bien Caja, Serie ó Paralelo .


(me falta desplegar los tipos de serie , caja y paralelo)
dado S :: Serie 

caso base :

P(Caja caja) = 

(alternado.alternado)(Caja caja) = id (Caja caja) 

(alternado.alternado)(Caja caja) ={C}= alternado(alternado(Caja caja)) ={AC}= alternado (Caja (cajaAlternada caja)) ={AC}= Caja (cajaAlternada (cajaAlternada caja))

= id (Caja caja) ={I}= (Caja caja)


por lema de generación, caja puede ser Nada ó Bombilla (booleano):

caso Nada:

Caja (cajaAlternada (cajaAlternada Nada)) ={CAN}= Caja (cajaAlternada Nada) ={CAN}= (Caja Nada) = (Caja Nada). √

caso bombilla:

Caja (cajaAlternada (cajaAlternada (Bombilla booleano))) ={CAB}= Caja (cajaAlternada (Bombilla not booleano)) =

usamos lega de generación de booleanos, planteamos casos:

caso true:

Caja (cajaAlternada (Bombilla not true))={NT}= Caja (cajaAlternada (Bombilla False)) ={CAB}= Caja (Bombilla not False) ={NF}= Caja (Bombilla True) = id (Caja bombilla True) . √

caso false:

Caja (cajaAlternada (Bombilla not false)) ={NF}= Caja (cajaAlternada (Bombilla true)) ={CAB}= Caja ((Bombilla not true)) ={NT}= Caja ((Bombilla false)) = Caja ((Bombilla false)). √


caso base confirmado.

caso inductivo :

HI = para todo c de tipo circuito asumimos que vale (alternado . alternado) c = id c (quizá necesito ampliar la hipotesis para cada caso recursivo?)


HI caso inductivo serie : alternado.alternado (Serie c1 c2) = id (Serie c1 c2)

si vale para P(Serie c1 c2) -> vale para   P(c1)  y  P (c2) (son circuito pero no sé de que tipo)

tlq :  (alternado.alternado c1) = (id c1)  &&  (alternado.alternado c2) = (id c2)


miro caso Serie:

alternado.alternado (Serie c1 c2) = id (Serie c1 c2)

lado derecho:

id (Serie c1 c2)

={I}= (Serie c1 c2)

lado izquierdo:

alternado.alternado (Serie c1 c2) ={C}=  alternado (alternado (Serie c1 c2)) 

={AS}= alternado (Serie (alternado c1) (alternado c1)) 

={AS}= Serie alternado (alternado c1) alternado (alternado c2)

={C*2}=Serie (alternado.alternado c1) (alternado.alternado c2)
={HIc1 y HIc2}= Serie (id c1) (id c2) ={I*2}= 
    
Serie c1 c2 = Serie (c1 c2) √

pasamos al caso paralelo:

necesitamos una otra hipotesis inductiva para este caso:

HI = para todo a ::Caja y para todo b:: Caja vale :
P(Paralelo caj1 circ1 circ2 caj2) => P (circ1) && P (circ2)

tlq (alternado . alternado) (circ1) = (id circ1) && (alternado . alternado) (circ2) = (id circ2)


queremos ver :

(alternado . alternado) (Paralelo caj1 circ1 circ2 caj2) = id (Paralelo caj1 circ1 circ2 caj2)

lado drecho =

id (Paralelo caj1 circ1 circ2 caj2) ={I}

(Paralelo caj1 circ1 circ2 caj2)

lado izquierdo = 

(alternado . alternado) (Paralelo caj1 circ1 circ2 caj2) ={.}=

alternado  (alternado (Paralelo caj1 circ1 circ2 caj2)) ={AP}= 

alternado (Paralelo (cajaAlternada caj1) (alternado circ1) (alternado circ2) (cajaAlternada caj2)) ={AP}=

(Paralelo cajaAlternada(cajaAlternada caj1) alternado(alternado circ1) alternado(alternado circ2) cajaAlternada(cajaAlternada caj2)) ={C*2}=

(Paralelo cajaAlternada(cajaAlternada caj1) (alternado.alternado circ1) (alternado.alternado circ2) cajaAlternada(cajaAlternada caj2)) ={HI circ1 && circ2}=

(Paralelo cajaAlternada(cajaAlternada caj1) (id circ1) (id circ2) cajaAlternada(cajaAlternada caj2)) ={I*2}=

(Paralelo cajaAlternada(cajaAlternada caj1) (circ1) (circ2) cajaAlternada(cajaAlternada caj2))

necesitamos nuevamente lema de generación:

caj1 y caj2 pueden ser o bien Nada ó bien Bombilla

esos son 4 casos distintos:

caso caj1 = Nada && caj2 = Nada :

(Paralelo cajaAlternada(cajaAlternada Caja Nada) (circ1) (circ2) cajaAlternada(cajaAlternada Caja Nada)) ={CAN*4}= //(2 veces para cada caja)

(Paralelo  (Caja Nada) (circ1) (circ2) (Caja Nada)) = (Paralelo Caja Nada circ1 circ2 Caja Nada) √

caso caj1 = Nada && caj2 = Bombilla b con b::Bool :

(Paralelo cajaAlternada(cajaAlternada Caja Nada) (circ1) (circ2) cajaAlternada(cajaAlternada Caja Bombilla b)) ={CAN*2}=

(Paralelo (Caja Nada) (circ1) (circ2) cajaAlternada(cajaAlternada Caja Bombilla b)) ={CAB*2}=

(Paralelo (Caja Nada) (circ1) (circ2)  (Caja Bombilla not (not b)))

lema de generación de booleanos:

b puede ser o bien True o bien False:

caso b = True:

(Paralelo (Caja Nada) (circ1) (circ2)  (Caja Bombilla not(not(True)))) ={NT}=

(Paralelo (Caja Nada) (circ1) (circ2)  (Caja Bombilla not(False))) ={NF}=

(Paralelo (Caja Nada) (circ1) (circ2)  (Caja Bombilla True)) = (Paralelo (Caja Nada) (circ1) (circ2)  (Caja Bombilla True)) √

caso b = False:

(Paralelo (Caja Nada) (circ1) (circ2)  (Caja Bombilla not(not(False)))) ={NF}=

(Paralelo (Caja Nada) (circ1) (circ2)  (Caja Bombilla not(True))) ={NT}=

(Paralelo (Caja Nada) (circ1) (circ2)  (Caja Bombilla False)) = (Paralelo (Caja Nada) (circ1) (circ2)  (Caja Bombilla False)) √



se ve que el caso caso caj1 = Bombilla b && caj2 = Nada es cimétrico a este, así que paso al cuarto caso:


caso caj1 = Bombilla b && caj2 = Bombilla n para b y n :: Bool:


(Paralelo cajaAlternada(cajaAlternada Caja Bombilla b) (circ1) (circ2) cajaAlternada(cajaAlternada Caja Bombilla c)) ={CAB*4}= //(2 veces para cada lado)

(Paralelo (Caja Bombilla not(not(b))) (circ1) (circ2) (Caja Bombilla not(not(c))))

necesito usar una vez más el lema de generación de booleanos:

b y c pueden ser o bien True ó False, dando lugar a 4 casos más:

caso b = False y c = False :

(Paralelo (Caja Bombilla not(not(False))) (circ1) (circ2) (Caja Bombilla not(not(False)))) ={NF*2}=

(Paralelo (Caja Bombilla not(True)) (circ1) (circ2) (Caja Bombilla not(True))) ={NT*2}=

(Paralelo (Caja Bombilla False) (circ1) (circ2) (Caja Bombilla False)) = (Paralelo (Caja Bombilla False) (circ1) (circ2) (Caja Bombilla False)) √

casi b = False y c = True :

(Paralelo (Caja Bombilla not(not(False))) (circ1) (circ2) (Caja Bombilla not(not(True)))) ={NF}= 

(Paralelo (Caja Bombilla not(True)) (circ1) (circ2) (Caja Bombilla not(not(True)))) ={NT*2}=

(Paralelo (Caja Bombilla False) (circ1) (circ2) (Caja Bombilla not(False))) ={NF}=

(Paralelo (Caja Bombilla False) (circ1) (circ2) (Caja Bombilla True)) = (Paralelo (Caja Bombilla False) (circ1) (circ2) (Caja Bombilla True)) √

el caso b = True y c = False es igual que en la sección anterior un caso cimétrico queda semejante al anterior y me doy la libertad de darlo por hecho.

caso b = True y c = True :

(Paralelo (Caja Bombilla not(not(True))) (circ1) (circ2) (Caja Bombilla not(not(True)))) ={NT*2}=

(Paralelo (Caja Bombilla not(False)) (circ1) (circ2) (Caja Bombilla not(False))) ={NF*2}=

(Paralelo (Caja Bombilla True) (circ1) (circ2) (Caja Bombilla True)) = (Paralelo (Caja Bombilla True) (circ1) (circ2) (Caja Bombilla True)) √

con esto queda demostrado que nuestra propiedad es siempre valida. □