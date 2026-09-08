module TP1 where
data Caja = Bombilla Bool | Nada
              deriving Eq
instance Show Caja where
    show = showDeCaja

showDeCaja :: Caja -> String 
showDeCaja (Bombilla True) = "Luz prendida"
showDeCaja (Bombilla False) = "Luz apagada"
showDeCaja (Nada) = "nada"

data Circuito = Caja     Caja
              | Serie    Circuito Circuito
              | Paralelo Caja Circuito Circuito Caja
                  deriving Eq
instance Show Circuito where
    show = showDeCircuito

circuitoEjemplo = Serie
  ( Paralelo
    on
    (Paralelo off cajaNada cajaOn on)
    (Paralelo Nada cajaOn cajaOff Nada)
    on
  )
  cajaOn

circuitoEjemploEncendido = Serie
  ( Paralelo
    on
    (Paralelo off cajaNada cajaOn on)
    (Paralelo on cajaOn cajaOff on)
    on
  )
  cajaOn

circuitoInvertidoEjemplo = Serie
  cajaOn
  ( Paralelo
    on
    (Paralelo Nada cajaOff cajaOn Nada)
    (Paralelo on cajaOn cajaNada off)
    on
  )


showDeCircuito :: Circuito -> String
showDeCircuito (Caja caja) = showDeCaja caja
showDeCircuito (Serie circuitoInicial circuitoFinal) =
  (showDeCircuito circuitoInicial) ++ "-" ++ (showDeCircuito circuitoFinal)
showDeCircuito (Paralelo cajaEntrada circuitoIzquierdo circuitoDerecho cajaSalida) =
  (showDeCaja cajaEntrada) ++
  "{" ++ (showDeCircuito circuitoIzquierdo) ++ "}" ++
  "{" ++ (showDeCircuito circuitoDerecho) ++ "}" ++
  (showDeCaja cajaSalida)

showDeCircuitoConEstructura :: Circuito -> String
showDeCircuitoConEstructura (Caja caja) = showDeCaja caja
showDeCircuitoConEstructura (Serie circuitoInicial circuitoFinal) = "(" ++
  (showDeCircuitoConEstructura circuitoInicial) ++
    "-" ++
  (showDeCircuitoConEstructura circuitoFinal) ++ ")"
showDeCircuitoConEstructura (Paralelo cajaEntrada circuitoIzquierdo circuitoDerecho cajaSalida) =
  (showDeCaja cajaEntrada) ++
  "{" ++ (showDeCircuitoConEstructura circuitoIzquierdo) ++ "}" ++
  "{" ++ (showDeCircuitoConEstructura circuitoDerecho) ++ "}" ++
  (showDeCaja cajaSalida)

on  = Bombilla True
off = Bombilla False

cajaOn   = Caja on
cajaOff  = Caja off
cajaNada = Caja Nada

-- Bin a
-- Caja Caja
-- 1: recCircuito
        -- Caja caja    Serie Circuito Circuito y sus subestructuras  Paralelo                                                  - lo que recorremos  
recCircuito :: (Caja -> b) -> (Circuito -> b -> Circuito -> b -> b) ->  (Caja -> Circuito -> b  -> Circuito -> b  -> Caja -> b) -> Circuito -> b
recCircuito casoCaja casoSerie casoParalelo circuito = case circuito of
    Caja caja                                -> casoCaja caja 
    Serie circ1 circ2                        -> casoSerie circ1 (rec circ1) circ2 (rec circ2) 
    Paralelo cajaIni circIzq circDer cajaFin -> casoParalelo cajaIni circIzq (rec circIzq) circDer (rec circDer) cajaFin
  where rec = recCircuito casoCaja casoSerie casoParalelo
-- 2: foldCircuito
foldCircuito :: (Caja -> b) -> (b -> b -> b) ->  (Caja -> b -> b -> Caja -> b) -> Circuito -> b
foldCircuito casoCaja casoSerie casoParalelo = recCircuito casoCaja 
                                               (\_ recCirc1 _ recCirc2 -> casoSerie recCirc1 recCirc2 ) 
                                               (\cajaIni _ recCircIzq _ recCircDer cajaFin -> casoParalelo cajaIni recCircIzq recCircDer cajaFin)

-- 3 invertido

invertido :: Circuito -> Circuito
invertido = foldCircuito Caja (flip Serie) (\cajaIni recCircIzq recCircDer cajaFin -> Paralelo cajaFin recCircDer recCircIzq cajaIni)

-- 4: hayCaminoIluminado

hayCaminoIluminado :: Circuito -> Bool
hayCaminoIluminado = foldCircuito (on ==) (&&) (\cajaIni recCircuitoIzq recCircuitoDer cajaFin -> (cajaIni == on) && (recCircuitoIzq || recCircuitoDer) && (cajaFin == on))

-- 5: cantidadPrendidas

cantidadPrendidas :: Circuito -> Int
cantidadPrendidas = foldCircuito (\x -> if x == on then 1 else 0) (+) (\cajaIni recCircuitoIzq recCircuitoDer cajaFin -> sumarCaja cajaIni + sumarCaja cajaFin + recCircuitoIzq + recCircuitoDer)

sumarCaja :: Caja -> Int
sumarCaja (Bombilla True) = 1
sumarCaja _ = 0

-- 6: cajasDeCircuito

cajasDeCircuito :: Circuito -> [Caja]
cajasDeCircuito = foldCircuito (:[]) (++) (\cajaIni recCircuitoIzq recCircuitoDer cajaFin -> (cajaIni:recCircuitoIzq) ++ (recCircuitoDer++[cajaFin]))

-- 7: esCircuitoProlijo

esCircuitoProlijo :: Circuito -> Bool
esCircuitoProlijo = recCircuito (const True) (\_ recIni cFin recFin -> not (esSerie cFin) && recIni && recFin ) (\_ _ recIzq _ recDer _ -> recIzq && recDer)

esSerie :: Circuito -> Bool
esSerie (Serie _ _) = True
esSerie _ = False

-- 8: circuitoEmprolijado

circuitoEmprolijado = undefined -- TODO: COMPLETAR

-- 9: tienenLaMismaEstructura 

tienenLaMismaEstructura :: Circuito -> Circuito -> Bool
tienenLaMismaEstructura = foldCircuito
  (\_ c2sub -> case c2sub of
                  Caja _ -> True
                  _ -> False) 
  (\recI recD c2sub -> case c2sub of 
                          Serie cI cD -> recI cI && recD cD
                          _ -> False) 
  (\cI recI recD cD c2sub -> case c2sub of 
                                Paralelo caja1 cI cD caja2 -> recI cI && recD cD
                                _ -> False) 


-- 10: subCircuitoMásResistente

subCircuitoMásResistente :: Circuito -> Circuito
--subCircuitoMásResistente c = maxTupla (map (\subc -> (subc, resistenciaCircuito subc)) (subCircuitos c))
subCircuitoMásResistente c = recCircuito Caja (\cIni recIni cFin recFin -> circuitoDentroDeSerieConMasRes) 
                                              (\cajaIni circIzq recIzq circDer recDer cajaFin -> circuitoDentroDeParaleloConMasRes)
  where serie = Serie cIni cFin
        paralelo = Paralelo cajaIni circIzq circDer cajaFin
        circuitoDentroDeSerieConMasRes = head [x | x <- [serie, cIni, cFin], 
                                                    resistenciaCircuito x >= maximum . map resistenciaCircuito [serie, recIni, recFin]]
        circuitoDentroDeParaleloConMasRes = head [x | x <- [paralelo, cajaIni, circIzq, circDer, cajaFin], 
                                                      resistenciaCircuito x >= maximum . map resistenciaCircuito [paralelo, cajaIni, recIzq, recDer, cajaFin]]

--head [x | x <- [serie, cIni, cFin], resistenciaCircuito x >= maximum . map resistenciaCircuito [serie, cIni, cFin]]
--head [x | x <- [1,2,3], x*2 >= maximum . map (*2) [1,2,3] ]
{-- 11: Demostrar: alternado . alternado = id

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

-- TODO: COMPLETAR

Queremos probar:
alternado . alternado = id 

Para probar que son lo mismo, vemos que sean iguales de punto a punto, asi que por extensionalidad funcional alcanza con ver:
∀ c :: circuito. alternado . alternado c = id c

Hacemos inducción sobre c.
P(c) = alternado . alternado c = id c

Caso Caja:
P(Caja a) (a :: Caja) :

alternado . alternado (Caja a) = id (Caja a)
{C} alternado (alternado (Caja a)) = id (Caja a)
{AC} alternado (Caja (cajaAlternada a)) = id (Caja a)
{AC} Caja (cajaAlternada (cajaAlternada a)) = id (Caja a)

Lema de generacion de Caja sobre a. 
  a es Nada o Bombilla b (b :: bool).

a = Nada:
Caja (cajaAlternada (cajaAlternada Nada)) = id (Caja Nada)
{CAN*2} Caja Nada = Caja Nada {I}

a = Bombilla b
Caja (cajaAlternada (cajaAlternada (Bombilla b))) = id (Caja (Bombilla b))
{CAB*2} Caja (Bombilla not(not b)) = Caja Bombilla b {I}

Si probamos que el lema:
∀b :: bool. not . not b = b podriamos utilizarlo
not . not b = b
{C} not (not b) = b

Necesito hacer lema de generación de bools sobre b para poder aplicar not:
b es True o False...

b = True:
not (not True) = True
{NT} not False = True
{NF} True = True

b = False:
not (not False ) = False
{NF} not True = False
{NT} False = False

El lema queda probado, podemos aplicarlo... Lo nombramos {NN}

Caja (Bombilla not(not b)) = Caja Bombilla b
{NN} Caja Bombilla b = Caja Bombilla b

Queda probado el caso base Caja. 
Ahora queremos ver los casos inductivos.

Caso Serie:
∀ c1,c2 :: Circuito. (P(c1) ∧ P(c2) => P(Serie c1 c2))
                      ---------------   --------------
                            HI               TI

P(Serie c1 c2):
alternado . alternado (Serie c1 c2) = id (Serie c1 c2)
{C} alternado (alternado (Serie c1 c2)) = id (Serie c1 c2)
{AS} alternado (Serie (alternado c1) (alternado c2)) = Serie c1 c2 {I}
{AS} Serie (alternado (alternado c1)) (alternado (alternado c2)) = Serie c1 c2
{C} Serie (alternado . alternado c1) (alternado . alternado c2) = Serie c1 c2
            ------------------------   ------------------------
                      HI                        HI

{HI} Serie (id c1) (id c2) = Serie c1 c2
{I*2} Serie c1 c2 = Serie c1 c2

Queda demostrado para circuitos Serie... Nos queda por ver Paralelos

Caso Paralelo:
∀ cIzq,cDer :: Circuito, ∀ cajaIni, cajaFin :: Caja. (P(cajaIni) ∧ P(cIzq) ∧ p(cDer) ∧ p(cajaFin) => P(Paralelo cajaIni cIzq cDer cajaFin))
                                                      ------------------------------------------      --------------------------------------
                                                                        HI                                            TI

P(Paralelo cajaIni cIzq cDer cajaFin)):
alternado . alternado (Paralelo cajaIni cIzq cDer cajaFin) = id (Paralelo cajaIni cIzq cDer cajaFin)
{C} alternado (alternado (Paralelo cajaIni cIzq cDer cajaFin)) = Paralelo cajaIni cIzq cDer cajaFin {I}
{AP} alternado (Paralelo (cajaAlternada cajaIni) (alternado cIzq) (alternado cDer) (cajaAlternada cajaFin)) = Paralelo cajaIni cIzq cDer cajaFin
{AP} Paralelo cajaAlternada (cajaAlternada cajaIni) alternado (alternado cIzq) alternado (alternado cDer) cajaAlternada (cajaAlternada cajaFin) = Paralelo cajaIni cIzq cDer cajaFin                                                          
{C} Paralelo cajaAlternada (cajaAlternada cajaIni) (alternado . alternado cIzq) (alternado . alternado cDer) cajaAlternada (cajaAlternada cajaFin) = ...
{HI} Paralelo cajaAlternada (cajaAlternada cajaIni) cIzq cDer cajaAlternada (cajaAlternada cajaFin) = ...





Paralelo Caja Circuito Circuito Caja

alternado :: Circuito -> Circuito
{AC} alternado (Caja caja) = Caja (cajaAlternada caja)
{AS} alternado (Serie ci cf) = Serie (alternado ci) (alternado cf)
{AP} alternado (Paralelo ce ci cd cs) =
       Paralelo (cajaAlternada ce) (alternado ci) (alternado cd) (cajaAlternada cs)

--}
