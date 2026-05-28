module Library where
import PdePreludat

doble :: Number -> Number
doble numero = numero + numero

data Paquete = UnPaquete {
    nombre :: String,
    peso :: Number,
    nivelDelicadeza :: Number,
    esUrgente :: Bool
} deriving Show

peluche :: Paquete
peluche = UnPaquete {
    nombre = "Ket",
    peso = 1,
    nivelDelicadeza = 3,
    esUrgente = True
} 

pintura :: Paquete
pintura = UnPaquete {
    nombre = "Ursula",
    peso = 4,
    nivelDelicadeza = 9,
    esUrgente = False
}

torta :: Paquete 
torta = UnPaquete {
    nombre = "Osono",
    peso = 2,
    nivelDelicadeza = 6,
    esUrgente = False
}

type Vuelo = [Paquete]

cualPuedeLlevar :: Vuelo -> Number -> [Paquete]
cualPuedeLlevar paquete nivel = filter (esProtegible nivel) paquete 

esProtegible :: Number -> Paquete -> Bool
esProtegible nivelMagia paquete = nivelDelicadeza  paquete < nivelMagia 

data Clima = Lluvia | Nevado | Soleado deriving (Show)

recargo :: Clima -> Number -> Paquete -> Number
recargo clima nivelMagia paquete = peso paquete * nivelMagia + factorClimatico clima 

factorClimatico :: Clima -> Number
factorClimatico Lluvia = 30
factorClimatico Nevado = 50
factorClimatico Soleado = 0

paqueteConNombrePar :: Paquete -> Bool
paqueteConNombrePar  = even.length.nombre

esAfortunado :: Vuelo -> Bool
esAfortunado paquete = all paqueteConNombrePar paquete

sonAccesibles :: [Paquete] -> [Paquete]
sonAccesibles paquete = filter esAccesible paquete 

esAccesible :: Paquete -> Bool
esAccesible = (<50).recargo Lluvia 10

sonDificilesDeManiobrar :: Vuelo -> [Paquete]
sonDificilesDeManiobrar vuelo = filter dificilDeManiobrar vuelo

dificilDeManiobrar :: Paquete -> Bool
dificilDeManiobrar paquete = peso paquete > nivelDelicadeza paquete /2

type Hechizo = Paquete -> Paquete

alivianar :: Hechizo
alivianar paquete = modificarPesoSiPuede (-2) paquete

modificarPesoSiPuede :: Number -> Paquete -> Paquete
modificarPesoSiPuede cantidad paquete = paquete {
    peso = max 0 (pesoModificado paquete cantidad)
}

pesoModificado :: Paquete -> Number -> Number
pesoModificado paquete cantidad = peso paquete + cantidad

reforzar :: Number -> Hechizo
reforzar cantidad paquete = paquete {
    nivelDelicadeza = nivelDelicadeza paquete - cantidad
}

hechizoDePaciencia :: Hechizo
hechizoDePaciencia paquete = paquete {esUrgente = False}

type Catalogo = [Hechizo]

catalogoDeKiki :: Catalogo
catalogoDeKiki = [alivianar, hechizoDePaciencia]

catalogoPotente :: Catalogo
catalogoPotente = [alivianar, reforzar 3, reforzar 10]

simularLosHechizos :: Paquete -> Catalogo -> [Paquete]
simularLosHechizos paquete catalogo = map ($ paquete) catalogo