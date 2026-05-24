module Lib where
someFunc :: IO ()
someFunc = putStrLn "someFunc"


--PARTE A

--Definiendo estructuras

type Truco = Plato -> Plato

data Ingrediente = Ingrediente{
    nombreIngrediente :: String,
    cantidad :: Int
} deriving Show


data Plato = Plato {
    dificultad :: Int,
    componentes :: [Ingrediente]
} deriving Show

data Participante = Participante {
    nombreParticipante :: String,
    trucosCocina :: [Truco],
    platoEspecialidad :: Plato
} 



--Definiendo trucos
agregarIngrediente :: Plato -> Ingrediente -> Plato
agregarIngrediente unPlato unIngrediente = unPlato{
    componentes = unIngrediente : componentes unPlato
}

endulzar :: Int -> Plato -> Plato
endulzar cantidadAzucar unPlato = agregarIngrediente unPlato (Ingrediente "Azucar" cantidadAzucar)

salar :: Int -> Plato -> Plato
salar cantidadSal unPlato = agregarIngrediente unPlato (Ingrediente "Sal" cantidadSal)

darSabor :: Int -> Int -> Plato -> Plato
darSabor cantidadSal cantidadAzucar = endulzar cantidadAzucar . salar cantidadSal

duplicarPorcion :: Plato -> Plato
duplicarPorcion unPlato = unPlato{
    componentes = map (\ingrediente -> ingrediente { cantidad = cantidad ingrediente * 2}) (componentes unPlato)
}

modificarPlato :: Plato -> Plato
modificarPlato unPlato = unPlato{
    dificultad = 5,
    componentes = filter (\ingrediente -> (cantidad ingrediente) < 10 ) (componentes unPlato)
}

simplificar :: Plato -> Plato
simplificar unPlato
    | esComplejo unPlato = modificarPlato unPlato
    | otherwise = unPlato

esComplejo :: Plato -> Bool
esComplejo unPlato = length (componentes unPlato) > 5 && (dificultad unPlato) > 7

esVegano :: Plato -> Bool
esVegano unPlato = ingredientesCumplenRequisito unPlato (esIngredienteAnimal)


--PREGUNTAR si esta función es innecesariamente rebuscada: yo solamente queria usar composición pero con los || no se puede asi que medio me lo rebsuqué
esIngredienteAnimal :: Ingrediente -> Bool
esIngredienteAnimal ingrediente = (\x -> ingredientePresente "Carne" x || ingredientePresente "Huevos" x || ingredientePresente "Alimento Lácteo" x) $ ingrediente

esSinTacc :: Plato -> Bool
esSinTacc unPlato = ingredientesCumplenRequisito unPlato (ingredientePresente "Harina")

ingredientesCumplenRequisito :: Plato -> (Ingrediente -> Bool) -> Bool
ingredientesCumplenRequisito unPlato requisito = not (any requisito (componentes unPlato))

ingredientePresente :: String -> Ingrediente -> Bool
ingredientePresente unNombreIngrediente ingrediente = nombreIngrediente ingrediente == unNombreIngrediente

noAptoHipertension :: Plato -> Bool
noAptoHipertension unPlato = not (ingredientesCumplenRequisito unPlato (\ingrediente -> ingredientePresente "Sal" ingrediente && cantidad ingrediente > 2))





--PARTE B

platoPepe :: Plato
platoPepe = Plato{
    dificultad = 8,
    componentes =
        [ Ingrediente "Sal" 3
        , Ingrediente "Carne" 100
        , Ingrediente "Harina" 50
        , Ingrediente "Queso" 20
        , Ingrediente "Tomate" 15
        ]
}

pepeRonccino :: Participante
pepeRonccino = Participante{
    nombreParticipante = "Pepe Ronccino",
    trucosCocina = [ darSabor 2 5, simplificar, duplicarPorcion],
    platoEspecialidad = platoPepe
}






--PARTE C

cocinar :: Participante -> Plato
cocinar participante = foldl (\plato truco -> truco plato) (platoEspecialidad participante) (trucosCocina participante)

esMejorQue :: Plato -> Plato -> Bool
esMejorQue plato1 plato2 = compararDificultad plato1 plato2 && compararSumaPesosComponentes plato2 plato1

compararDificultad :: Plato -> Plato -> Bool
compararDificultad plato1 plato2 = dificultad plato1 > dificultad plato2

compararSumaPesosComponentes :: Plato -> Plato -> Bool
compararSumaPesosComponentes plato1 plato2 = (obtenerSumaPesosComponentes (componentes plato1)) > (obtenerSumaPesosComponentes (componentes plato2)) 

obtenerSumaPesosComponentes :: [Ingrediente] -> Int
obtenerSumaPesosComponentes = sum . map cantidad

--no entendí si en este ejercicio hay que comparar los platos estrella con la función es mejorQue(estoy haciendo eso)

participanteMejorQue :: Participante -> Participante -> Bool
participanteMejorQue p1 p2 = esMejorQue (cocinar p1) (cocinar p2)

mejorParticipante :: Participante -> Participante -> Participante
mejorParticipante p1 p2
    | participanteMejorQue p1 p2 = p1
    | otherwise = p2
    
participanteEstrella :: [Participante] -> Participante
participanteEstrella [] = error "No hay participantes"
participanteEstrella participantes = foldr1 mejorParticipante participantes




--PARTE D

componentesInfinitos :: [Ingrediente]
componentesInfinitos = map (\n -> Ingrediente ("Ingrediente " ++ show n) n) [1..]

platinum :: Plato
platinum = Plato{
    dificultad = 10,
    componentes = componentesInfinitos
}




--RESPONDO LAS PREGUNTAS EN EL README