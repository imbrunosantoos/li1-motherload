{-|
Module      : Mapas
Description : Geração de mapas aleatórios.
Copyright   : Adriano Alejandro Pino Ferreira <a110205@alunos.uminho.pt>
              Bruno Ribeiro Souza Santos <a113332@alunos.uminho.pt>

Funções para gerar mapas aleatórios, com minérios mais valiosos a maior profundidade.
-}
module Mapas where

import Labs2026

-- | Minério de uma linha: quanto mais fundo, mais valioso. O número escolhe um de dois.
minerioDaLinha :: Int -> Int -> TipoMinerio
minerioDaLinha l n
  | l <= 3    = if even n then Ferro else Bronze
  | l <= 6    = if even n then Bronze else Prata
  | l <= 8    = if even n then Prata else Ouro
  | otherwise = if even n then Platina else Diamante

-- | Bloco de uma linha a partir de um número de 0 a 99: a terra é o mais provável.
blocoAleatorio :: Int -> Int -> Bloco
blocoAleatorio l n
  | n < 8             = Rocha
  | n >= 8 && n < 12  = Lava
  | n >= 11 && n < 40 = Minerio (minerioDaLinha l n)
  | otherwise         = Terra

-- | Linhas de 13 blocos a partir de uma lista de números, começando na linha dada.
linhasMapa :: Int -> [Int] -> Mapa
linhasMapa _ [] = []
linhasMapa l n = map (blocoAleatorio l) (take 13 n) : linhasMapa (l + 1) (drop 13 n )

-- | Mapa aleatório de 11 linhas e 13 colunas: a mesma semente dá sempre o mesmo mapa.
geraMapa :: Semente -> Mapa
geraMapa s = superficie : linhasMapa 1 numeros
  where
    superficie = replicate 13 Ar
    numeros    = [ mod x 100 | x <- geraAleatorios s (10*13) ]