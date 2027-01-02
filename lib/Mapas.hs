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
  | l <= 6  = if even n then Bronze else Prata
  | l <= 8  = if even n then Prata else Ouro
  | otherwise = if even n then Platina else Diamante