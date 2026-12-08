{-|
Module      : Main
Description : Testes e feedback da Tarefa 6.
Copyright   : Adriano Alejandro Pino Ferreira <a110205@alunos.uminho.pt>
              Bruno Ribeiro Souza Santos <a113332@alunos.uminho.pt>

Os testes da Tarefa 6. Correr com @cabal run t6-feedback@: corre o 'bot' sobre cada teste e abre a
página de feedback, onde se pode ver o bot a jogar e a pontuação que obteve.
-}
module Main (main) where

import Labs2026
import Magic
import Tarefa6

-- | Os testes da Tarefa 6: o número máximo de jogadas e o jogo inicial.
testesTarefa6 :: [(Int, Jogo)]
testesTarefa6 = []

-- | Corre os testes e abre a página de feedback. Não alterar.
main :: IO ()
main = do
  resultados <- mapM (\(i, j) -> runTestLimite 5 (take i (bot i j))) testesTarefa6
  runFeedback (T6 testesTarefa6 resultados)
