{-|
Module      : Tarefa6
Description : Bot que joga automaticamente.
Copyright   : Adriano Alejandro Pino Ferreira <a110205@alunos.uminho.pt>
              Bruno Ribeiro Souza Santos <a113332@alunos.uminho.pt>

Módulo para a realização da Tarefa 6 de LI1\/LP1 em 2026\/27.
-}
module Tarefa6 where

import Labs2026
import Tarefa2
import Tarefa3
import Tarefa0_2026

{-| Função principal da Tarefa 6. Dado um número máximo de jogadas e um estado de jogo, devolve a
sequência de jogadas a efetuar a partir desse estado.

A lista pode ter menos jogadas do que o máximo; as jogadas para além do máximo são ignoradas.
-}
bot :: Int -> Jogo -> [Jogada]
bot i j = sobe ++ repetePocos (i - length sobe) naSuperficie
  where   
    linha = fst (posicaoEscavadora (escavadoraJogo j))
    sobe = replicate linha (Move Cima)
    (_, naSuperficie) = simula sobe 0 j 

-- | Estado do jogo depois de fazer uma jogada e avançar o tempo um tick.
proximoEstado :: Jogada -> Jogo -> Jogo
proximoEstado jogada jogo
  | perdeuJogo jogo = jogo
  | otherwise = avancaTempo (efetuaJogada jogada jogo)

-- | Créditos que uma jogada rende: o valor da carga, se vender na Refinaria, ou 0.
valorVendido :: Jogada -> Jogo -> Creditos
valorVendido Vende jogo
  | estaEm Refinaria jogo && not(perdeuJogo jogo) = valorCarga (escavadoraJogo jogo) 
  | otherwise  = 0
valorVendido _ _ = 0

-- | Pontuação de um jogo: o valor já vendido, a carga, a vida e os créditos.
pontuacao :: Creditos -> Jogo -> Int
pontuacao vendido jogo = vendido + vidaEscavadora (escavadoraJogo jogo) +
                         valorCarga (escavadoraJogo jogo) + creditosJogo jogo

-- | Aplica uma lista de jogadas e devolve o valor vendido e o jogo final.
simula :: [Jogada] -> Creditos -> Jogo -> (Creditos, Jogo)
simula [] vendido jogo     = (vendido, jogo)
simula (x:xs) vendido jogo = simula xs (vendido + valorVendido x jogo) (proximoEstado x jogo)

-- | Jogadas para andar de uma coluna até outra, pela superfície.
andaAte :: Int -> Int -> [Jogada]
andaAte origem destino
  | destino > origem  = replicate (destino - origem) (Move Direita)
  | otherwise = replicate (origem - destino) (Move Esquerda)

-- | Coluna do primeiro edifício do tipo dado.
colunaDe :: TipoEdificio -> [Edificio] -> Int
colunaDe _ [] = 0
colunaDe tipo (e:es)
  | tipo == (tipoEdificio e) =  snd (posicaoEdificio e)
  | otherwise = colunaDe tipo es

-- | Plano de um poço: ir à coluna, descer, subir, voltar à Refinaria e vender.
planoPoco :: Jogo -> (Int, Int) -> [Jogada]
planoPoco jogo (c, p) =
  andaAte atual c ++ replicate p (Move Baixo) ++ replicate p (Move Cima) ++ andaAte c refinaria ++ [Vende]
  where
    atual     = snd (posicaoEscavadora (escavadoraJogo jogo))
    refinaria = colunaDe Refinaria (edificiosJogo jogo) 

-- | Todos os poços possíveis: um plano por cada coluna e profundidade.
planos :: Jogo -> [[Jogada]]
planos jogo = [ planoPoco jogo (c, p) | c <- [0 .. colunas - 1], p <- [1 .. linhas - 1] ]
  where
    linhas  = length (mapaJogo jogo)
    colunas = length (head (mapaJogo jogo))

-- | Pontos que um plano ganha por jogada, ou 0 se não acabar na Refinaria.
ganhoPlano :: Jogo -> [Jogada] -> Float
ganhoPlano jogo plano
  | estaEm Refinaria final = fromIntegral ( (pontuacao vendido final) - (pontuacao (creditosJogo jogo) jogo) )  / fromIntegral (length plano)
  | otherwise = 0
  where
    (vendido, final) = simula plano (creditosJogo jogo) jogo

-- | O par com a maior nota, ou nota 0 e plano vazio se nenhuma for positiva.
maiorNota :: [(Float, [Jogada])] -> (Float, [Jogada])
maiorNota [] = (0, [])
maiorNota ((nota, plano):resto)
  | nota > notaR       = (nota, plano)
  | otherwise = (notaR, planoR)
  where
    (notaR, planoR) = maiorNota resto

-- | O plano que ganha mais por jogada, ou a lista vazia se nenhum ganhar.
melhorPlano :: Jogo -> [[Jogada]] -> [Jogada]
melhorPlano jogo ps = snd (maiorNota [ (ganhoPlano jogo p, p) | p <- ps ])

-- | Repete o melhor poço enquanto houver jogadas e algum der ganho.
repetePocos :: Int -> Jogo -> [Jogada]
repetePocos n jogo
  | null melhor = [] -- verifica se está vazia
  | otherwise = melhor ++ repetePocos (n - length melhor) final
  where
    cabem      = [ p | p <- planos jogo, length p <= n]
    melhor     = melhorPlano jogo cabem
    (_, final) = simula melhor 0 jogo