{-|
Module      : Tempo
Description : Passagem do tempo no Gloss.
Copyright   : Adriano Alejandro Pino Ferreira <a110205@alunos.uminho.pt>
              Bruno Ribeiro Souza Santos <a113332@alunos.uminho.pt>

Módulo para alterar o estado do jogo com a passagem do tempo.
-}
module Tempo where

import Motherload
import Labs2026
import Tarefa2
import Tarefa3
import Tarefa6

-- | Tempo em segundos.
type Segundos = Float

-- | Função que avança o tempo no estado do jogo no Gloss.
--  é chamada 60 vezes por segundo, com os segundos
-- que passaram desde a chamada anterior
-- fora do ecrã do jogo não faz nada, no jogo , junta esse tempo ao tempoAcumulado e, quando
-- ele chega a duracaoTick, faz um tick e tira ao tempo acumulado
-- o que sobra passa para o tick seguinte, para o jogo não atrasar
reageTempo :: Segundos -> Motherload -> Motherload
reageTempo dt ml 
        | ecraAtual (ml) /= EcraJogo = ml
        |(tempoAcumulado ml + dt) < duracaoTick = ml {tempoAcumulado = tempoAcumulado(ml) + dt}
        | otherwise = (fazTick ml) {tempoAcumulado = tempoAcumulado(ml) + dt - duracaoTick} 

-- | A jogada a aplicar neste tick, por ordem de prioridade
-- a 'jogadaPendente', se houver (uma ação de uma só vez, como 'LargaDinamite')
-- senão, um 'Move' na 'direcaoPremida', se houver uma seta carregada
-- ou 'Parado', que desliga os propulsores
jogadaDoTick :: Motherload -> Jogada
jogadaDoTick ml = case jogadaPendente(ml) of
    Just j -> j
    Nothing -> case direcaoPremida(ml) of
        Just d -> Move d
        Nothing -> Parado

-- | Avança o jogo um tick
fazTick :: Motherload -> Motherload
fazTick ml = ml {jogoAtual = novo,
                vendidoTotal = vendidoTotal ml + valorVendido (jogadaDoTick ml) (jogoAtual ml),
                jogadaPendente = Nothing,
                ecraAtual = ecraDepoisDoTick novo}
   where
        novo = avancaTempo (efetuaJogada (jogadaDoTick ml) (jogoAtual ml))

-- | Ecrã a mostrar depois de um tick: o de fim, se o jogo acabou, ou o de jogo.
ecraDepoisDoTick :: Jogo -> Ecra
ecraDepoisDoTick jogo = if perdeuJogo jogo then EcraFim  else EcraJogo

