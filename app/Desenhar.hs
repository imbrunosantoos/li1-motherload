{-|
Module      : Desenhar
Description : Desenho do jogo.
Copyright   : Adriano Alejandro Pino Ferreira <a110205@alunos.uminho.pt>
              Bruno Ribeiro Souza Santos <a113332@alunos.uminho.pt>

Módulo para desenhar o ecrã ativo no Gloss.
-}
module Desenhar where

import Graphics.Gloss

import DesenharMenu (desenhaInstrucoes, desenhaMenu)
import Motherload
import DesenharJogo
import DesenharFim
import DesenharLoja
import DesenharHUD

-- | Função que desenha o estado atual da aplicação no Gloss.
desenha :: Motherload -> Picture
desenha ml = case ecraAtual ml of
  EcraMenu       -> desenhaMenu ml
  EcraJogo       -> Pictures [desenhaJogo (jogoAtual ml), desenhaHUD (jogoAtual ml)]
  EcraInstrucoes -> desenhaInstrucoes 
  EcraFim        -> desenhaFim (vendidoTotal ml) (jogoAtual ml)
  EcraLoja       -> desenhaLoja (jogoAtual ml)
