{-|
Module      : Eventos
Description : Reação ao teclado e ao rato.
Copyright   : Adriano Alejandro Pino Ferreira <a110205@alunos.uminho.pt>
              Bruno Ribeiro Souza Santos <a113332@alunos.uminho.pt>

Módulo para alterar o estado do jogo no Gloss quando o jogador carrega numa tecla ou mexe o rato.
-}
module Eventos where

import Graphics.Gloss.Interface.Pure.Game
import Labs2026
import Motherload
import Tarefa0_2026
import Tarefa2
import Data.Char 

-- | Avança de forma circular para a opção seguinte do menu.
proximaOpcao :: OpcaoMenu -> OpcaoMenu
proximaOpcao OpcaoJogar      = OpcaoInstrucoes
proximaOpcao OpcaoInstrucoes = OpcaoJogar

-- | Retrocede de forma circular para a opção anterior do menu.
anteriorOpcao :: OpcaoMenu -> OpcaoMenu
anteriorOpcao OpcaoJogar      = OpcaoInstrucoes
anteriorOpcao OpcaoInstrucoes = OpcaoJogar

-- | Traduz uma tecla do Gloss na direção da escavadora correspondente
teclaParaDirecao :: Key -> Maybe Direcao
teclaParaDirecao (SpecialKey KeyUp)    = Just Cima
teclaParaDirecao (SpecialKey KeyDown)  = Just Baixo
teclaParaDirecao (SpecialKey KeyLeft)  = Just Esquerda
teclaParaDirecao (SpecialKey KeyRight) = Just Direita
teclaParaDirecao (Char c)
                | c == 'w' || c == 'W' = Just Cima
                | c == 'a' || c == 'A' = Just Esquerda
                | c == 's' || c == 'S' = Just Baixo
                | c == 'd' || c == 'D' = Just Direita
teclaParaDirecao _ = Nothing

-- | A jogada do edifício onde está a escavadora-Vende na Refinaria,Abastece no Posto e outro local- nothing.
jogadaDoEdificio :: Jogo -> Maybe Jogada
jogadaDoEdificio jogo = case edificioEm (posicaoEscavadora (escavadoraJogo jogo)) (jogo) of
  Just Refinaria -> Just Vende
  Just Posto     -> Just Abastece
  _              -> Nothing

-- | Confirma a opção selecionada no menu e muda para o ecrã correspondente.
confirmarOpcaoMenu :: Motherload -> Motherload
confirmarOpcaoMenu ml = case opcaoSelecionada ml of
  OpcaoJogar      -> ml { ecraAtual = EcraJogo }
  OpcaoInstrucoes -> ml { ecraAtual = EcraInstrucoes }

-- | Trata os eventos quando a aplicação está no menu inicial.
reageEventoMenu :: Event -> Motherload -> Motherload
reageEventoMenu (EventKey (SpecialKey KeyUp) Down _ _) ml =
  ml { opcaoSelecionada = anteriorOpcao (opcaoSelecionada ml) }
reageEventoMenu (EventKey (SpecialKey KeyDown) Down _ _) ml =
  ml { opcaoSelecionada = proximaOpcao (opcaoSelecionada ml) }
reageEventoMenu (EventKey (SpecialKey KeyEnter) Down _ _) ml =
  confirmarOpcaoMenu ml
reageEventoMenu _ ml = ml

-- | Trata os eventos no ecrã de jogo 
-- as setas e o WASD escolhem a direção, o espaço larga uma dinamite , a tecla E usa o edifício e a tecla M volta ao menu.
reageEventoJogo :: Event -> Motherload -> Motherload
reageEventoJogo (EventKey (Char c) Down _ _) ml
  | c == 'm' || c == 'M' = ml { ecraAtual      = EcraMenu, 
                                direcaoPremida = Nothing }
  | (c == 'e' || c == 'E') && estaEm  Oficina (jogoAtual ml) = ml { ecraAtual      = EcraLoja,
                                                                  direcaoPremida = Nothing }
  | c == 'e' || c == 'E' = ml { jogadaPendente = jogadaDoEdificio (jogoAtual ml)}
reageEventoJogo (EventKey tecla Down _ _) ml
  | teclaParaDirecao tecla /= Nothing = ml { direcaoPremida = teclaParaDirecao tecla }
reageEventoJogo (EventKey tecla Up _ _) ml
  | teclaParaDirecao tecla == direcaoPremida ml = ml { direcaoPremida = Nothing } -- se não tiver pressionado, volta ao estado normal.
reageEventoJogo (EventKey (SpecialKey KeySpace) Down _ _) ml = ml { jogadaPendente = Just LargaDinamite }
reageEventoJogo _ ml = ml

-- | Trata os eventos no ecrã de instruções (permite voltar ao menu com @m@ ou @M@).
reageEventoInstrucoes :: Event -> Motherload -> Motherload
reageEventoInstrucoes (EventKey (Char c) Down _ _) ml
  | c == 'm' || c == 'M' = ml { ecraAtual = EcraMenu }
reageEventoInstrucoes _ ml = ml

-- | Trata os eventos no ecrã de fim: Enter começa um jogo novo e M volta ao menu.
reageEventoFim :: Event -> Motherload -> Motherload
reageEventoFim (EventKey (SpecialKey KeyEnter) Down _ _) _ = estadoInicial { ecraAtual = EcraJogo}
reageEventoFim (EventKey (Char c) Down _ _) _
  | c == 'm' || c == 'M' = estadoInicial { ecraAtual = EcraMenu } 
reageEventoFim _ ml = ml

-- | Traduz uma tecla da loja na jogada correspondente: comprar um item ou reparar.
teclaParaCompra :: Char -> Maybe Jogada
teclaParaCompra c
  | c == 'r' || c == 'R' = Just Repara
  | c >= '1' && c <= '9' = Just (Compra ( (digitToInt c) - 1))
  | otherwise = Nothing

-- | Trata os eventos na loja: 1 a 9 compram, R repara e E volta ao jogo.
reageEventoLoja :: Event -> Motherload -> Motherload
reageEventoLoja (EventKey (Char c) Down _ _ ) ml
  | (c == 'e' || c == 'E') && estaEm Oficina (jogoAtual ml) = ml {ecraAtual = EcraJogo}
  | otherwise = case teclaParaCompra c of
      Nothing -> ml
      Just j -> ml {jogoAtual = efetuaJogada j (jogoAtual ml)}
reageEventoLoja _ ml = ml

-- | Função que altera o estado do jogo no Gloss.
reageEventos :: Event -> Motherload -> Motherload
reageEventos ev ml = case ecraAtual ml of
  EcraMenu       -> reageEventoMenu ev ml
  EcraJogo       -> reageEventoJogo ev ml
  EcraInstrucoes -> reageEventoInstrucoes ev ml
  EcraFim        -> reageEventoFim ev ml
  EcraLoja       -> reageEventoLoja ev ml 
