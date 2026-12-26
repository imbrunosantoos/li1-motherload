{-|
Module      : DesenharHUD
Description : Desenho do painel com o estado da escavadora.
Copyright   : Adriano Alejandro Pino Ferreira <a110205@alunos.uminho.pt>
              Bruno Ribeiro Souza Santos <a113332@alunos.uminho.pt>

Funções para desenhar, durante o jogo, a vida, o combustível, a carga, as dinamites e os créditos.
-}
module DesenharHUD where

import Labs2026
import Tarefa0_2026
import Graphics.Gloss
import Motherload

-- | Altura no ecrã de uma linha do painel, a contar do 0.
alturaLinha :: Int -> Float
alturaLinha i = 320 - (fromIntegral i * 35)

-- | Textos do painel, um por linha: vida, combustível, carga, dinamites e créditos.
textosHUD :: Jogo -> [String]
textosHUD jogo =
  [ "Vida: " ++ show (vidaEscavadora esc) ++ "/" ++ show (vidaMaximaEscavadora esc)
  , "Combustivel: " ++ show (combustivelEscavadora esc) ++ "/" ++ show (depositoEscavadora esc)
  , "Carga: " ++ show (pesoCarga esc) ++ "/" ++ show (capacidadeEscavadora esc)
  , "Dinamites: " ++ show (dinamitesEscavadora esc)
  , "Creditos: " ++ show (creditosJogo jogo)
  ]
  where
    esc = escavadoraJogo jogo

-- | Desenha um texto do painel na sua linha.
desenhaLinha :: Int -> String -> Picture
desenhaLinha i texto =
  Translate (-620) (alturaLinha i)
    $ Scale 0.14 0.14
    $ Color corNormal
    $ Text texto

-- | Desenha o painel do jogo: vida, combustível, carga, dinamites e créditos.
desenhaHUD :: Jogo -> Picture
desenhaHUD jogo = Pictures [ desenhaLinha i texto| (i, texto) <- zip [0..] (textosHUD jogo) ]