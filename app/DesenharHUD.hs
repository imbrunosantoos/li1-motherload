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
    