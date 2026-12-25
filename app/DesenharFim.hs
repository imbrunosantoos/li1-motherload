{-|
Module      : DesenharFim
Description : Desenho do ecrã de fim do jogo.
Copyright   : Adriano Alejandro Pino Ferreira <a110205@alunos.uminho.pt>
              Bruno Ribeiro Souza Santos <a113332@alunos.uminho.pt>

Funções para desenhar o ecrã de fim do jogo no Gloss.
-}
module DesenharFim where

import Labs2026
import Tarefa3
import Graphics.Gloss
import Motherload

-- | Explica porque é que o jogo acabou: falta de vida ou de combustível
causaDoFim :: Jogo -> String
causaDoFim jogo
    | semVida(escavadoraJogo jogo)= "Sem Vida" 
    | otherwise = "Sem Combustivel"
    