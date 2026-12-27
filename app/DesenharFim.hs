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
import Tarefa6

-- | Explica porque é que o jogo acabou: falta de vida ou de combustível
causaDoFim :: Jogo -> String
causaDoFim jogo
    | semVida(escavadoraJogo jogo)= "Sem Vida" 
    | otherwise = "Sem Combustivel"

-- | Desenha o ecrã de fim do jogo, com a causa, a pontuação e as teclas
desenhaFim :: Creditos -> Jogo -> Picture
desenhaFim vendido jogo =
  Pictures  
  [ Translate (-260) 180
    $ Scale 0.45 0.45
    $ Color corTitulo
    $ Text "FIM DO JOGO",
    Translate (-260) 60
    $ Scale 0.22 0.22
    $ Color corNormal
    $ Text (causaDoFim jogo),
    Translate (-260) 0
    $ Scale 0.22 0.22
    $ Color corNormal
    $ Text ("Pontuacao: " ++ show (pontuacao vendido jogo)),
    Translate (-260) (-120)
    $ Scale 0.16 0.16
    $ Color corSelecionada
    $ Text "Enter: jogar de novo | M: menu"]