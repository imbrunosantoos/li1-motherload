{-|
Module      : DesenharLoja
Description : Desenho da loja da Oficina.
Copyright   : Adriano Alejandro Pino Ferreira <a110205@alunos.uminho.pt>
              Bruno Ribeiro Souza Santos <a113332@alunos.uminho.pt>

Funções para desenhar a loja da Oficina no Gloss.
-}
module DesenharLoja where

import Labs2026
import Graphics.Gloss
import Motherload
import Tarefa2

textoMelhoria :: Melhoria -> String
textoMelhoria (Broca n)     = "Broca Nivel " ++ show n -- show transforma o número 2 em "2".
textoMelhoria (Vida v)      = "Vida Maxima " ++ show v
textoMelhoria (Deposito d)  = "Deposito de " ++ show d
textoMelhoria (Carga c)     = "Carga Ate " ++ show c
textoMelhoria (Dinamites d) = "Mais " ++ show d ++ " Dinamites"

corItem :: Jogo -> (Creditos, Melhoria) -> Color
corItem jogo (preco, melhoria)
    | creditosJogo jogo >= preco && eMelhoria (melhoria) (escavadoraJogo jogo) = corSelecionada 
    | otherwise = greyN 0.5
