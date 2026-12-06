{-|
Module      : DesenharJogo
Description : Desenho do estado de jogo.
Copyright   : Adriano Alejandro Pino Ferreira <a110205@alunos.uminho.pt>
              Bruno Ribeiro Souza Santos <a113332@alunos.uminho.pt>

Funções para desenhar o estado de jogo no Gloss: o mapa, a escavadora, os edifícios e os objetos.
-}
module DesenharJogo where

import Graphics.Gloss
import Labs2026
import Motherload 
import Tarefa0_geral

-- | Cor de cada tipo de bloco no mapa. Todos os minérios têm a mesma cor
corBloco :: Bloco -> Color
corBloco Ar          = azure
corBloco Terra       = makeColorI 139 69 19 255
corBloco Rocha       = greyN 0.5
corBloco (Minerio _) = yellow
corBloco Lava        = orange 

-- | Desenha um bloco como um quadrado de lado 'tamanhoBloco', pintado com a cor do 'corBloco' e centrado na origem
desenhaBloco :: Bloco -> Picture
desenhaBloco bloco = color (corBloco bloco) (rectangleSolid tamanhoBloco tamanhoBloco)

-- | Converte a posição de um bloco na matriz (linha, coluna) no ponto do ecrã onde fica o seu centro
-- O mapa fica centrado na janela, e a linha 0 fica em cima, porque no Gloss o y cresce para cima
posicaoParaPonto :: Dimensao -> Posicao -> Point
posicaoParaPonto (linhas, colunas) (l, c) = (x, y)
  where
    x = (fromIntegral c - (fromIntegral colunas - 1) / 2) * tamanhoBloco
    y = ((fromIntegral linhas - 1) / 2 - fromIntegral l) * tamanhoBloco

-- | Desenha um bloco no ponto do ecrã que corresponde a sua posição no mapa
desenhaBlocoNaPosicao :: Dimensao -> Posicao -> Bloco -> Picture
desenhaBlocoNaPosicao dimensao pos bloco = translate x y (desenhaBloco bloco)
  where
    (x, y) = posicaoParaPonto dimensao pos

-- | Desenha o mapa todo, com cada bloco no seu sítio, centrado na janela
desenhaMapa :: Mapa -> Picture
desenhaMapa mapa =
  pictures [ desenhaBlocoNaPosicao dimensao (l, c) bloco
           | (l, linha) <- zip [0 ..] mapa, (c, bloco) <- zip [0 ..] linha]
  where
    dimensao = dimensaoMatriz mapa

-- | Move uma imagem para o ponto do ecrã que corresponde a uma posição do mapa.
colocaNaPosicao :: Dimensao -> Posicao -> Picture -> Picture
colocaNaPosicao dimensao pos imagem = translate x y imagem
  where
    (x, y) = posicaoParaPonto dimensao pos

-- | Desenha a escavadora como um quadrado vermelho, um pouco mais pequeno do que um bloco.
desenhaEscavadora :: Dimensao -> Escavadora -> Picture
desenhaEscavadora dimensao esc =
  colocaNaPosicao dimensao (posicaoEscavadora esc) quadrado
  where
    lado = tamanhoBloco * 0.8
    quadrado = color red (rectangleSolid lado lado)

-- | Cor de cada tipo de edifício.
corEdificio :: TipoEdificio -> Color
corEdificio Posto     = green
corEdificio Refinaria = violet
corEdificio Oficina   = cyan

-- | Desenha um edifício como um quadrado com a cor do seu tipo.
desenhaEdificio :: Dimensao -> Edificio -> Picture
desenhaEdificio dimensao ed =
  colocaNaPosicao dimensao (posicaoEdificio ed) quadrado
  where
    quadrado = color (corEdificio (tipoEdificio ed)) (rectangleSolid tamanhoBloco tamanhoBloco)


-- | Desenha uma dinamite como um pequeno círculo preto.
desenhaObjeto :: Dimensao -> Objeto -> Picture
desenhaObjeto dimensao obj =
  colocaNaPosicao dimensao (posicaoDinamite obj) bola
  where
    bola = color black (circleSolid (tamanhoBloco / 4))

-- | Desenha o estado de jogo: o mapa por baixo, depois os edifícios e os objetos, e a escavadora por cima de tudo.
desenhaJogo :: Jogo -> Picture
desenhaJogo jogo =
  pictures ( [desenhaMapa mapa]
          ++ map (desenhaEdificio dimensao) (edificiosJogo jogo)
          ++ map (desenhaObjeto dimensao) (objetosJogo jogo)
          ++ [desenhaEscavadora dimensao (escavadoraJogo jogo)] )
  where
    mapa = mapaJogo jogo
    dimensao = dimensaoMatriz mapa