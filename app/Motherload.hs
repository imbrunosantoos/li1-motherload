{-|
Module      : Motherload
Description : Estado do jogo no Gloss.
Copyright   : Adriano Alejandro Pino Ferreira <a110205@alunos.uminho.pt>
              Bruno Ribeiro Souza Santos <a113332@alunos.uminho.pt>

O estado que o Gloss faz circular entre o 'Desenhar.desenha', o 'Eventos.reageEventos' e o
'Tempo.reageTempo'.
-}
module Motherload where

import Graphics.Gloss (Color, greyN, makeColor)
import Labs2026

-- | Ecrãs da aplicação. O 'Desenhar.desenha' desenha cada um de forma diferente.
data Ecra
  = -- | Menu inicial, onde se escolhe uma opção.
    EcraMenu
  | -- | Ecrã de jogo, onde se desenha o estado de jogo.
    EcraJogo
  | -- | Ecrã com as teclas da aplicação.
    EcraInstrucoes
  | -- | Ecrã de fim do jogo.
    EcraFim
  | -- | Loja da Oficina.
    EcraLoja
  deriving (Eq, Show)

-- | Opções do menu inicial.
data OpcaoMenu
  = -- | Começar o jogo (passa para o 'EcraJogo').
    OpcaoJogar
  | -- | Ver as teclas da aplicação (passa para o 'EcraInstrucoes').
    OpcaoInstrucoes
  deriving (Eq, Show)

-- | Estado do jogo no Gloss: o ecrã atual, a opção do menu selecionada, o jogo e o que é
-- preciso para os ticks (o tempo acumulado, a seta carregada e a ação pendente).
data Motherload = Motherload
  { -- | Ecrã que está a ser mostrado.
    ecraAtual :: Ecra,
    -- | Opção destacada no menu inicial.
    opcaoSelecionada :: OpcaoMenu,
    -- | Estado de jogo que é desenhado no 'EcraJogo'.
    jogoAtual :: Jogo,
    -- | Segundos que passaram desde o último tick, quando chegam à duração de um tick,
    -- faz-se um tick e tira-se essa duração
    tempoAcumulado :: Float,
    -- | Seta que está carregada agora, ou nothing, se não houver nenhuma,
    -- dá a jogada move nessa direção
    direcaoPremida :: Maybe Direcao,
    -- | Ação de uma só vez à espera do próximo tick, por exemplo da LargaDinamite
    jogadaPendente :: Maybe Jogada,
    -- | Valor total dos minérios vendidos desde o início do jogo.
    vendidoTotal :: Creditos

  }

-- | Mapa exemplo do enunciado: 7 linhas e 13 colunas.
mapaExemplo :: Mapa
mapaExemplo =
  [ replicate 13 Ar
  , [Terra, Terra, Rocha, Ar, Terra, Terra, Rocha, Terra, Terra, Terra, Rocha, Terra, Terra]
  , [Terra, Minerio Ferro, Terra, Ar, Terra, Minerio Prata, Terra, Terra, Lava, Terra, Terra, Minerio Bronze, Terra]
  , [Terra, Terra, Terra, Ar, Terra, Minerio Ouro, Rocha, Terra, Terra, Minerio Platina, Terra, Terra, Terra]
  , [Terra, Minerio Diamante, Terra, Ar, Terra, Lava, Terra, Terra, Rocha, Terra, Terra, Minerio Ferro, Terra]
  , [Rocha, Terra, Terra, Terra, Ar, Terra, Terra, Terra, Terra, Terra, Terra, Terra, Rocha]
  , [Minerio Ouro, Terra, Terra, Rocha, Terra, Terra, Terra, Terra, Minerio Platina, Terra, Terra, Rocha, Terra]
  ]

-- | Escavadora do exemplo do enunciado, em (4,3), com o depósito e a vida cheios e a carga vazia.
escavadoraExemplo :: Escavadora
escavadoraExemplo = Escavadora
  { posicaoEscavadora = (4,3), direcaoEscavadora = Baixo
  , combustivelEscavadora = 200, depositoEscavadora = 200
  , vidaEscavadora = 100, vidaMaximaEscavadora = 100
  , brocaEscavadora = 1, cargaEscavadora = [], capacidadeEscavadora = 20
  , quedaEscavadora = 0, voandoEscavadora = False, dinamitesEscavadora = 0
  }

-- | Jogo do exemplo do enunciado (válido segundo a Tarefa 1), com uma dinamite em (1,3).
jogoExemplo :: Jogo
jogoExemplo = Jogo
  { mapaJogo = mapaExemplo
  , escavadoraJogo = escavadoraExemplo
  , edificiosJogo = [Edificio Posto (0,2), Edificio Refinaria (0,6), Edificio Oficina (0,10)]
  , objetosJogo = [Dinamite (1,3) duracaoDinamite]
  , creditosJogo = 0
  , lojaJogo = [ (250, Dinamites 3), (500, Carga 40), (800, Deposito 400), (1200, Vida 200)
               , (1500, Broca 2), (3000, Carga 80), (3500, Deposito 800), (4000, Vida 400)
               , (5000, Broca 3) ]
  }

-- | Estado inicial do jogo.
estadoInicial :: Motherload
estadoInicial = Motherload
  { ecraAtual        = EcraMenu
  , opcaoSelecionada = OpcaoJogar
  , jogoAtual        = jogoExemplo
  , tempoAcumulado   = 0
  , direcaoPremida   = Nothing
  , jogadaPendente   = Nothing
  , vendidoTotal     = 0}

-- | Largura da janela em píxeis.
larguraJanela :: Int
larguraJanela = 1280

-- | Altura da janela em píxeis.
alturaJanela :: Int
alturaJanela = 720

-- | Posição horizontal inicial da janela no ecrã.
posJanelaX :: Int
posJanelaX = 0

-- | Posição vertical inicial da janela no ecrã.
posJanelaY :: Int
posJanelaY = 0

-- | Lado de cada bloco em píxeis.
tamanhoBloco :: Float
tamanhoBloco = 64

-- | Cor de fundo da aplicação.
corFundo :: Color
corFundo = makeColor 0.07 0.09 0.14 1.0

-- | Cor do título principal.
corTitulo :: Color
corTitulo = makeColor 1.0 0.82 0.20 1.0

-- | Cor da opção selecionada no menu.
corSelecionada :: Color
corSelecionada = makeColor 0.25 0.90 0.55 1.0

-- | Cor das opções não selecionadas e do texto secundário.
corNormal :: Color
corNormal = greyN 0.85

-- | Escala aplicada ao texto normal do Gloss.
escalaTextoNormal :: Float
escalaTextoNormal = 0.22

-- | Escala aplicada ao título do menu.
escalaTitulo :: Float
escalaTitulo = 0.45

-- | Segundos que dura um tick: de quanto em quanto tempo se aplica uma jogada e o jogo avança
duracaoTick :: Float
duracaoTick = 0.15
