{-|
Module      : Motherload
Description : Estado do jogo no Gloss.
Copyright   : Adriano Alejandro Pino Ferreira <a110205@alunos.uminho.pt>
              Bruno Ribeiro Souza Santos <a113332@alunos.uminho.pt>

O estado que o Gloss faz circular entre o 'Desenhar.desenha', o 'Eventos.reageEventos' e o
'Tempo.reageTempo'.
-}
module Motherload where

import Labs2026


-- | Ecrãs da aplicação O 'Desenhar.desenha' desenha cada um de forma diferente
data Ecra = 
    -- | Menu inicial, onde se escolhe uma opção.
            EcraMenu | 
     -- | Ecrã de jogo, onde se desenha o estado de jogo.
            EcraJogo | 
     -- | Ecrã com as teclas da aplicação.
            EcraInstrucoes
    deriving (Eq, Show)

-- | Opções do menu inicial
data OpcaoMenu =
    -- | Começar o jogo (passa para o 'EcraJogo')
                 OpcaoJogar 
    -- | Ver as teclas da aplicação (passa para o 'EcraInstrucoes')
                | OpcaoInstrucoes
    deriving (Eq, Show)

-- | Estado do jogo no Gloss-o ecrã atual, a opção do menu selecionada e o jogo
data Motherload = Motherload {
    -- | Ecrã que está a ser mostrado
    ecraAtual :: Ecra,
    -- | Opção destacada no menu inicial
    opcaoSelecionada :: OpcaoMenu,
    -- | Estado de jogo que é desenhado no 'EcraJogo'
    jogoAtual :: Jogo
}

-- | Mapa exemplo do enunciado- 7 linhas e 13 colunas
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

-- | Escavadora do exemplo do enunciado, em (4,3), com o depósito e a vida cheios e a carga vazia
escavadoraExemplo :: Escavadora
escavadoraExemplo = Escavadora
  { posicaoEscavadora = (4,3), direcaoEscavadora = Baixo
  , combustivelEscavadora = 200, depositoEscavadora = 200
  , vidaEscavadora = 100, vidaMaximaEscavadora = 100
  , brocaEscavadora = 1, cargaEscavadora = [], capacidadeEscavadora = 20
  , quedaEscavadora = 0, voandoEscavadora = False, dinamitesEscavadora = 0
  }

-- | Jogo do exemplo do enunciado (válido segundo a Tarefa 1), com uma dinamite em (1,3) para haver um objeto para desenhar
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
estadoInicial = Motherload { ecraAtual = EcraMenu,
                             opcaoSelecionada = OpcaoJogar,
                             jogoAtual = jogoExemplo
                            }
