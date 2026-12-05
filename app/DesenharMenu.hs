{-|
Module      : DesenharMenu
Description : Desenho do menu inicial e do ecrã de instruções.
Copyright   : Adriano Alejandro Pino Ferreira <a110205@alunos.uminho.pt>
              Bruno Ribeiro Souza Santos <a113332@alunos.uminho.pt>

Funções para desenhar o menu navegável e o ecrã de instruções no Gloss.
-}
module DesenharMenu where

import Graphics.Gloss
import Motherload

-- | Lista ordenada das opções disponíveis no menu inicial.
opcoesMenu :: [OpcaoMenu]
opcoesMenu = [OpcaoJogar, OpcaoInstrucoes]

-- | Desenha o menu inicial com título, opções e ajuda de navegação.
desenhaMenu :: Motherload -> Picture
desenhaMenu ml =
  Pictures
    [ desenhaTitulo
    , desenhaOpcoes (opcaoSelecionada ml)
    , desenhaRodapeMenu
    ]

-- | Desenha o título do jogo na parte superior do ecrã.
desenhaTitulo :: Picture
desenhaTitulo =
  Translate (-260) 210
    $ Scale escalaTitulo escalaTitulo
    $ Color corTitulo
    $ Text "MOTHERLOAD"

-- | Desenha todas as opções do menu, destacando a opção selecionada.
desenhaOpcoes :: OpcaoMenu -> Picture
desenhaOpcoes selecionada =
  Pictures
    [ desenhaUmaOpcao idx op (op == selecionada)
    | (idx, op) <- zip [0 ..] opcoesMenu
    ]

-- | Desenha uma opção do menu na sua posição vertical.
--
-- >>> desenhaUmaOpcao 0 OpcaoJogar True /= Blank
-- True
desenhaUmaOpcao
  :: Int        -- ^ Índice da opção na lista (começa em 0).
  -> OpcaoMenu  -- ^ Opção a desenhar.
  -> Bool       -- ^ Indica se esta opção está atualmente selecionada.
  -> Picture
desenhaUmaOpcao idx op selecionada =
  Translate (-170) posY
    $ Scale escalaTextoNormal escalaTextoNormal
    $ Color corAtual
    $ Text (textoOpcao op selecionada)
  where
    posY :: Float
    posY = 60 - fromIntegral idx * 70

    corAtual :: Color
    corAtual = if selecionada then corSelecionada else corNormal

-- | Constrói o rótulo textual de uma opção do menu.
--
-- >>> textoOpcao OpcaoJogar True
-- "> Jogar"
--
-- >>> textoOpcao OpcaoInstrucoes False
-- "  Instrucoes"
textoOpcao :: OpcaoMenu -> Bool -> String
textoOpcao op selecionada = prefixo ++ rotulo
  where
    prefixo :: String
    prefixo = if selecionada then "> " else "  "

    rotulo :: String
    rotulo = case op of
      OpcaoJogar      -> "Jogar"
      OpcaoInstrucoes -> "Instrucoes"

-- | Desenha uma linha discreta com as teclas básicas de navegação.
desenhaRodapeMenu :: Picture
desenhaRodapeMenu =
  Translate (-340) (-150)
    $ Scale 0.14 0.14
    $ Color corNormal
    $ Text "Setas Cima/Baixo: navegar | Enter: confirmar | Esc: sair"

-- | Desenha o ecrã simples de instruções com as teclas da aplicação.
desenhaInstrucoes :: Picture
desenhaInstrucoes =
  Pictures
    [ Translate (-260) 180
        $ Scale 0.30 0.30
        $ Color corTitulo
        $ Text "INSTRUCOES"
    , Translate (-360) 50
        $ Scale 0.16 0.16
        $ Color corNormal
        $ Text "- Setas Cima / Baixo: mover a selecao no menu"
    , Translate (-360) (-10)
        $ Scale 0.16 0.16
        $ Color corNormal
        $ Text "- Enter: confirmar a opcao selecionada"
    , Translate (-360) (-70)
        $ Scale 0.16 0.16
        $ Color corNormal
        $ Text "- Tecla M: voltar ao menu inicial"
    , Translate (-360) (-150)
        $ Scale 0.16 0.16
        $ Color corSelecionada
        $ Text "Carrega em M para voltar ao menu"
    ]
