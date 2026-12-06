module DesenharJogo where

import Graphics.Gloss
import Labs2026
import Motherload (tamanhoBloco)


corBloco :: Bloco -> Color
corBloco Ar          = azure
corBloco Terra       = makeColorI 139 69 19 255
corBloco Rocha       = greyN 0.5
corBloco (Minerio _) = yellow
corBloco Lava        = orange 

desenhaBloco :: Bloco -> Picture
desenhaBloco bloco = color (corBloco bloco) (rectangleSolid tamanhoBloco tamanhoBloco)
