-- | Módulo principal do jogo Immutable Towers.
-- Este módulo inicializa o jogo, carregando os recursos necessários
-- (imagens, configurações de janela, etc.) e definindo o loop principal.
module Main where

import FuncsBase -- ^ Módulo para funções básicas utilizadas no jogo.
import Desenhar  -- ^ Módulo responsável pela lógica de desenho na tela.
import Eventos   -- ^ Módulo para tratamento de eventos de entrada.
import Graphics.Gloss -- ^ Biblioteca para gráficos em 2D.
import ImmutableTowers -- ^ Lógica principal do jogo Immutable Towers.
import Tempo -- ^ Módulo para manipulação de tempo no jogo.

-- | Definição da janela de exibição do jogo.
-- A janela é configurada como uma janela no modo "InWindow", 
-- com título "Immutable Towers", resolução de 1920x1080 e posição inicial (0, 0).
janela :: Display
janela = InWindow "Immutable Towers" (1920, 1080) (0, 0)

-- | Cor de fundo do jogo durante a execução.
-- A cor padrão é preta ('black').
fundo :: Color
fundo = black

-- | Taxa de frames por segundo (FPS) do jogo.
-- O valor padrão é 60 frames por segundo.
fr :: Int
fr = 60

-- | Função principal ('main') que inicializa o jogo.
-- Responsável por carregar os recursos (como imagens),
-- configurar o estado inicial e iniciar o loop principal do jogo.
main :: IO ()
main = do
  putStrLn "Hello from Immutable Towers!" -- ^ Mensagem de inicialização no console.
  
  -- | Carregamento das imagens usadas no jogo.
  -- As imagens são armazenadas em variáveis para uso posterior.
  imgRelva <- loadBMP "sprites/relva.bmp" -- ^ Imagem do sprite de relva.
  imgAgua  <- loadBMP "sprites/agua.bmp" -- ^ Imagem do sprite de água.
  imgTerra <- loadBMP "sprites/terra.bmp" -- ^ Imagem do sprite de terra.
  imagemFundo <- loadBMP "sprites/background.bmp" -- ^ Imagem do fundo do jogo.
  imagemTitulo <- loadBMP "sprites/title.bmp" -- ^ Imagem do título do jogo.
  imgStatusTitle <- loadBMP "sprites/status_Title.bmp" -- ^ Imagem do título da seção de status.
  imgShopTitle <- loadBMP "sprites/shop_Title.bmp" -- ^ Imagem do título da loja.
  imgTorreFogoLoja <- loadBMP "sprites/torre_fogo.bmp" -- ^ Sprite da torre de fogo para a loja.
  imgTorreGeloLoja <- loadBMP "sprites/torre_gelo.bmp" -- ^ Sprite da torre de gelo para a loja.
  imgTorreResinaLoja <- loadBMP "sprites/torre_resina.bmp" -- ^ Sprite da torre de resina para a loja.
  imgBase <- loadBMP "sprites/base.bmp" -- ^ Imagem da base no jogo.
  imgPortal <- loadBMP "sprites/portal.bmp" -- ^ Imagem do portal.
  imgInimigo <- loadBMP "sprites/inimigo.bmp" -- ^ Sprite de um inimigo comum.
  imgSuperInimigo <- loadBMP "sprites/super_inimigo.bmp" -- ^ Sprite de um super inimigo.

  -- | Tupla de imagens do terreno (relva, água, terra).
  let imagens = (imgRelva, imgAgua, imgTerra)
      -- | Estado inicial do jogo.
      -- Começa no menu principal sem seleção inicial.
      it = Menu "" (0, 0) 

  -- | Inicia o loop principal do jogo.
  -- Configura o modo de exibição (FullScreen), a cor de fundo, a taxa de frames,
  -- o estado inicial e as funções de desenho, resposta a eventos e atualização de tempo.
  play (FullScreen) 
       fundo 
       fr 
       it 
       (desenharMain imagemFundo imagemTitulo imgStatusTitle imgShopTitle imagens imgTorreFogoLoja imgTorreGeloLoja imgTorreResinaLoja imgBase imgPortal imgInimigo) 
       reageEventos 
       reageTempo