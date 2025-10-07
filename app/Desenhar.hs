module Desenhar where

import FuncsBase
import ImmutableTowers
import Graphics.Gloss

-- | Define o tamanho das células
tamanhoCelula :: Float
tamanhoCelula = 100

-- | Função para obter a imagem correspondente a um tipo de terreno
imagemParaTerreno :: (Picture, Picture, Picture) -> Terreno -> Picture
imagemParaTerreno (imgRelva, _, _) Relva = imgRelva
imagemParaTerreno (_, imgAgua, _) Agua  = imgAgua
imagemParaTerreno (_, _, imgTerra) Terra = imgTerra

-- | Desenha uma célula do mapa
desenhaCelula :: (Picture, Picture, Picture) -> Float -> Float -> Terreno -> Picture
desenhaCelula imagens x y terreno =
    translate x y $ scale escala escala $ imagemParaTerreno imagens terreno
  where
    escala = tamanhoCelula / 100 -- Assume que as imagens têm 100x100 pixels

-- | Desenha o mapa completo
desenhaMapa :: (Picture, Picture, Picture) -> Mapa -> Picture
desenhaMapa imagens mapa = pictures $ concatMap desenhaLinha (zip [0 :: Int ..] mapa)
  where
    -- | Dimensões do mapa
    nLinhas = length mapa
    nColunas = maximum (map length mapa)

    -- | Deslocamento para centralizar o mapa
    offsetX = -(fromIntegral nColunas * tamanhoCelula) / 2 + tamanhoCelula / 2
    offsetY = (fromIntegral nLinhas * tamanhoCelula) / 2 - tamanhoCelula / 2

    desenhaLinha (i, linha) = map (desenhaCelulaLinha i) (zip [0 :: Int ..] linha)

    desenhaCelulaLinha i (j, terreno) =
        desenhaCelula imagens (fromIntegral j * tamanhoCelula + offsetX)
                              (-fromIntegral i * tamanhoCelula + offsetY)
                              terreno

-- | Desenha a base
desenhaBase :: Posicao -> Picture -> Picture
desenhaBase (x,y) imgBase =
    translate (x * tamanhoCelula + offsetX) (-y * tamanhoCelula + offsetY)
              $ scale escalaBase escalaBase imgBase
  where
    tamanhoBase = tamanhoCelula * 2.5
    escalaBase = tamanhoBase / 100
    offsetX = -(fromIntegral larguraMapa * tamanhoCelula) / 2 + tamanhoCelula / 2.5
    offsetY = (fromIntegral alturaMapa * tamanhoCelula) / 2

-- | Desenha uma torre em uma posição específica com base no seu tipo.
--
-- ==== Parâmetros
-- * @torre@: Os dados da torre que será desenhada. 
--   Contém informações como posição e tipo de projétil.
-- * @imgTorreFogoLoja@: Imagem utilizada para torres que disparam projéteis de fogo.
-- * @imgTorreGeloLoja@: Imagem utilizada para torres que disparam projéteis de gelo.
-- * @imgTorreResinaLoja@: Imagem utilizada para torres que disparam projéteis de resina.
--
-- ==== Retorno
-- Uma 'Picture' representando a torre desenhada no mapa.
--
-- ==== Detalhes de Implementação
-- A posição da torre é calculada em relação às dimensões do mapa. O tamanho 
-- padrão da torre é 1.5 vezes o tamanho de uma célula. A função ajusta 
-- automaticamente a escala da imagem para que corresponda ao tamanho definido.
desenhaTorre :: Torre -> Picture -> Picture -> Picture -> Picture
desenhaTorre torre imgTorreFogoLoja imgTorreGeloLoja imgTorreResinaLoja =
    let (x, y) = posicaoTorre torre
        imagemTorre = case tipoProjetil (projetilTorre torre) of
            Fogo   -> imgTorreFogoLoja
            Gelo   -> imgTorreGeloLoja
            Resina -> imgTorreResinaLoja
        tamanhoTorre = tamanhoCelula * 1.5
        escalaTorre = tamanhoTorre / 100 -- Assume que o bitmap tem 100x100 pixels
    in translate (x * tamanhoCelula + offsetX) (-y * tamanhoCelula + offsetY)
       $ scale escalaTorre escalaTorre imagemTorre
  where
    offsetX = -(fromIntegral larguraMapa * tamanhoCelula) / 2 + tamanhoCelula / 2
    offsetY = (fromIntegral alturaMapa * tamanhoCelula) / 2 - tamanhoCelula / 2


-- | Desenha um portal no mapa em uma posição específica.
--
-- ==== Parâmetros
-- * @portal@: Os dados do portal que será desenhado, incluindo sua posição no mapa.
-- * @imgPortal@: A imagem utilizada para representar o portal.
--
-- ==== Retorno
-- Uma 'Picture' representando o portal desenhado no mapa.
--
-- ==== Detalhes de Implementação
-- A posição do portal é calculada em relação às dimensões do mapa e multiplicada 
-- pelo tamanho de uma célula para determinar sua localização na tela. O portal 
-- é escalado para 1.4 vezes o tamanho de uma célula padrão.
desenhaPortal :: Portal -> Picture -> Picture
desenhaPortal portal imgPortal =
    translate (x * tamanhoCelula + offsetX) (-y * tamanhoCelula + offsetY)
              $ scale escalaPortal escalaPortal imgPortal
  where
    (x, y) = posicaoPortal portal
    tamanhoPortal = tamanhoCelula * 1.4
    escalaPortal = tamanhoPortal / 100 -- Assume que a imagem tem 100x100 pixels
    offsetX = -(fromIntegral larguraMapa * tamanhoCelula) / 2 + tamanhoCelula / 1.75
    offsetY = (fromIntegral alturaMapa * tamanhoCelula) / 2 - tamanhoCelula / 1.5

-- | Desenha um inimigo no mapa
-- ==== Parâmetros
-- * @inimigo@: Os dados do inimigo que será desenhado, incluindo sua posição no mapa.
-- * @imgInimigo@: A imagem utilizada para representar o inimigo.
--
-- ==== Retorno
-- Uma 'Picture' representando o inimigo desenhado no mapa.
--
-- ==== Detalhes de Implementação
-- A posição do inimigo é calculada em relação às dimensões do mapa, convertendo 
-- suas coordenadas para a posição na tela com base no tamanho de uma célula. 
-- O tamanho do inimigo é escalado para 1.4 vezes o tamanho de uma célula padrão.
desenhaInimigo :: Inimigo -> Picture -> Picture
desenhaInimigo inimigo imgInimigo =
    translate (x * tamanhoCelula + offsetX) (-y * tamanhoCelula + offsetY)
              $ scale escalaInimigo escalaInimigo imgInimigo
  where
    (x, y) = posicaoInimigo inimigo
    tamanhoInimigo = tamanhoCelula * 1.4
    escalaInimigo = tamanhoInimigo / 100
    offsetX = -(fromIntegral larguraMapa * tamanhoCelula) / 2 + tamanhoCelula / 2
    offsetY = (fromIntegral alturaMapa * tamanhoCelula) / 2 - tamanhoCelula / 2


-- | Dimensões da tela (ajustar conforme necessário)
larguraTela, alturaTela :: Float
larguraTela = 1920
alturaTela = 1080



{-|
  A função 'desenharMain' é responsável por desenhar a interface do jogo, dependendo do estado atual do jogo e do tipo de menu ou situação (como o estado do jogo, vitória, derrota ou menu principal). Ela recebe várias imagens e informações sobre o estado do jogo, como o mapa, as torres, os inimigos e a base, e as desenha na tela de forma apropriada.

  A função pode renderizar diferentes tipos de telas do jogo, incluindo o menu principal, créditos, estado do jogo e telas de vitória e derrota.

  @param imagemFundo A imagem de fundo da tela.
  @param imagemTitulo A imagem do título do jogo.
  @param imgStatusTitle A imagem do título de status, exibido no topo da tela.
  @param imgShopTitle A imagem do título da loja.
  @param imagens Imagens adicionais usadas para desenhar o mapa e os objetos.
  @param imgTorreFogoLoja Imagem da torre de fogo na loja.
  @param imgTorreGeloLoja Imagem da torre de gelo na loja.
  @param imgTorreResinaLoja Imagem da torre de resina na loja.
  @param imgBase Imagem da base do jogador.
  @param imgPortal Imagem dos portais no jogo.
  @param imgInimigo Imagem dos inimigos no jogo.
  @param CreditosEstado O estado atual do jogo ou da tela de créditos.
  
  @return A imagem final que representa a tela renderizada, contendo o fundo, título, status, botões e objetos do jogo.
-}
desenharMain :: Picture -> Picture -> Picture -> Picture -> (Picture, Picture, Picture) -> Picture -> Picture -> Picture -> Picture -> Picture -> Picture -> ImmutableTowers -> Picture
desenharMain imagemFundo imagemTitulo imgStatusTitle imgShopTitle imagens imgTorreFogoLoja imgTorreGeloLoja imgTorreResinaLoja imgBase imgPortal imgInimigo (Menu mensagem (mx, my)) = Pictures
    [ imagemFundo
    , Translate (-10) 400 imagemTitulo
    , Pictures (map (desenharOpcao (mx, my)) opcoesPosicoes)
    , Translate (-200) (-200) (Color white (grossa 0.3 0.3 mensagem))
    ]
    where
        desenharOpcao (mouseX, mouseY) (op, (x, y)) =
            let dentro = mouseX >= x - 150 && mouseX <= x + 150 && mouseY >= y - 40 && mouseY <= y + 40
                cor = if dentro then yellow else white
            in Translate x y (Color cor (grossa 0.5 0.5 (mostrarOpcao op)))

desenharMain imagemFundo _ imgStatusTitle imgShopTitle imagens imgTorreFogoLoja imgTorreGeloLoja imgTorreResinaLoja imgBase imgPortal imgInimigo CreditosEstado = Pictures
    [ imagemFundo
    , Translate (-200) 200 (Color white (grossa 0.5 0.5 "Creditos"))
    , Translate (-300) 50 (Color white (grossa 0.3 0.3 "Francisco Santos 110686"))
    , Translate (-300) (-50) (Color white (grossa 0.3 0.3 "Tomas Dias    109766"))
    , Translate (-100) (-200) (Color yellow (grossa 0.5 0.5 "Voltar"))
    ]

desenharMain imagemFundo _ imgStatusTitle imgShopTitle imagens imgTorreFogoLoja imgTorreGeloLoja imgTorreResinaLoja imgBase imgPortal imgInimigo ImmutableTowers { estadoInicial = jogo01 } = 
    let estado = jogo01
        base = baseJogo estado
        botaoLoja (custo, _) y = 
           Translate (-700) y $
           Pictures
              [ Color (if creditosBase base >= custo then green else (greyN 0.5))
               (rectangleSolid 200 50),
               Translate (-90) (-10) $ Scale 0.2 0.2 $ Color black $ Text ("Comprar (" ++ show custo ++ ")")
              ]

        espacoEntreBotoes = 200 -- Espaçamento aumentado
    in Pictures 
        [ desenhaMapa imagens (mapaJogo estado)
        , desenhaBase (posicaoBase base) imgBase
        , Pictures $ map (\torre -> desenhaTorre torre imgTorreFogoLoja imgTorreGeloLoja imgTorreResinaLoja) (torresJogo estado)
        , Pictures $ map (\portal -> desenhaPortal portal imgPortal) (portaisJogo estado)
        , Pictures $ map (\inimigo -> desenhaInimigo inimigo imgInimigo) (inimigosJogo estado)
        , Translate (700) 400 imgStatusTitle
        , Translate (-700) 400 imgShopTitle
        , Translate (-700) (230) (Scale 3 3 imgTorreResinaLoja)
        , Translate (-700) (30) (Scale 3 3 imgTorreGeloLoja)
        , Translate (-700) (-170) (Scale 3 3 imgTorreFogoLoja)
        , Translate (600) 300 $ Scale 0.2 0.2 $ Color white $ Text ("HP Base: " ++ show (vidaBase base))
        , Translate (600) 250 $ Scale 0.2 0.2 $ Color white $ Text ("Creditos: " ++ show (creditosBase base))
        , botaoLoja (50, torre_TipoA) 100
        , botaoLoja (100, torre_TipoB) (100 - espacoEntreBotoes)
        , botaoLoja (200, torre_TipoC) (100 - 2 * espacoEntreBotoes)
        ]

desenharMain imagemFundo imagemTitulo imgStatusTitle imgShopTitle imagens imgTorreFogoLoja imgTorreGeloLoja imgTorreResinaLoja imgBase imgPortal imgInimigo GameOver = Pictures 
    [ Translate (-200) 200 (Color white (grossa 0.5 0.5 "Game Over"))
    , desenharBotao "Reiniciar" (0) (0) white
    , desenharBotao "Menu" (0) (-200) white
    ]
  where
    desenharBotao texto x y cor =
        Pictures
            [ Translate x y (Color cor (rectangleSolid 200 50))
            , Translate (x - 40) (y - 10) (Scale 0.2 0.2 (Color black (Text texto)))
            ]

desenharMain imagemFundo imagemTitulo imgStatusTitle imgShopTitle imagens imgTorreFogoLoja imgTorreGeloLoja imgTorreResinaLoja imgBase imgPortal imgInimigo GameWin = Pictures 
    [ Translate (-400) 200 (Color white (grossa 0.5 0.5 "Venceste o jogo, parabens!"))
    , desenharBotao "Jogar" (0) (0) white
    , desenharBotao "Menu" (0) (-200) white
    ]
  where
    desenharBotao texto x y cor =
        Pictures
            [ Translate x y (Color cor (rectangleSolid 200 50))
            , Translate (x - 40) (y - 10) (Scale 0.2 0.2 (Color black (Text texto)))
            ]

-- | Efeito de fonte grossa
grossa :: Float -> Float -> String -> Picture
grossa escalaX escalaY texto = Pictures
    [ Translate dx dy (Scale escalaX escalaY (Text texto))
    | dx <- [-1, 0, 1], dy <- [-1, 0, 1]
    ]

-- | Dimensões do mapa
larguraMapa, alturaMapa :: Int
larguraMapa = length (head (mapaJogo jogo01))
alturaMapa = length (mapaJogo jogo01)

