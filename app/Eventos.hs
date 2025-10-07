module Eventos where

import FuncsBase
import Graphics.Gloss.Interface.Pure.Game
import ImmutableTowers
import Desenhar (tamanhoCelula)
import Debug.Trace
import Tempo 

{-|
  A função 'reageEventos' lida com os eventos do jogo, como cliques do mouse e movimento do cursor. Dependendo do tipo de evento e do estado atual do jogo, a função altera o estado do jogo ou realiza ações específicas, como posicionar torres, navegar entre telas de menu, ou verificar condições de vitória ou derrota.

  Ela trata eventos de clique em botões de menu, movimentação do mouse sobre o jogo, e posicionamento de torres no mapa.

  @param evento O evento a ser tratado, que pode ser um clique do mouse ou movimento do cursor.
  @param estadoAtual O estado atual do jogo, representado por 'ImmutableTowers', que pode conter informações sobre o estado do jogo, como as torres, a base e os inimigos.

  @return O novo estado do jogo após o tratamento do evento, que pode ser o mesmo ou alterado dependendo do evento e das ações realizadas.
-}
reageEventos :: Event -> ImmutableTowers -> ImmutableTowers
reageEventos (EventKey (MouseButton LeftButton) Up _ pos) (Menu _ cursor) =
    case verificarClique pos of
        Just Jogar -> (ImmutableTowers { estadoInicial = jogo01, torreSelecionada = Nothing })  -- Mensagem ao clicar em Jogar
        Just CreditosOpcao -> CreditosEstado  -- Vai para a tela de créditos
        Just Sair -> error "Programa fechado"  -- Fecha o programa
        Nothing -> Menu "" cursor  -- Sem mensagem caso não clique em nada
reageEventos (EventKey (MouseButton LeftButton) Up _ pos) CreditosEstado =
    let dentroVoltar = posDentroDe pos (-100, -200) (200, 40)  -- | Posição do botão "Voltar"
    in if dentroVoltar 
       then Menu "" (0, 0)  -- Volta para o menu inicial
       else CreditosEstado
reageEventos (EventMotion pos) (Menu mensagem _) = Menu mensagem pos  -- Atualiza a posição do cursor
reageEventos (EventKey (MouseButton LeftButton) Up _ (mx, my)) it@ImmutableTowers { estadoInicial = jogo01, torreSelecionada = Nothing } =
    let dentroBotao y = mx >= -800 && mx <= -600 && my >= y - 25 && my <= y + 25
        espacoEntreBotoes = 200
        tipoSelecionado
          | dentroBotao 100 = Just TorreFogo
          | dentroBotao (100 - espacoEntreBotoes) = Just TorreGelo
          | dentroBotao (100 - 2 * espacoEntreBotoes) = Just TorreResina
          | otherwise = Nothing
    in case tipoSelecionado of
        Just tipo -> trace ("Atualizando torreSelecionada para: " ++ show tipo)
                     (it { torreSelecionada = Just tipo })
        Nothing -> it
reageEventos (EventKey (MouseButton LeftButton) Up _ pos) it@ImmutableTowers { estadoInicial = jogo01, torreSelecionada = Just tipo } =
    trace ("Tentando posicionar torre: " ++ show tipo) $
    let (x, y) = pos
        mapa = mapaJogo jogo01
        tamanhoMapaX = length (head mapa)
        tamanhoMapaY = length mapa
        offsetX = -(fromIntegral tamanhoMapaX * tamanhoCelula) / 2
        offsetY = (fromIntegral tamanhoMapaY * tamanhoCelula) / 2
        cellX = floor ((x - offsetX) / tamanhoCelula)
        cellY = floor ((offsetY - y) / tamanhoCelula)
        cellPos = (fromIntegral cellX, fromIntegral cellY)
        podeColocar = posicaoValida cellPos Relva mapa &&
                      not (posicaoOcupada cellPos (base, torresJogo jogo01))
        base = baseJogo jogo01
        custo = case tipo of
            TorreFogo -> 50
            TorreGelo -> 100
            TorreResina -> 200
        novaTorre = Torre {
            posicaoTorre = cellPos,
            danoTorre = case tipo of
                TorreFogo -> 5
                TorreGelo -> 3
                TorreResina -> 6,
            alcanceTorre = case tipo of
                TorreFogo -> 1
                TorreGelo -> 3
                TorreResina -> 2.5,
            rajadaTorre = case tipo of
                TorreFogo -> 1
                TorreGelo -> 2
                TorreResina -> 1,
            cicloTorre = case tipo of
                TorreFogo -> 3
                TorreGelo -> 5
                TorreResina -> 10,
            tempoTorre = case tipo of
                TorreFogo -> 3
                TorreGelo -> 5
                TorreResina -> 7,
            projetilTorre = case tipo of
                TorreFogo -> projetil_TipoA
                TorreGelo -> projetil_TipoB
                TorreResina -> projetil_TipoC
        }
    in if podeColocar && creditosBase base >= custo
       then trace "Torre posicionada com sucesso" $
            it { estadoInicial = jogo01 {
                    torresJogo = novaTorre : torresJogo jogo01,
                    baseJogo = base { creditosBase = creditosBase base - custo }
                },
                torreSelecionada = Nothing }
       else trace "Não foi possível posicionar torre" $
            it { torreSelecionada = Nothing }

reageEventos _ it@ImmutableTowers { estadoInicial = jogo01 } =
    if vidaBase (baseJogo jogo01) <= (0.0)
    then trace "Game Over: Vida da base chegou a 0" $ GameOver 
    else it  -- Se a vida da base não chegou a 0, o estado do jogo continua normalmente

reageEventos (EventKey (MouseButton LeftButton) Up _ (mx, my)) GameOver
    | dentroReiniciar = ImmutableTowers { estadoInicial = jogo01, torreSelecionada = Nothing }
    | dentroMenu = Menu "" (0, 0)
    | otherwise = GameOver
  where
    dentroReiniciar = mx >= -100 && mx <= 100 && my >= -150 && my <= 0
    dentroMenu = mx >= -100 && mx <= 100 && my >= -225 && my <= -175


reageEventos (EventKey (MouseButton LeftButton) Up _ (mx, my)) GameWin
    | dentroReiniciar = ImmutableTowers { estadoInicial = jogo01, torreSelecionada = Nothing }
    | dentroMenu = Menu "" (0, 0)
    | otherwise = GameWin
  where
    dentroReiniciar = mx >= -100 && mx <= 100 && my >= -150 && my <= 0
    dentroMenu = mx >= -100 && mx <= 100 && my >= -225 && my <= -175

-- | Outros eventos
reageEventos _ it = it
