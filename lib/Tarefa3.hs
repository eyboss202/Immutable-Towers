{-|
Module      : Tarefa3
Description : Mecânica do Jogo
Copyright   : Tomás Barbosa Dias <a109766@alunos.uminho.pt>
              Francisco Sousa Santos <a110686@alunos.uminho.pt>


Módulo para a realização da Tarefa 3 de LI1 em 2024/25.
-}
module Tarefa3 where

import LI12425

-- | A função é responsável por atualizar o estado do jogo com base no tempo decorrido (delta). Ela atualiza as torres, inimigos, a base e os portais do jogo.
atualizaJogo :: Tempo -> Jogo -> Jogo
atualizaJogo delta jogo = jogo {
  torresJogo = novasTorres,
  inimigosJogo = novosInimigos,
  baseJogo = novaBase,
  portaisJogo = novosPortais
}
  where
    -- | Atualiza as torres do jogo com base no tempo decorrido.
    novasTorres = map (atualizaTorre delta) (torresJogo jogo)

    -- | Atualiza os inimigos e a base do jogo com base no tempo decorrido.
    (novosInimigos, novaBase) = atualizaInimigos delta (inimigosJogo jogo) (baseJogo jogo)

    -- | Atualiza os portais do jogo com base no tempo decorrido.
    novosPortais = map (atualizaPortal delta) (portaisJogo jogo)

{- | Calcula a distância entre dois pontos no plano cartesiano.
Esta função recebe as coordenadas de dois pontos e retorna a distância entre eles.-}
distancia :: Posicao -> Posicao -> Float
distancia (x1, y1) (x2, y2) = sqrt ((x2 - x1) ** 2 + (y2 - y1) ** 2)

-- | A função é responsável por atualizar o estado de uma torre no jogo com base no tempo decorrido. Caso o tempo restante para o ciclo da torre seja maior que zero, ele é decrementado. Caso contrário, a torre reinicia o seu ciclo.-}
atualizaTorre :: Tempo -> Torre -> Torre
atualizaTorre delta torre
  | tempoRestante > 0 = torre { tempoTorre = tempoRestante }
  | otherwise = torre { tempoTorre = cicloTorre torre }
  where
-- | Calcula o tempo restante da torre após a atualização.
    tempoRestante = max 0 (tempoTorre torre - delta)

-- | A função é responsável por atualizar a lista de inimigos no jogo com base no tempo decorrido. Para cada inimigo, verifica-se se ele foi derrotado, se atingiu a base ou se ainda precisa de ser movido. Além disso, a base é atualizada com os créditos adquiridos de inimigos derrotados e a sua vida é ajustada quando um inimigo atinge a base.
atualizaInimigos :: Tempo -> [Inimigo] -> Base -> ([Inimigo], Base)
atualizaInimigos delta inimigos base = foldr atualiza ([], base) inimigos
  where
-- | Processa cada inimigo individualmente, verificando se ele foi derrotado, atingiu a base ou se precisa de ser movido.
    atualiza inimigo (ativos, b)
      | vidaInimigo inimigo <= 0 = (ativos, b { creditosBase = creditosBase b + butimInimigo inimigo })
      | atingiuBase = (ativos, b { vidaBase = vidaBase b - ataqueInimigo inimigo })
      | otherwise = (inimigoAtualizado : ativos, b)
      where
-- | Verifica se o inimigo atingiu a base, considerando a distância.
        atingiuBase = distancia (posicaoInimigo inimigo) (posicaoBase b) <= 1.0
-- | Atualiza a posição do inimigo após o tempo decorrido.
        inimigoAtualizado = moveInimigo delta inimigo

-- | A função é responsável por mover um inimigo no jogo com base no tempo decorrido. A posição do inimigo é atualizada de acordo com a sua direção e velocidade, levando em consideração o tempo que passou desde a última atualização.
moveInimigo :: Tempo -> Inimigo -> Inimigo
moveInimigo delta inimigo = inimigo { posicaoInimigo = novaPosicao }
  where
-- | Calcula a nova posição com base na direção e velocidade do inimigo.
    novaPosicao = (x + dx, y + dy)
-- | Obtém a posição atual do inimigo.
    (x, y) = posicaoInimigo inimigo
--  Calcula o deslocamento (dx, dy) com base na direção do inimigo.
    (dx, dy) = case direcaoInimigo inimigo of
      Norte -> (0, -velocidadeInimigo inimigo * delta)
      Sul -> (0, velocidadeInimigo inimigo * delta)
      Este -> (velocidadeInimigo inimigo * delta, 0)
      Oeste -> (-velocidadeInimigo inimigo * delta, 0)

-- | A função é responsável por atualizar o estado de um portal no jogo com base no tempo decorrido. Para cada onda do portal, a função chama a atualização da onda correspondente.
atualizaPortal :: Tempo -> Portal -> Portal
atualizaPortal delta portal = portal {
  ondasPortal = novasOndas
}
  where
-- | Atualiza as ondas do portal com base no tempo decorrido.
    novasOndas = map (atualizaOnda delta) (ondasPortal portal)

-- | A função é responsável por atualizar o estado de uma onda com base no tempo decorrido. Ela controla o tempo restante para a entrada da onda e o tempo da onda em si, além de processar os inimigos que estão nela presentes. Caso a onda tenha inimigos, eles são processados e a onda é reiniciada quando necessário.
atualizaOnda :: Tempo -> Onda -> Onda
atualizaOnda delta onda
  | entradaOnda onda > 0 = onda { entradaOnda = entradaOnda onda - delta }
  | tempoOnda onda > 0 = onda { tempoOnda = tempoOnda onda - delta }
  | not (null (inimigosOnda onda)) = onda {
      tempoOnda = cicloOnda onda,
      inimigosOnda = tail (inimigosOnda onda)
    }
  | otherwise = onda

