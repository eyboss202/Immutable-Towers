module Tempo where

import ImmutableTowers
import Debug.Trace (trace)

-- | Reage ao tempo decorrido no jogo, atualizando o estado do jogo conforme necessário.
-- Caso todas as ondas sejam finalizadas e não existam mais inimigos, o jogo é declarado como vencido.
-- Caso contrário, o estado inicial do jogo é atualizado.
--
-- ==== Parâmetros
-- * __@delta@__: Tempo decorrido desde a última atualização.
-- * __@it@__: O estado imutável do jogo representado por 'ImmutableTowers'.
--
-- ==== Retorno
-- O estado atualizado do jogo, representado por 'ImmutableTowers'.
reageTempo :: TempoC -> ImmutableTowers -> ImmutableTowers
reageTempo delta it@(ImmutableTowers {estadoInicial = jogo01}) =
    let novoEstado = atualizaJogo delta jogo01
    in if todasOndasFinalizadas (portaisJogo novoEstado) && null (inimigosJogo novoEstado)
       then trace "Todos os inimigos derrotados. Jogo vencido!" GameWin
       else it { estadoInicial = novoEstado }
reageTempo _ it = it -- Mantém o estado atual se não for aplicável

-- | Atualiza o estado dos inimigos com base no alcance das torres e aplica dano aos inimigos atingidos.
-- Inimigos derrotados geram crédito para a base.
--
-- ==== Parâmetros
-- * __@delta@__: Tempo decorrido desde a última atualização.
-- * __@torres@__: Lista de torres presentes no jogo.
-- * __@inimigos@__: Lista de inimigos no jogo.
-- * __@base@__: Estado atual da base.
--
-- ==== Retorno
-- Uma tupla contendo:
-- 1. A lista de inimigos restantes.
-- 2. O estado atualizado da base.
atualizaInimigosPorTorres :: TempoC -> [Torre] -> [Inimigo] -> Base -> ([Inimigo], Base)
atualizaInimigosPorTorres delta torres inimigos base = foldr aplicarDano ([], base) inimigos
  where
    aplicarDano inimigo (ativos, b)
      | vidaAtualizada <= 0 = (ativos, b { creditosBase = creditosBase b + butimInimigo inimigo })
      | otherwise = (inimigo { vidaInimigo = vidaAtualizada } : ativos, b)
      where
        vidaAtualizada = foldr (\torre acc -> 
          if distancia (posicaoTorre torre) (posicaoInimigo inimigo) <= alcanceTorre torre
          then acc - danoTorre torre 
          else acc
         ) (vidaInimigo inimigo) torres

-- | Calcula a distância entre dois pontos no plano cartesiano.
--
-- ==== Parâmetros
-- * __@(x1, y1)@__: Coordenadas do primeiro ponto.
-- * __@(x2, y2)@__: Coordenadas do segundo ponto.
--
-- ==== Retorno
distancia :: Posicao -> Posicao -> Float
distancia (x1, y1) (x2, y2) = sqrt ((x2 - x1) ** 2 + (y2 - y1) ** 2)

-- | Atualiza o estado de uma torre com base no tempo decorrido.
--
-- ==== Parâmetros
-- * __@delta@__: Tempo decorrido desde a última atualização.
-- * __@torre@__: A torre a ser atualizada.
--
-- ==== Retorno
-- O estado atualizado da torre.
atualizaTorre :: TempoC -> Torre -> Torre
atualizaTorre delta torre
  | tempoRestante > 0 = torre { tempoTorre = tempoRestante }
  | otherwise = torre { tempoTorre = cicloTorre torre }
  where
    tempoRestante = max 0 (tempoTorre torre - delta)

-- | Move o inimigo no mapa com base no tempo decorrido e em sua direção atual.
-- Também atualiza a direção do inimigo se ele atingir certos pontos no mapa.
--
-- ==== Parâmetros
-- * __@delta@__: Tempo decorrido desde a última atualização.
-- * __@inimigo@__: O inimigo a ser movido.
--
-- ==== Retorno
-- O estado atualizado do inimigo.
moveInimigo :: TempoC -> Inimigo -> Inimigo
moveInimigo delta inimigo
  | distancia (posicaoInimigo inimigo) (5.0, 6.0) < 0.1 = 
      trace ("Direção mudada para Oeste: " ++ show novaPosicao) inimigo { direcaoInimigo = Oeste, posicaoInimigo = novaPosicao }
  | distancia (posicaoInimigo inimigo) (2.0, 6.0) < 0.1 = 
      trace ("Direção mudada para Sul: " ++ show novaPosicao) inimigo { direcaoInimigo = Sul, posicaoInimigo = novaPosicao }
  | otherwise = trace ("Nova posição: " ++ show novaPosicao) inimigo { posicaoInimigo = novaPosicao }
  where
    (x, y) = posicaoInimigo inimigo
    (dx, dy) = case direcaoInimigo inimigo of
      Norte -> (0, -velocidadeInimigo inimigo * delta)
      Sul -> (0, velocidadeInimigo inimigo * delta)
      Este -> (velocidadeInimigo inimigo * delta, 0)
      Oeste -> (-velocidadeInimigo inimigo * delta, 0)
    novaPosicao = (x + dx, y + dy)

-- | Atualiza a lista de inimigos e o estado da base com base no tempo decorrido.
-- Inimigos derrotados ou que atingem a base afetam o estado da base.
--
-- ==== Parâmetros
-- * __@delta@__: Tempo decorrido desde a última atualização.
-- * __@inimigos@__: Lista de inimigos no jogo.
-- * __@base@__: O estado atual da base.
--
-- ==== Retorno
-- Uma tupla contendo:
-- 1. A lista de inimigos sobreviventes ou atualizados.
-- 2. O estado atualizado da base.
atualizaInimigos :: TempoC -> [Inimigo] -> Base -> ([Inimigo], Base)
atualizaInimigos delta inimigos base = foldr atualiza ([], base) inimigos
  where
    atualiza inimigo (ativos, b)
      | vidaInimigo inimigo <= 0 = (ativos, b { creditosBase = creditosBase b + butimInimigo inimigo })
      | atingiuBase = (ativos, b { vidaBase = vidaBase b - ataqueInimigo inimigo })
      | otherwise = (inimigoAtualizado : ativos, b)
      where
        atingiuBase = distancia (posicaoInimigo inimigo) (posicaoBase b) <= 1.0
        inimigoAtualizado = moveInimigo delta inimigo

-- | Atualiza o estado do jogo com base no tempo decorrido.
-- Essa função realiza diversas atualizações no estado do jogo:
-- 1. Atualiza as torres com base no tempo decorrido.
-- 2. Aplica o dano das torres nos inimigos e atualiza o estado da base.
-- 3. Move os inimigos e atualiza o estado da base, considerando danos à base.
-- 4. Atualiza os portais e as ondas, liberando novos inimigos.
--
-- ==== Parâmetros
-- * __@delta@__: O tempo decorrido desde a última atualização.
-- * __@jogo01@__: O estado atual do jogo, representado pelo tipo 'Jogo'.
--
-- ==== Retorno
-- Um novo estado do jogo, com todas as entidades (torres, inimigos, base e portais) atualizadas.
--
-- ==== Detalhes de funcionamento
-- * __Torres__: Cada torre tem seu estado atualizado com base no tempo decorrido, reduzindo o tempo de ataque ou reiniciando o ciclo.
-- * __Inimigos__: Os inimigos no alcance das torres recebem dano, e aqueles derrotados contribuem com créditos para a base.
-- * __Base__: A base pode ser danificada por inimigos que a alcançam e recebe créditos pelos inimigos derrotados.
-- * __Portais__: Cada portal atualiza suas ondas, liberando novos inimigos conforme o tempo e condições das ondas.
atualizaJogo :: TempoC -> Jogo -> Jogo
atualizaJogo delta jogo01 = jogo01 {
    torresJogo = novasTorres,
    inimigosJogo = inimigosRestantes ++ concat inimigosLiberados,
    baseJogo = novaBase,
    portaisJogo = novosPortais
  }
  where
    novasTorres = map (atualizaTorre delta) (torresJogo jogo01)
    (inimigosAtingidos, baseComCreditos) = atualizaInimigosPorTorres delta novasTorres (inimigosJogo jogo01) (baseJogo jogo01)
    (inimigosRestantes, novaBase) = atualizaInimigos delta inimigosAtingidos baseComCreditos
    (novosPortais, inimigosLiberados) = unzip $ map (atualizaPortal delta) (portaisJogo jogo01)

-- | Atualiza o estado de um portal com base no tempo decorrido e retorna os inimigos liberados.
-- Cada portal possui ondas de inimigos que são gerenciadas de acordo com o tempo e seu ciclo interno.
--
-- ==== Parâmetros
-- * __@delta@__: Tempo decorrido desde a última atualização.
-- * __@portal@__: O portal cujo estado será atualizado.
--
-- ==== Retorno
-- Uma tupla contendo:
-- 1. O portal atualizado com o novo estado de suas ondas.
-- 2. Uma lista de inimigos que foram liberados pelo portal durante a atualização.
atualizaPortal :: TempoC -> Portal -> (Portal, [Inimigo])
atualizaPortal delta portal = (portal { ondasPortal = novasOndas }, concat novosInimigos)
  where
    (novasOndas, novosInimigos) = unzip $ map (atualizaOnda delta) (ondasPortal portal)

-- | Atualiza o estado de uma onda com base no tempo decorrido e gerencia a liberação de inimigos.
-- Se o tempo para a próxima entrada ou o ciclo da onda ainda não foi concluído, a onda é apenas atualizada.
-- Caso contrário, libera o próximo inimigo da lista e reinicia o ciclo.
--
-- ==== Parâmetros
-- * __@delta@__: Tempo decorrido desde a última atualização.
-- * __@onda@__: A onda a ser atualizada, contendo informações sobre tempos e inimigos restantes.
--
-- ==== Retorno
-- Uma tupla contendo:
-- 1. A onda atualizada, com tempos ajustados e inimigos restantes.
-- 2. Uma lista de inimigos liberados pela onda durante esta atualização.
--
-- ==== Exemplos
-- Considere uma onda com um inimigo pronto para ser liberado e um tempo de ciclo de 2.0 segundos:
--
-- >>> let onda = Onda { entradaOnda = 0, tempoOnda = 0, inimigosOnda = [inimigo1], cicloOnda = 2.0 }
-- >>> atualizaOnda 1.0 onda
-- (Onda { entradaOnda = 0, tempoOnda = 2.0, inimigosOnda = [], cicloOnda = 2.0 }, [inimigo1])
atualizaOnda :: TempoC -> Onda -> (Onda, [Inimigo])
atualizaOnda delta onda
  | entradaOnda onda > 0 = (onda { entradaOnda = entradaOnda onda - delta }, [])
  | tempoOnda onda > 0 = (onda { tempoOnda = tempoOnda onda - delta }, [])
  | not (null (inimigosOnda onda)) =
      let novoInimigo = head (inimigosOnda onda)
      in (onda {
            tempoOnda = cicloOnda onda,
            inimigosOnda = tail (inimigosOnda onda)
          }, [novoInimigo])
  | otherwise = (onda, [])

-- | Verifica se todas as ondas de todos os portais no jogo foram concluídas.
-- Uma onda é considerada concluída quando não há mais inimigos a serem liberados
-- e os tempos de entrada e duração da onda chegaram a zero.
--
-- ==== Parâmetros
-- * __@portais@__: Lista de portais presentes no jogo.
--
-- ==== Retorno
-- Um valor booleano:
-- * __True__: Todas as ondas de todos os portais foram concluídas.
-- * __False__: Ainda existem ondas ativas em algum portal.
todasOndasFinalizadas :: [Portal] -> Bool
todasOndasFinalizadas portais =
    all portalConcluido portais

-- | Verifica se todas as ondas de um portal foram concluídas.
-- Um portal é considerado concluído se todas as suas ondas tiverem terminado.
--
-- ==== Parâmetros
-- * __@portal@__: O portal cujo estado será avaliado. Contém uma lista de ondas associadas.
--
-- ==== Retorno
-- Retorna 'True' se todas as ondas do portal foram concluídas; caso contrário, retorna 'False'.
--
-- ==== Exemplos
-- >>> let onda1 = Onda { inimigosOnda = [], entradaOnda = 0, tempoOnda = 0 }
-- >>> let onda2 = Onda { inimigosOnda = [], entradaOnda = 0, tempoOnda = 0 }
-- >>> let portal = Portal { ondasPortal = [onda1, onda2] }
-- >>> portalConcluido portal
-- True
--
-- >>> let onda3 = Onda { inimigosOnda = [inimigo1], entradaOnda = 5, tempoOnda = 10 }
-- >>> let portal = Portal { ondasPortal = [onda1, onda3] }
-- >>> portalConcluido portal
-- False
portalConcluido :: Portal -> Bool
portalConcluido portal =
    all terminouOnda (ondasPortal portal)

-- | Verifica se uma onda foi concluída.
-- Uma onda é considerada concluída se não houver mais inimigos nela
-- e os tempos de entrada e duração restantes forem menores ou iguais a zero.
--
-- ==== Parâmetros
-- * __@onda@__: Representa a onda a ser verificada.
--
-- ==== Retorno
-- Um valor booleano:
-- * __@True@__: Se a onda foi concluída (sem inimigos e tempos restantes).
-- * __@False@__: Caso contrário.
terminouOnda :: Onda -> Bool
terminouOnda onda =
    null (inimigosOnda onda) && entradaOnda onda <= 0 && tempoOnda onda <= 0