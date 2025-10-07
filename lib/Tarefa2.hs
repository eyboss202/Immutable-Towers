{-|
Module      : Tarefa2
Description : Auxiliares do Jogo
Copyright   : Tomás Barbosa Dias <a109766@alunos.uminho.pt>
              Francisco Sousa Santos <a110686@alunos.uminho.pt>


Módulo para a realização da Tarefa 2 de LI1 em 2024/25.
-}
module Tarefa2 where

import LI12425

{- | Determina os inimigos que estão dentro do alcance de uma torre.
Esta função recebe uma torre e uma lista de inimigos e retorna uma sublista contendo apenas os inimigos que estão dentro do alcance da torre.-}
inimigosNoAlcance :: Torre -> [Inimigo] -> [Inimigo]
inimigosNoAlcance torre inimigos = 
  filter (\inimigo -> distancia (posicaoTorre torre) (posicaoInimigo inimigo) <= alcanceTorre torre) inimigos
  where
{- | Calcula a distância entre dois pontos no plano cartesiano.
Esta função recebe as coordenadas de dois pontos e retorna a distância entre eles.-}
    distancia (x1, y1) (x2, y2) = sqrt (((x2 - x1) ** 2) + ((y2 - y1) ** 2))

{- | Atualiza o estado de um inimigo ao ser atingido por uma torre.
Esta função recebe uma torre e um inimigo, aplicando os danos da torre ao inimigo e atualiza os projéteis associados ao inimigo conforme as interações específicas de tipos de projéteis.-}
atingeInimigo :: Torre -> Inimigo -> Inimigo
atingeInimigo torre inimigo = inimigo { 
  vidaInimigo = max 0 (vidaInimigo inimigo - danoTorre torre),
  projeteisInimigo = atualizaProjeteis (projetilTorre torre) (projeteisInimigo inimigo)
}
{- | Atualiza a lista de projéteis de um inimigo com base no tipo de projetil da torre.
Esta função considera as interações específicas entre tipos de projéteis, como: duplicação de projéteis de fogo, remoção de projéteis de fogo e gelo quando projéteis de tipos opostos estão presentes, ou a adição/atualização de projéteis.-}
  where
    atualizaProjeteis :: Projetil -> [Projetil] -> [Projetil]
    atualizaProjeteis novoProjetil projeteis
      | tipoProjetil novoProjetil == Fogo && tipoProjetilResinaAtivo = map duplicaFogo projeteis
      | tipoProjetil novoProjetil == Gelo && tipoProjetilFogoAtivo = removeFogoEGelo projeteis
      | otherwise = adicionaOuAtualiza novoProjetil projeteis
      where
-- | Verifica se há um projétil do tipo Resina ativo.
        tipoProjetilResinaAtivo = any ((== Resina) . tipoProjetil) projeteis

-- | Verifica se há um projétil do tipo Fogo ativo.
        tipoProjetilFogoAtivo = any ((== Fogo) . tipoProjetil) projeteis

-- | Duplicação da duração de projéteis do tipo Fogo.
        duplicaFogo p
          | tipoProjetil p == Fogo = p { duracaoProjetil = duplicaDuracao (duracaoProjetil p) }
          | otherwise = p

-- | Duplicação da duração de um projétil.
        duplicaDuracao (Finita t) = Finita (2 * t)
        duplicaDuracao Infinita = Infinita

--  Remove projéteis dos tipos Fogo e Gelo.
        removeFogoEGelo = filter ((\t -> t /= Fogo && t /= Gelo) . tipoProjetil)

-- | Adiciona um novo projétil ou atualiza um existente na lista de projéteis.
        adicionaOuAtualiza p [] = [p]
        adicionaOuAtualiza p (x:xs)
          | tipoProjetil p == tipoProjetil x = x { duracaoProjetil = somaDuracao (duracaoProjetil x) (duracaoProjetil p) } : xs
          | otherwise = x : adicionaOuAtualiza p xs

-- Soma as durações de dois projéteis.
        somaDuracao (Finita t1) (Finita t2) = Finita (t1 + t2)
        somaDuracao Infinita _ = Infinita
        somaDuracao _ Infinita = Infinita

{- | Ativa um inimigo do portal e o adiciona à lista de inimigos ativos.
Esta função gerencia as ondas de inimigos de um portal, transferindo um inimigo da onda atual para a lista de inimigos ativos. Caso a onda atual esteja vazia, a função avança para a próxima onda no portal. Se não houver mais ondas, o portal permanece inalterado.-}
ativaInimigo :: Portal -> [Inimigo] -> (Portal, [Inimigo])
ativaInimigo portal inimigosAtivos = case ondasPortal portal of
  [] -> (portal, inimigosAtivos)
  (onda:restoOndas) -> case inimigosOnda onda of
    [] -> (portal { ondasPortal = restoOndas }, inimigosAtivos)
    (proxInimigo:restoInimigos) -> 
      ( portal { ondasPortal = onda { inimigosOnda = restoInimigos } : restoOndas }
      , inimigosAtivos ++ [proxInimigo]
      )

{- | Verifica se o jogo terminou.
Esta função avalia as condições de término do jogo, devolvendo "True" caso o jogador tenha ganho ou perdido o jogo. Se nenhuma dessas condições for atendida, retorna "False".-}
terminouJogo :: Jogo -> Bool
terminouJogo jogo = perdeuJogo jogo || ganhouJogo jogo

{- | Verifica se o jogador venceu o jogo.
O jogador é considerado vencedor quando não há mais inimigos no jogo, todas as ondas de inimigos em todos os portais foram esgotadas e a vida base do jogador é maior que zero.-}
ganhouJogo :: Jogo -> Bool
ganhouJogo jogo = null (inimigosJogo jogo) && all (null . concatMap inimigosOnda . ondasPortal) (portaisJogo jogo) && vidaBase (baseJogo jogo) > 0

{- | Verifica se o jogador perdeu o jogo.
O jogador é considerado derrotado quando a vida da sua base é menor ou igual a zero.-}
perdeuJogo :: Jogo -> Bool
perdeuJogo jogo = vidaBase (baseJogo jogo) <= 0

