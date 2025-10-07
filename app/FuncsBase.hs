{- |
Este módulo serve para colocar funções necessárias para outros módulos funcionarem
e também irão ser colocadas as funções trabalhadas nas tarefas.
-}
module FuncsBase where

import ImmutableTowers
import Data.List (nub)
import Data.Maybe (listToMaybe)
import Debug.Trace


data Opcao = Jogar | CreditosOpcao | Sair deriving (Eq, Show)

-- |funções necessárias para módulos "Desenhar.hs" e "Eventos.hs"
opcoesPosicoes :: [(Opcao, (Float, Float))]
opcoesPosicoes =
    [ (Jogar, (-100, 130))
    , (CreditosOpcao, (-100, 0))
    , (Sair, (-100, -130))
    ]

-- | Converte a opção para texto
mostrarOpcao :: Opcao -> String
mostrarOpcao Jogar = "Jogar"
mostrarOpcao CreditosOpcao = "Creditos"
mostrarOpcao Sair = "Sair"

-- | Verifica qual opção foi clicada
verificarClique :: (Float, Float) -> Maybe Opcao
verificarClique (mx, my) =
    let dentro (op, (x, y)) =
            mx >= x - 150 && mx <= x + 150 &&
            my >= y - 40 && my <= y + 40  -- Aumenta a área do botão
    in listToMaybe $ map fst (filter dentro opcoesPosicoes)

-- | Verifica se o clique está dentro de uma área
posDentroDe :: (Float, Float) -> (Float, Float) -> (Float, Float) -> Bool
posDentroDe (mx, my) (x, y) (largura, altura) =
    mx >= x && mx <= x + largura && my >= y && my <= y + altura

-- | Fim de funções necessárias para módulos "Desenhar.hs" e "Eventos.hs" (Isto deu trabalho)


-- | Inicio das funções base feitas nas tarefas 1, 2 e 3



{- | Verifica se o estado de um jogo é válido, validando os seus principais elementos:
portais, inimigos, torres e base.

Um jogo é considerado válido se:
1. Os portais são válidos de acordo com a função "validaPortais".
2. Os inimigos são válidos de acordo com a função "validaInimigos".
3. As torres são válidas de acordo com a função "validaTorres".
4. A base é válida de acordo com a função "validaBase".

Cada uma destas validações utiliza as componentes do jogo (mapa, base, torres, portais e inimigos)
para garantir que todas as regras de integridade do jogo estão a ser seguidas.-}
validaJogo :: Jogo -> Bool
validaJogo jogo =
  validaPortais (portaisJogo jogo) (mapaJogo jogo) (baseJogo jogo) (torresJogo jogo) &&
  validaInimigos (inimigosJogo jogo) (torresJogo jogo) (mapaJogo jogo) &&
  validaTorres (torresJogo jogo) (mapaJogo jogo) &&
  validaBase (baseJogo jogo) (mapaJogo jogo) (torresJogo jogo) (portaisJogo jogo)

{- | Verifica a validade de uma lista de portais em relação ao mapa, à base e às torres do jogo.

  Um portal é considerado válido se atende às seguintes condições:
  
  1. A lista de portais não está vazia.
  2. A posição do portal está numa célula válida do tipo "Terra" no mapa, conforme a função "posicaoValida".
  3. A posição do portal não está ocupada pela base nem por qualquer torre, conforme a função "posicaoOcupada".
  4. Existe um caminho navegável entre a posição do portal e a posição da base, conforme a função "caminhoParaBase".
  5. O portal possui no máximo uma onda ativa, conforme a função "unicaOndaAtiva".

  A função retorna "True" se todos os portais da lista atenderem a essas condições e "False" caso contrário.-}
validaPortais :: [Portal] -> Mapa -> Base -> [Torre] -> Bool
validaPortais portais mapa base torres =
  not (null portais) &&
  all (\portal -> posicaoValida (posicaoPortal portal) Terra mapa &&
                  not (posicaoOcupada (posicaoPortal portal) (base, torres)) &&
                  caminhoParaBase mapa (posicaoPortal portal) (posicaoBase base) &&
                  unicaOndaAtiva (ondasPortal portal)) portais

{- | Verifica se há no máximo uma onda ativa em uma lista de ondas.
Uma onda é considerada ativa se o valor da sua entrada (determinado pela função "entradaOnda") for menor ou igual a 0. A função retorna "True" se houver
zero ou uma onda ativa na lista e "False" caso contrário.-}
unicaOndaAtiva :: [Onda] -> Bool
unicaOndaAtiva ondas = length (filter (\onda -> entradaOnda onda <= 0) ondas) <= 1

{- | Verifica se uma lista de inimigos é válida em relação ao mapa e às torres.

Um inimigo é considerado válido se:
1. A sua posição está numa célula válida do tipo "Terra" no mapa, conforme a função "posicaoValida".
2. A sua posição não coincide com a posição de nenhuma torre.
3. A sua vida é maior que 0.
4. A sua velocidade é maior ou igual a 0.
5. Os projéteis associados ao inimigo estão normalizados, conforme a função "projeteisNormalizados".-}
validaInimigos :: [Inimigo] -> [Torre] -> Mapa -> Bool
validaInimigos inimigos torres mapa =
  all (\inimigo -> posicaoValida (posicaoInimigo inimigo) Terra mapa &&
                   not (any (\torre -> posicaoInimigo inimigo == posicaoTorre torre) torres) &&
                   vidaInimigo inimigo > 0 &&
                   velocidadeInimigo inimigo >= 0 &&
                   projeteisNormalizados (projeteisInimigo inimigo)) inimigos

{- | Verifica se uma lista de projéteis está normalizada, ou seja, se atende a condições específicas.

Uma lista de projéteis é considerada normalizada se:
1. Todos os projéteis possuem tipos distintos.
2. Não há a combinação de projéteis do tipo "Fogo" e "Gelo".
3. Não há a combinação de projéteis do tipo "Fogo" e "Resina".-}
projeteisNormalizados :: [Projetil] -> Bool
projeteisNormalizados projeteis =
  let tipos = map tipoProjetil projeteis
  in length tipos == length (nub tipos) &&
     not (Fogo `elem` tipos && Gelo `elem` tipos) &&
     not (Fogo `elem` tipos && Resina `elem` tipos)

{- | Verifica se uma lista de torres é válida em relação ao mapa.

Uma torre é considerada válida se:
1. A sua posição está numa célula válida do tipo "Relva" no mapa, conforme a função "posicaoValida".
2. O seu alcance é maior que 0.
3. A sua rajada é maior que 0.
4. O seu ciclo é maior ou igual a 0.
5. Não há torres sobrepostas, ou seja, duas ou mais torres na mesma posição, conforme a função "torresSobrepostas".-}
validaTorres :: [Torre] -> Mapa -> Bool
validaTorres torres mapa =
  all (\torre -> posicaoValida (posicaoTorre torre) Relva mapa &&
                 alcanceTorre torre > 0 &&
                 rajadaTorre torre > 0 &&
                 cicloTorre torre >= 0) torres &&
  not (torresSobrepostas torres)

{- | Verifica se há torres sobrepostas em uma lista de torres.

Duas torres são consideradas sobrepostas se ocupam a mesma posição no mapa.
A função retorna "True" se houver pelo menos uma sobreposição, e "False" caso contrário.-}
torresSobrepostas :: [Torre] -> Bool
torresSobrepostas [] = False
torresSobrepostas (t:ts) = any (\t2 -> posicaoTorre t == posicaoTorre t2) ts || torresSobrepostas ts

{- | Verifica se uma base é válida em relação ao mapa, às torres e aos portais.

Uma base é considerada válida se:
1. A sua posição está numa célula válida do tipo "Terra" no mapa, conforme a função "posicaoValida".
2. Os créditos da base são maiores ou iguais a 0.
3. A sua posição não coincide com a posição de nenhuma torre.
4. A sua posição não coincide com a posição de nenhum portal.-}
validaBase :: Base -> Mapa -> [Torre] -> [Portal] -> Bool
validaBase base mapa torres portais =
  posicaoValida (posicaoBase base) Terra mapa &&
  creditosBase base >= 0 &&
  not (any (\torre -> posicaoBase base == posicaoTorre torre) torres) &&
  not (any (\portal -> posicaoBase base == posicaoPortal portal) portais)

{- | Verifica se uma posição é válida no mapa, considerando o tipo de terreno esperado.

Uma posição é considerada válida se:
1. A suas coordenadas estão dentro dos limites do mapa.
2. O terreno na posição especificada é igual ao terreno esperado.-}
posicaoValida :: Posicao -> Terreno -> Mapa -> Bool
posicaoValida (x, y) terreno mapa =
    let (xInt, yInt) = (floor x, floor y)
        dentroLimites = xInt >= 0 && yInt >= 0 && yInt < length mapa && xInt < length (mapa !! yInt)
        terrenoCorreto = dentroLimites && (mapa !! yInt !! xInt) == terreno
    in trace ("Verificando posição no mapa: " ++ show (xInt, yInt) ++ 
              ", Dentro dos limites: " ++ show dentroLimites ++ 
              ", Terreno correto: " ++ show terrenoCorreto) terrenoCorreto


{- | Verifica se uma posição está ocupada por uma base ou por uma das torres.

Uma posição é considerada ocupada se:
1. É igual à posição da base.
2. É igual à posição de qualquer torre na lista de torres.-}
posicaoOcupada :: Posicao -> (Base, [Torre]) -> Bool
posicaoOcupada posicao (base, torres) =
  posicao == posicaoBase base || any (\torre -> posicao == posicaoTorre torre) torres

caminhoParaBase :: Mapa -> Posicao -> Posicao -> Bool
caminhoParaBase _ _ _ = 
    -- | Função ainda não implementada (mapa orihem destino) ; verificará se há caminho entre origem e destino.
    True

