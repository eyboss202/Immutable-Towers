module ImmutableTowers where
  
--import System.Random (mkStdGen, randoms)

-- | Tipo de terrenno do mapa.
data Terreno
  = -- | Torres constroem-se sobre o relvado do mapa.
    Relva
  | -- | A base e os portais constroem-se sobre caminhos de terra do mapa. Além disso, inimigos movem-se sobre estes terrenos.
    Terra
  | -- | Água para efeito decorativo, mas onde não se pode construir, nem os inimigos se podem mover.
    Agua
  deriving (Eq, Show)

-- | Mapa do jogo composto por uma matriz de terrenos.
type Mapa = [[Terreno]]

-- | Coordenada bilateral de uma entidade no jogo, representante do seu centro.
-- O referencial tem origem no canto superior esquerdo, com eixos x e y positivos para a direita e para baixo, respectivamente.
type Posicao = (Float, Float)

-- | Moeda do jogo.
type Creditos = Int

-- | Base de operações do jogador.
data Base = Base
  { -- | Vida da base. Quando esta chega a zero, o jogador perde o jogo.
    vidaBase :: Float,
    -- | Posição da base no mapa. A base deve estar sobre um terreno de terra.
    posicaoBase :: Posicao,
    -- | Balanço de créditos do jogador.
    creditosBase :: Creditos
  }
  deriving (Show)

-- | Distância entre duas posições.
type Distancia = Float

-- | Tempo em segundos.
type TempoC = Float

-- | Representa uma duração em segundos
data Duracao
  = -- | Duração em segundos
    Finita TempoC
  | -- | Duração infinita
    Infinita
  deriving (Eq, Show, Ord)

data TipoTorre = TorreFogo | TorreGelo | TorreResina deriving (Eq, Show)
-- | Torre que dispara projéteis contra inimigos.
data Torre = Torre
  { -- | Posição da torre no mapa.
    posicaoTorre :: Posicao,
    -- | Redução de vida no inimigo pelo impacto do projétil.
    danoTorre :: Float,
    -- | Alcance circular da torre.
    alcanceTorre :: Float,
    -- | Número de máximo de inimigos simultaneamente atingidos por uma rajada de tiros.
    rajadaTorre :: Int,
    -- | Ciclo de tempo entre rajadas de tiros.
    cicloTorre :: TempoC,
    -- | Tempo restante para a próxima rajada de tiros.
    tempoTorre :: TempoC,
    -- | Efeito secundário associado ao tipo de projétil da torre.
    projetilTorre :: Projetil
  }
  deriving (Show)

-- | Loja de torres disponíveis para construir por uma quantidade de créditos.
type Loja = [(Creditos, Torre)]

-- | Tipo de projétil disparado por uma torre.
data TipoProjetil = Fogo | Gelo | Resina
  deriving (Eq, Show)

-- | Projétil aplicado por uma torre.
data Projetil = Projetil
  { -- | Tipo de projétil.
    tipoProjetil :: TipoProjetil,
    -- | Duração do efeito do projétil no inimigo.
    duracaoProjetil :: Duracao
  }
  deriving (Show)

-- | Direção de movimento de uma entidade no jogo.
data Direcao
  = Norte
  | Sul
  | Este
  | Oeste
  deriving (Eq, Show)

-- | Inimigo que se move em direção à base do jogador.
data Inimigo = Inimigo
  { -- | Posição do inimigo no mapa.
    posicaoInimigo :: Posicao,
    -- | Direção do último movimento do inimigo.
    direcaoInimigo :: Direcao,
    -- | Vida do inimigo.
    vidaInimigo :: Float,
    -- | Velocidade do inimigo.
    velocidadeInimigo :: Float,
    -- | Dano causado pelo inimigo na base do jogador.
    ataqueInimigo :: Float,
    -- | Créditos que o jogador recebe ao derrotar o inimigo.
    butimInimigo :: Creditos,
    -- | Efeitos secundários ativos no inimigo.
    projeteisInimigo :: [Projetil]
  }
  deriving (Show)

-- | Onda de inimigos que saem de um portal.
data Onda = Onda
  { -- | Inimigos que compõem a onda.
    inimigosOnda :: [Inimigo],
    -- | Tempo em segundos entre a entrada de cada inimigo.
    cicloOnda :: TempoC,
    -- | Tempo restante, em segundos, para a entrada do próximo inimigo da onda.
    tempoOnda :: TempoC,
    -- | Tempo restante, em segundos, para a entrada da onda.
    entradaOnda :: TempoC
  }
  deriving (Show)

-- | Portal de entrada de inimigos no mapa.
data Portal = Portal
  { -- | Posição do portal no mapa. O portal deve estar sobre um terreno de terra.
    posicaoPortal :: Posicao,
    -- | Ondas de inimigos que saem do portal.
    ondasPortal :: [Onda]
  }
  deriving (Show)

-- | Estado do jogo. Um jogo é composto pela base, vários portais, várias torres, um mapa, vários inimigos e a loja.
data Jogo = Jogo
  { -- | Base de operações do jogador.
    baseJogo :: Base,
    -- | Portais de entrada de inimigos no mapa.
    portaisJogo :: [Portal],
    -- | Torres construídas pelo jogador.
    torresJogo :: [Torre],
    -- | Mapa retangular do jogo.
    mapaJogo :: Mapa,
    -- | Inimigos em movimento no mapa.
    inimigosJogo :: [Inimigo],
    -- | Loja de torres disponíveis para construir.
    lojaJogo :: Loja
  }
  deriving (Show)

-- | Valor inicial que determina a sequência de números pseudo-aleatórios.
type Semente = Int

{-| Função que gera uma lista de números aleatórios a partir de uma 'Semente'.

== Exemplos

>>> geraAleatorios 2425 3
[9108974057934916489,3509742222561512871,1534041518507426227]

>>> geraAleatorios 10 1
[3575835729477015470]
-}
--geraAleatorios :: Semente -> Int -> [Int]
--geraAleatorios s c = take c $ randoms (mkStdGen s)

-- | Torre de tipo A pré-definida.
torre_TipoA :: Torre 
torre_TipoA = Torre {

    posicaoTorre = (3,7),
    danoTorre = 20,
    alcanceTorre = 2, 
    rajadaTorre = 3,
    cicloTorre = 2,
    tempoTorre = 2,
    projetilTorre = projetil_TipoA
  }

-- | Torre de tipo B pré-definida.
torre_TipoB :: Torre 
torre_TipoB = Torre {

    posicaoTorre = (3,7),
    danoTorre = 15,
    alcanceTorre = 2, 
    rajadaTorre = 2,
    cicloTorre = 2,
    tempoTorre = 2,
    projetilTorre = projetil_TipoB
  }

-- | Torre de tipo C pré-definida.
torre_TipoC :: Torre 
torre_TipoC = Torre {

    posicaoTorre = (3,7),
    danoTorre = 10,
    alcanceTorre = 2, 
    rajadaTorre = 1,
    cicloTorre = 2,
    tempoTorre = 2,
    projetilTorre = projetil_TipoC
  }

-- | Projétil de tipo A.
projetil_TipoA :: Projetil
projetil_TipoA = Projetil {
  
    tipoProjetil = Resina,
    duracaoProjetil = Infinita

}

-- | Projétil de tipo B.
projetil_TipoB :: Projetil
projetil_TipoB = Projetil {
  
    tipoProjetil = Gelo,
    duracaoProjetil = Finita 20

}

-- | Projétil de tipo C.
projetil_TipoC :: Projetil
projetil_TipoC = Projetil {
  
    tipoProjetil = Fogo,
    duracaoProjetil = Finita 50

}

-- | Conjunto de projéteis pré-definidos.
conjunto_projeteis_01:: [Projetil]
conjunto_projeteis_01 = 
  [
    Projetil {
        tipoProjetil = Resina,
        duracaoProjetil = Infinita
    }
  ]

-- | Lista de inimigos (onda 1).
inimigos01 :: [Inimigo]
inimigos01 = 

  [

     Inimigo { 

    posicaoInimigo = (5,0),
    direcaoInimigo = Sul,
    vidaInimigo = 5,
    velocidadeInimigo = 0.3,
    ataqueInimigo = 10.0,
    butimInimigo = 5,
    projeteisInimigo = conjunto_projeteis_01

    },
    Inimigo { 

    posicaoInimigo = (5,0),
    direcaoInimigo = Sul,
    vidaInimigo = 5,
    velocidadeInimigo = 0.3,
    ataqueInimigo = 10.0,
    butimInimigo = 5,
    projeteisInimigo = conjunto_projeteis_01

    },
    Inimigo { 

    posicaoInimigo = (5,0),
    direcaoInimigo = Sul,
    vidaInimigo = 5,
    velocidadeInimigo = 0.3,
    ataqueInimigo = 10.0,
    butimInimigo = 5,
    projeteisInimigo = conjunto_projeteis_01

    },
    Inimigo { 

    posicaoInimigo = (5,0),
    direcaoInimigo = Sul,
    vidaInimigo = 5,
    velocidadeInimigo = 0.3,
    ataqueInimigo = 10.0,
    butimInimigo = 5,
    projeteisInimigo = conjunto_projeteis_01

    },
    Inimigo { 

    posicaoInimigo = (5,0),
    direcaoInimigo = Sul,
    vidaInimigo = 5,
    velocidadeInimigo = 0.3,
    ataqueInimigo = 10.0,
    butimInimigo = 5,
    projeteisInimigo = conjunto_projeteis_01

    }
  ]

-- | Lista de inimigos (onda 2).
inimigos02 :: [Inimigo]
inimigos02 = 

  [

     Inimigo { 

    posicaoInimigo = (5,0),
    direcaoInimigo = Sul,
    vidaInimigo = 10,
    velocidadeInimigo = 0.4,
    ataqueInimigo = 20.0,
    butimInimigo = 10,
    projeteisInimigo = conjunto_projeteis_01

    },
    Inimigo { 

    posicaoInimigo = (5,0),
    direcaoInimigo = Sul,
    vidaInimigo = 10,
    velocidadeInimigo = 0.4,
    ataqueInimigo = 20.0,
    butimInimigo = 5,
    projeteisInimigo = conjunto_projeteis_01

    },
    Inimigo { 

    posicaoInimigo = (5,0),
    direcaoInimigo = Sul,
    vidaInimigo = 10,
    velocidadeInimigo = 0.4,
    ataqueInimigo = 20.0,
    butimInimigo = 5,
    projeteisInimigo = conjunto_projeteis_01

    },
    Inimigo { 

    posicaoInimigo = (5,0),
    direcaoInimigo = Sul,
    vidaInimigo = 10,
    velocidadeInimigo = 0.4,
    ataqueInimigo = 20.0,
    butimInimigo = 5,
    projeteisInimigo = conjunto_projeteis_01

    },
    Inimigo { 

    posicaoInimigo = (5,0),
    direcaoInimigo = Sul,
    vidaInimigo = 10,
    velocidadeInimigo = 0.4,
    ataqueInimigo = 20.0,
    butimInimigo = 20,
    projeteisInimigo = conjunto_projeteis_01

    },
    Inimigo { 

    posicaoInimigo = (5,0),
    direcaoInimigo = Sul,
    vidaInimigo = 15,
    velocidadeInimigo = 0.6,
    ataqueInimigo = 20.0,
    butimInimigo = 25,
    projeteisInimigo = conjunto_projeteis_01

    }

  ]

-- | Lista de inimigos (onda 3).
inimigos03 :: [Inimigo]
inimigos03 = 

  [

     Inimigo { 

    posicaoInimigo = (5,0),
    direcaoInimigo = Sul,
    vidaInimigo = 30,
    velocidadeInimigo = 0.7,
    ataqueInimigo = 30.0,
    butimInimigo = 15,
    projeteisInimigo = conjunto_projeteis_01

    },
    Inimigo { 

    posicaoInimigo = (5,0),
    direcaoInimigo = Sul,
    vidaInimigo = 30,
    velocidadeInimigo = 0.7,
    ataqueInimigo = 30.0,
    butimInimigo = 20,
    projeteisInimigo = conjunto_projeteis_01

    },
    Inimigo { 

    posicaoInimigo = (5,0),
    direcaoInimigo = Sul,
    vidaInimigo = 50,
    velocidadeInimigo = 0.7,
    ataqueInimigo = 20.0,
    butimInimigo = 25,
    projeteisInimigo = conjunto_projeteis_01

    },
    Inimigo { 

    posicaoInimigo = (5,0),
    direcaoInimigo = Sul,
    vidaInimigo = 50,
    velocidadeInimigo = 0.7,
    ataqueInimigo = 20.0,
    butimInimigo = 25,
    projeteisInimigo = conjunto_projeteis_01

    },
    Inimigo { 

    posicaoInimigo = (5,0),
    direcaoInimigo = Sul,
    vidaInimigo = 50,
    velocidadeInimigo = 0.7,
    ataqueInimigo = 20.0,
    butimInimigo = 25,
    projeteisInimigo = conjunto_projeteis_01

    }
  ]

-- | Lista de inimigos (onda 4).
inimigos04 :: [Inimigo]
inimigos04 = 

  [

     Inimigo { 

    posicaoInimigo = (5,0),
    direcaoInimigo = Sul,
    vidaInimigo = 30,
    velocidadeInimigo = 0.9,
    ataqueInimigo = 20.0,
    butimInimigo = 30,
    projeteisInimigo = conjunto_projeteis_01

    },
    Inimigo { 

    posicaoInimigo = (5,0),
    direcaoInimigo = Sul,
    vidaInimigo = 130,
    velocidadeInimigo = 0.9,
    ataqueInimigo = 10.0,
    butimInimigo = 30,
    projeteisInimigo = conjunto_projeteis_01

    },
    Inimigo { 

    posicaoInimigo = (5,0),
    direcaoInimigo = Sul,
    vidaInimigo = 170,
    velocidadeInimigo = 0.9,
    ataqueInimigo = 10.0,
    butimInimigo = 30,
    projeteisInimigo = conjunto_projeteis_01

    },
    Inimigo { 

    posicaoInimigo = (5,0),
    direcaoInimigo = Sul,
    vidaInimigo = 250,
    velocidadeInimigo = 0.5,
    ataqueInimigo = 10.0,
    butimInimigo = 30,
    projeteisInimigo = conjunto_projeteis_01

    },
    Inimigo { 

    posicaoInimigo = (5,0),
    direcaoInimigo = Sul,
    vidaInimigo = 200,
    velocidadeInimigo = 0.5,
    ataqueInimigo = 10.0,
    butimInimigo = 30,
    projeteisInimigo = conjunto_projeteis_01

    }
  ]

-- | Lista de inimigos (onda 5).
inimigos05 :: [Inimigo]
inimigos05 = 

  [

     Inimigo { 

    posicaoInimigo = (5,0),
    direcaoInimigo = Sul,
    vidaInimigo = 300,
    velocidadeInimigo = 1,
    ataqueInimigo = 30.0,
    butimInimigo = 40,
    projeteisInimigo = conjunto_projeteis_01

    },
    Inimigo { 

    posicaoInimigo = (5,0),
    direcaoInimigo = Sul,
    vidaInimigo = 310,
    velocidadeInimigo = 1,
    ataqueInimigo = 30.0,
    butimInimigo = 40,
    projeteisInimigo = conjunto_projeteis_01

    },
    Inimigo { 

    posicaoInimigo = (5,0),
    direcaoInimigo = Sul,
    vidaInimigo = 320,
    velocidadeInimigo = 1,
    ataqueInimigo = 30.0,
    butimInimigo = 40,
    projeteisInimigo = conjunto_projeteis_01

    },
    Inimigo { 

    posicaoInimigo = (5,0),
    direcaoInimigo = Sul,
    vidaInimigo = 330,
    velocidadeInimigo = 1,
    ataqueInimigo = 30.0,
    butimInimigo = 40,
    projeteisInimigo = conjunto_projeteis_01

    }
  ]

-- | Lista de portais.
portais01 :: [Portal]
portais01 = 
 [
   Portal {
     posicaoPortal = (5, 0),  -- Adicionei a vírgula aqui
     ondasPortal = [
       Onda { 
           inimigosOnda = inimigos01,
           cicloOnda = 3,
           tempoOnda = 4,
           entradaOnda = 3
       },
       Onda { 
           inimigosOnda = inimigos02,
           cicloOnda = 3,
           tempoOnda = 5,
           entradaOnda = 20
       },
       Onda { 
           inimigosOnda = inimigos02,
           cicloOnda = 3,
           tempoOnda = 3,
           entradaOnda = 50
       },
       Onda { 
           inimigosOnda = inimigos03,
           cicloOnda = 3,
           tempoOnda = 6,
           entradaOnda = 70
       },
       Onda { 
           inimigosOnda = inimigos03,
           cicloOnda = 3,
           tempoOnda = 3,
           entradaOnda = 100
       },
       Onda { 
           inimigosOnda = inimigos03,
           cicloOnda = 3,
           tempoOnda = 6,
           entradaOnda = 120
       },
       Onda { 
           inimigosOnda = inimigos04,
           cicloOnda = 3,
           tempoOnda = 6,
           entradaOnda = 140
       },
       Onda { 
           inimigosOnda = inimigos05,
           cicloOnda = 3,
           tempoOnda = 6,
           entradaOnda = 160
       },
       Onda { 
           inimigosOnda = inimigos05,
           cicloOnda = 3,
           tempoOnda = 6,
           entradaOnda = 170
       }


     ]  -- Fechando a lista de ondas
   }
 ]

-- | Lista de torres.
torres01 :: [Torre]
torres01 = []

-- | Loja.
loja01 :: Loja
loja01 = [(30,torre_TipoA),(50,torre_TipoB),(100,torre_TipoC)]

-- | Base.
base01 :: Base 
base01 = Base {
  
    vidaBase     = 150.0,
    posicaoBase  = (2,8),
    creditosBase = 50

}

-- | Mapa do jogo.
mapa01 :: Mapa
mapa01 =
    [ [r, a, r, r, r, t, r, r, r],
      [r, a, r, r, r, t, r, r, r], 
      [r, a, r, r, r, t, r, r, r],
      [r, a, a, a, a, t, a, a, r],
      [r, r, r, r, r, t, r, a, r],
      [r, r, r, r, r, t, r, a, r],
      [r, r, t, t, t, t, r, a, r],
      [r, r, t, r, r, r, r, a, r], 
      [r, r, t, r, r, r, r, a, r]
    ]
  where
    t = Terra
    r = Relva
    a = Agua

-- | Estado inicial do jogo.
jogo01 = Jogo
  { 
    baseJogo = base01,
    portaisJogo = portais01,
    torresJogo = torres01,  
    mapaJogo = mapa01,
    inimigosJogo = inimigos01,
    lojaJogo = loja01
  }

-- | Representa os estados possíveis do jogo ImmutableTowers.
data ImmutableTowers 
  =  -- | Menu principal.
    Menu String (Float, Float)
  | -- | Estado inicial do jogo com uma torre selecionada opcionalmente.
    ImmutableTowers { estadoInicial :: Jogo, torreSelecionada :: Maybe TipoTorre }
  | -- | Tela de créditos.
    CreditosEstado
  | -- | Estado final do jogo em caso de derrota.
    GameOver 
  | -- | Estado final do jogo em caso de vitória.
    GameWin 
   
