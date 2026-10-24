<div align="center">

# 🏰 Immutable Towers

**Um jogo de *tower defense* em Haskell puro, com gráficos em [Gloss](https://hackage.haskell.org/package/gloss).**

Constrói torres, gere os teus créditos e defende a base contra 9 ondas de inimigos.

[![Haskell](https://img.shields.io/badge/Haskell-GHC%209.4.8-5e5086?logo=haskell&logoColor=white)](https://www.haskell.org/ghc/)
[![Cabal](https://img.shields.io/badge/Cabal-3.4%2B-5e5086)](https://www.haskell.org/cabal/)
[![Gloss](https://img.shields.io/badge/gr%C3%A1ficos-Gloss%201.13-2e7d32)](https://hackage.haskell.org/package/gloss)
[![Testes](https://img.shields.io/badge/testes-HUnit-blue)](https://hackage.haskell.org/package/HUnit)
[![UMinho](https://img.shields.io/badge/UMinho-LI1%202024%2F25-b71c1c)](https://www.uminho.pt)

</div>

---

## Índice

- [Sobre o projeto](#sobre-o-projeto)
- [Como se joga](#como-se-joga)
- [Instalação](#instalação)
- [Execução](#execução)
- [Arquitetura](#arquitetura)
- [Desenvolvimento](#desenvolvimento)
- [Limitações conhecidas](#limitações-conhecidas)
- [Autores](#autores)

---

## Sobre o projeto

O **Immutable Towers** foi desenvolvido no âmbito da unidade curricular de
**Laboratórios de Informática I** (Universidade do Minho, ano letivo 2024/25).

O nome vem da própria linguagem: em Haskell, o estado do jogo nunca é alterado.
Cada *frame* produz um **novo** estado a partir do anterior através de funções
puras. A única parte com efeitos (`IO`) é o arranque, que carrega os sprites e
entrega o ciclo do jogo ao Gloss.

### Funcionalidades

- 🗺️ **Mapa em grelha** com três tipos de terreno: relva (onde se constrói), terra (o caminho dos inimigos) e água (decorativa).
- 🛒 **Loja** com três torres de custo, dano e alcance diferentes.
- 👾 **9 ondas** de inimigos que vão ficando mais rápidos, mais resistentes e mais perigosos.
- 💰 **Economia**: cada inimigo derrotado dá créditos (*butim*) para gastar em novas torres.
- 🧭 **Interface completa**: menu principal, ecrã de créditos, HUD com vida e créditos da base, e ecrãs de vitória e derrota com opção de reiniciar.
- ✅ **Validação do estado do jogo** (Tarefa 1): terrenos, sobreposição de entidades, ondas ativas e normalização de projéteis.

---

## Como se joga

1. No menu principal, escolhe **Jogar**.
2. Na loja (à esquerda), clica em **Comprar** numa torre que consigas pagar. Os botões ficam verdes quando tens créditos suficientes.
3. Clica numa célula de **relva** livre para construir a torre.
4. Os inimigos saem do portal e seguem o caminho de terra até à base. Cada inimigo que lá chega tira-lhe vida.
5. **Ganhas** quando derrotares todas as ondas. **Perdes** quando a vida da base chegar a zero.

| Ação                    | Controlo                       |
| ----------------------- | ------------------------------ |
| Navegar nos menus       | Rato (clique esquerdo)         |
| Comprar e colocar torre | Clique na loja, depois no mapa |
| Sair do jogo            | `Esc` ou **Sair** no menu      |

### Valores de referência

| Parâmetro              | Valor      |
| ---------------------- | ---------- |
| Vida inicial da base   | 150        |
| Créditos iniciais      | 50         |
| Preço das torres       | 50, 100 e 200 créditos |
| Ondas                  | 9 (com intervalos de 3 a 170 s até entrarem) |
| Vida dos inimigos      | de 5 (1.ª onda) a 330 (última onda) |

---

## Instalação

### Requisitos

| Ferramenta | Versão testada | Notas |
| ---------- | -------------- | ----- |
| [GHC](https://www.haskell.org/ghc/) | 9.4.8 | O `.cabal` exige `base ^>=4.17`, ou seja, GHC 9.4.x |
| [cabal-install](https://www.haskell.org/cabal/) | 3.10.3 | Qualquer versão ≥ 3.4 |
| freeglut | 3.x | Biblioteca de sistema usada pelo Gloss |

A forma mais simples de instalar o GHC e o Cabal é o [GHCup](https://www.haskell.org/ghcup/):

```bash
curl --proto '=https' --tlsv1.2 -sSf https://get-ghcup.haskell.org | sh
ghcup install ghc 9.4.8 && ghcup set ghc 9.4.8
```

O Gloss precisa da biblioteca **freeglut**:

```bash
# Debian / Ubuntu
sudo apt install freeglut3-dev

# Fedora
sudo dnf install freeglut-devel

# Arch Linux
sudo pacman -S freeglut
```

No macOS, o GLUT já vem com o sistema. No Windows, coloca o `freeglut.dll` junto do executável ou no `PATH`.

### Obter o código

```bash
git clone https://github.com/eyboss202/Immutable-Towers.git
cd Immutable-Towers
cabal update
cabal build
```

---

## Execução

> [!IMPORTANT]
> Corre o jogo **a partir da raiz do repositório**. Os sprites são carregados por
> caminhos relativos (`sprites/*.bmp`) e o jogo falha ao arrancar se não os encontrar.

```bash
cabal run --verbose=0
```

O jogo abre em ecrã inteiro e foi pensado para uma resolução de **1920×1080**.

---

## Arquitetura

O projeto divide-se em três componentes Cabal:

```
Immutable-Towers/
├── lib/                    # Biblioteca: lógica do jogo, sem gráficos
│   ├── LI12425.hs          # Tipos base fornecidos pela equipa docente
│   ├── Tarefa1.hs          # Invariantes: validação do estado do jogo
│   ├── Tarefa2.hs          # Alcance, impacto de projéteis, ondas, fim de jogo
│   └── Tarefa3.hs          # Mecânica: avanço do jogo no tempo
├── app/                    # Executável: o jogo jogável
│   ├── Main.hs             # Carrega os sprites e arranca o ciclo do Gloss
│   ├── ImmutableTowers.hs  # Tipos, nível (mapa, ondas, loja) e estados do jogo
│   ├── Desenhar.hs         # Renderização: mapa, entidades, HUD e menus
│   ├── Eventos.hs          # Input: menus, loja e colocação de torres
│   ├── Tempo.hs            # Atualização por frame: movimento, dano e ondas
│   └── FuncsBase.hs        # Auxiliares de UI e validações reutilizadas
├── test/                   # Suite de testes HUnit
├── sprites/                # Sprites em BMP (100×100 por célula)
└── immutable-towers.cabal
```

### Ciclo do jogo

O jogo usa a função `play` do Gloss, que corre a 60 FPS e liga três funções puras:

```
      rato (Event)                Δt (1/60 s)
           │                           │
           ▼                           ▼
     reageEventos                 reageTempo
           │                           │
           └─────────►  estado  ◄──────┘
                          │
                          ▼
                     desenharMain ─────► ecrã
```

O estado é do tipo `ImmutableTowers`, uma máquina de estados com cinco ecrãs:

```haskell
data ImmutableTowers
  = Menu String (Float, Float)                     -- menu principal
  | ImmutableTowers { estadoInicial    :: Jogo      -- jogo a decorrer
                    , torreSelecionada :: Maybe TipoTorre }
  | CreditosEstado                                 -- ecrã de créditos
  | GameOver                                       -- derrota
  | GameWin                                        -- vitória
```

Em cada *tick*, `atualizaJogo` aplica por esta ordem:

1. **Torres**: atualiza o ciclo de disparo.
2. **Dano**: inimigos ao alcance perdem vida e os derrotados dão créditos à base.
3. **Movimento**: os inimigos avançam e os que chegam à base tiram-lhe vida.
4. **Portais**: as ondas avançam no tempo e libertam novos inimigos.

---

## Desenvolvimento

### Testes

```bash
cabal test                      # corre a suite HUnit
cabal test --enable-coverage    # gera também um relatório de cobertura (HPC)
```

### Doctests

Os exemplos da documentação podem ser executados como testes com o
[`doctest`](https://hackage.haskell.org/package/doctest):

```bash
cabal install doctest
cabal repl --build-depends=QuickCheck,doctest --with-ghc=doctest --verbose=0
```

### Documentação

A API está documentada com comentários [Haddock](https://haskell-haddock.readthedocs.io/):

```bash
cabal haddock
```

A documentação HTML fica em `dist-newstyle/build/x86_64-linux/ghc-9.4.8/immutable-towers-0.0.0.0/doc/html/immutable-towers/`.

### REPL

```bash
cabal repl                      # GHCi com a biblioteca carregada
```

---

## Limitações conhecidas

- A suite de testes ainda só tem casos de exemplo. Os testes reais das Tarefas 1 a 3 ainda não foram escritos.
- `caminhoParaBase` (Tarefa 1) devolve sempre `True`. A verificação de caminho entre portal e base ainda não está implementada.
- No executável, o dano das torres é aplicado a cada *frame* a todos os inimigos ao alcance. O ciclo de disparo, a rajada e os efeitos dos projéteis (fogo, gelo e resina) estão implementados na biblioteca (`Tarefa2.atingeInimigo`), mas o jogo ainda não os usa.
- O percurso dos inimigos está fixo para o mapa incluído. Não há *pathfinding* genérico.
- Há apenas um nível, definido em `app/ImmutableTowers.hs`.

---

## Autores

| Nome                   | Número  | Contacto                    |
| ---------------------- | ------- | --------------------------- |
| Francisco Sousa Santos | a110686 | a110686@alunos.uminho.pt    |
| Tomás Barbosa Dias     | a109766 | a109766@alunos.uminho.pt    |

O módulo `LI12425` (tipos de dados base) foi fornecido pela equipa docente de
LI1: Nelson Estevão, Olga Pacheco, Pedro Peixoto e Xavier Pinho.

---

<div align="center">
<sub>Projeto académico desenvolvido para Laboratórios de Informática I · Universidade do Minho · 2024/25</sub>
</div>
