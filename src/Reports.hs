-- | Relatórios e estatísticas (puros): devolvem dados ou texto,
-- nunca imprimem. Quem imprime é o Main.
module Reports
  ( ItemReposicao(..)
  , RelatorioFornecedor(..)
  , itensReposicao
  , relatorioReposicao
  , formatarRelatorio
  , valorPorCategoria
  , topProdutosPorValor
  , formatarEncomenda
  ) where

import Data.List (intercalate, sortBy)
import Data.Ord (Down(..), comparing)

import Model
import Domain

-- | Um produto a repor: quanto pedir e quanto custa.
data ItemReposicao = ItemReposicao
  { irProduto    :: Produto
  , irQuantidade :: Int
  , irCusto      :: Cents
  } deriving (Show, Eq)

-- | Tudo o que se deve pedir a um fornecedor.
data RelatorioFornecedor = RelatorioFornecedor
  { rfFornecedor :: Fornecedor
  , rfItens      :: [ItemReposicao]
  , rfTotal      :: Cents
  } deriving (Show, Eq)

-- | Produtos que precisam de reposição (já descontadas as encomendas pendentes).
itensReposicao :: Armazem -> [ItemReposicao]
itensReposicao a = filter ((> 0) . irQuantidade) (map item (produtos a))
  where
    item p = let q = quantidadeASolicitar (encomendas a) p
             in ItemReposicao p q (q * prodPreco p)

totalReposicao :: [ItemReposicao] -> Cents
totalReposicao = foldr ((+) . irCusto) 0

-- | Relatório de reposição agrupado por fornecedor.
-- Só aparecem fornecedores com algo a repor.
relatorioReposicao :: Armazem -> [RelatorioFornecedor]
relatorioReposicao a =
  filter (not . null . rfItens) (map relatorio (fornecedores a))
  where
    itens = itensReposicao a
    relatorio f =
      let is = filter ((== fornId f) . prodFornecedor . irProduto) itens
      in RelatorioFornecedor f is (totalReposicao is)

-- | Valor do stock por categoria (todas as categorias aparecem).
valorPorCategoria :: [Produto] -> [(Categoria, Cents)]
valorPorCategoria ps = map porCategoria [minBound .. maxBound]
  where
    porCategoria c = (c, valorStock (filter ((== c) . prodCategoria) ps))

-- | Ranking: os n produtos com maior valor em stock.
topProdutosPorValor :: Int -> [Produto] -> [Produto]
topProdutosPorValor n = take n . sortBy (comparing (Down . valorProduto))

-- ---------------------------------------------------------------
-- Texto
-- ---------------------------------------------------------------

formatarRelatorio :: [RelatorioFornecedor] -> String
formatarRelatorio [] = "Nenhuma reposição necessária.\n"
formatarRelatorio rs = unlines (intercalate [""] (map formatarFornecedor rs))

formatarFornecedor :: RelatorioFornecedor -> [String]
formatarFornecedor r =
  ("Fornecedor: " ++ fornNome f ++ " <" ++ fornContacto f ++ ">")
    : map linha (rfItens r)
    ++ ["  Total a pagar: " ++ formatarEuros (rfTotal r)]
  where
    f = rfFornecedor r
    linha i = "  - " ++ prodNome (irProduto i)
              ++ ": " ++ show (irQuantidade i) ++ " un x "
              ++ formatarEuros (prodPreco (irProduto i))
              ++ " = " ++ formatarEuros (irCusto i)

-- | Mostra uma encomenda com o nome dos produtos: é aqui que se vê que
-- cada 'Linha' aponta para um produto através do seu id.
formatarEncomenda :: [Produto] -> Encomenda -> String
formatarEncomenda ps e =
  "Encomenda " ++ show (encId e) ++ " (fornecedor " ++ show (encFornecedor e)
  ++ ", " ++ show (encEstado e) ++ "): "
  ++ intercalate ", " (map linha (encLinhas e))
  where
    linha l = show (linhaQtd l) ++ " x "
              ++ maybe ("produto " ++ show (linhaProduto l) ++ " (desconhecido)")
                       prodNome (procurarProduto (linhaProduto l) ps)
