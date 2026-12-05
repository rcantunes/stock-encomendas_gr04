-- | Núcleo funcional (Fase 2): funções puras escritas com funções de ordem
-- superior (map, filter, folds), composição e tratamento explícito de
-- erros com Maybe e Either.
--
-- Na Fase 1 estas funções eram recursivas explícitas; aqui foram
-- refatoradas para pipelines (ver README, secção "Evolução").
module Domain
  ( -- * Pesquisa
    procurarProduto
  , procurarFornecedor
  , procurarEncomenda
    -- * Consultas
  , valorProduto
  , valorStock
  , abaixoDoMinimo
  , produtosAbaixoMinimo
  , produtosDoFornecedor
  , quantidadeEmEncomenda
  , quantidadeASolicitar
  , totalLinhas
  , totalEncomenda
    -- * Validação
  , validarQuantidade
  , validarLinha
  , validarLinhas
    -- * Alterações de estado
  , ajustarStock
  , receberEncomenda
  , cancelarEncomenda
  , criarEncomenda
    -- * Apresentação
  , descreverErro
  , formatarEuros
  ) where

import Control.Monad (foldM)
import Data.List (find)

import Model

-- ---------------------------------------------------------------
-- Pesquisa (Maybe: o resultado pode não existir)
-- ---------------------------------------------------------------

procurarProduto :: ProdutoId -> [Produto] -> Maybe Produto
procurarProduto i = find ((== i) . prodId)

procurarFornecedor :: FornecedorId -> [Fornecedor] -> Maybe Fornecedor
procurarFornecedor i = find ((== i) . fornId)

procurarEncomenda :: EncomendaId -> [Encomenda] -> Maybe Encomenda
procurarEncomenda i = find ((== i) . encId)

-- ---------------------------------------------------------------
-- Consultas e agregados
-- ---------------------------------------------------------------

-- | Valor em stock de um produto (preço x quantidade), em cêntimos.
valorProduto :: Produto -> Cents
valorProduto p = prodPreco p * prodStock p

-- | Valor total do inventário: soma (fold) dos valores de cada produto.
valorStock :: [Produto] -> Cents
valorStock = sum . map valorProduto

abaixoDoMinimo :: Produto -> Bool
abaixoDoMinimo p = prodStock p < prodStockMinimo p

produtosAbaixoMinimo :: [Produto] -> [Produto]
produtosAbaixoMinimo = filter abaixoDoMinimo

produtosDoFornecedor :: FornecedorId -> [Produto] -> [Produto]
produtosDoFornecedor f = filter ((== f) . prodFornecedor)

-- | Todas as linhas das encomendas que ainda estão Pendentes.
linhasPendentes :: [Encomenda] -> [Linha]
linhasPendentes = concatMap encLinhas . filter ((== Pendente) . encEstado)

-- | Quantidade de um produto já pedida em encomendas Pendentes.
quantidadeEmEncomenda :: ProdutoId -> [Encomenda] -> Int
quantidadeEmEncomenda pid =
  sum . map linhaQtd . filter ((== pid) . linhaProduto) . linhasPendentes

-- | Unidades que faltam pedir para atingir o stock mínimo, tendo em conta
-- o que já está encomendado. Nunca é negativo.
quantidadeASolicitar :: [Encomenda] -> Produto -> Int
quantidadeASolicitar es p = max 0 (prodStockMinimo p - prodStock p - jaPedido)
  where jaPedido = quantidadeEmEncomenda (prodId p) es

-- | Custo de uma lista de linhas; Nothing se algum produto não existir.
-- 'mapM' em Maybe devolve Nothing logo que um elemento for Nothing.
totalLinhas :: [Produto] -> [Linha] -> Maybe Cents
totalLinhas ps ls = fmap sum (mapM custo ls)
  where
    custo l = fmap (\p -> prodPreco p * linhaQtd l)
                   (procurarProduto (linhaProduto l) ps)

totalEncomenda :: [Produto] -> Encomenda -> Maybe Cents
totalEncomenda ps = totalLinhas ps . encLinhas

-- ---------------------------------------------------------------
-- Validação (Either Erro: Left = falhou, Right = valor válido)
-- ---------------------------------------------------------------

-- | A quantidade tem de ser estritamente positiva.
validarQuantidade :: ProdutoId -> Int -> Either Erro Int
validarQuantidade pid q
  | q <= 0    = Left (QuantidadeInvalida pid q)
  | otherwise = Right q

-- | Uma linha é válida se o produto existe e a quantidade é positiva.
validarLinha :: [Produto] -> Linha -> Either Erro Linha
validarLinha ps l =
  case procurarProduto pid ps of
    Nothing -> Left (ProdutoInexistente pid)
    Just _  -> fmap (const l) (validarQuantidade pid (linhaQtd l))
  where pid = linhaProduto l

-- | Valida todas as linhas; falha na primeira inválida ou se não houver linhas.
validarLinhas :: [Produto] -> [Linha] -> Either Erro [Linha]
validarLinhas _  [] = Left EncomendaVazia
validarLinhas ps ls = mapM (validarLinha ps) ls

-- ---------------------------------------------------------------
-- Alterações de estado (devolvem novos valores; nada é mutado)
-- ---------------------------------------------------------------

-- | Soma (ou subtrai, se negativo) unidades ao stock de um produto.
ajustarStock :: ProdutoId -> Int -> [Produto] -> Either Erro [Produto]
ajustarStock pid delta ps =
  case procurarProduto pid ps of
    Nothing -> Left (ProdutoInexistente pid)
    Just alvo
      | prodStock alvo + delta < 0 -> Left (StockInsuficiente pid)
      | otherwise                  -> Right (map (atualizar alvo) ps)
  where
    atualizar alvo p
      | prodId p == pid = p { prodStock = prodStock alvo + delta }
      | otherwise       = p

-- | Aplica as linhas ao stock, uma a uma (fold com Either: pára no 1.º erro).
aplicarLinhas :: [Linha] -> [Produto] -> Either Erro [Produto]
aplicarLinhas ls ps = foldM aplicar ps ls
  where aplicar acc l = ajustarStock (linhaProduto l) (linhaQtd l) acc

atualizarEstado :: EncomendaId -> EstadoEncomenda -> [Encomenda] -> [Encomenda]
atualizarEstado i novo = map muda
  where
    muda e
      | encId e == i = e { encEstado = novo }
      | otherwise    = e

-- | Devolve a encomenda se existir e estiver Pendente.
encomendaPendente :: EncomendaId -> Armazem -> Either Erro Encomenda
encomendaPendente i a =
  case procurarEncomenda i (encomendas a) of
    Nothing -> Left (EncomendaInexistente i)
    Just e
      | encEstado e /= Pendente -> Left (EncomendaNaoPendente i)
      | otherwise               -> Right e

-- | Recebe uma encomenda: valida-a, soma as quantidades ao stock e marca-a
-- como Recebida. Se qualquer passo falhar (Left), nada é alterado.
-- Em notação 'do' sobre Either, o primeiro Left termina logo a função.
receberEncomenda :: EncomendaId -> Armazem -> Either Erro Armazem
receberEncomenda i a = do
  e  <- encomendaPendente i a
  ls <- validarLinhas (produtos a) (encLinhas e)
  ps <- aplicarLinhas ls (produtos a)
  return a { produtos   = ps
           , encomendas = atualizarEstado i Recebida (encomendas a) }

cancelarEncomenda :: EncomendaId -> Armazem -> Either Erro Armazem
cancelarEncomenda i a = do
  e <- encomendaPendente i a
  return a { encomendas = atualizarEstado (encId e) Cancelada (encomendas a) }

-- | Cria uma encomenda Pendente a um fornecedor, com as validações:
-- fornecedor existe, há linhas, produtos existem, quantidades > 0 e
-- todos os produtos pertencem a esse fornecedor.
criarEncomenda :: FornecedorId -> [Linha] -> Armazem -> Either Erro Armazem
criarEncomenda f ls a = do
  _   <- maybe (Left (FornecedorInexistente f)) Right
               (procurarFornecedor f (fornecedores a))
  ls' <- validarLinhas (produtos a) ls
  _   <- mapM (verificarFornecedor f (produtos a)) ls'
  let nova = Encomenda (proximoId (encomendas a)) f ls' Pendente
  return a { encomendas = encomendas a ++ [nova] }

verificarFornecedor :: FornecedorId -> [Produto] -> Linha -> Either Erro Linha
verificarFornecedor f ps l =
  case procurarProduto (linhaProduto l) ps of
    Just p | prodFornecedor p /= f -> Left (ProdutoDeOutroFornecedor (prodId p) f)
    _                              -> Right l

-- | Maior id existente + 1 (fold com max).
proximoId :: [Encomenda] -> EncomendaId
proximoId = (+ 1) . foldr (max . encId) 0

-- ---------------------------------------------------------------
-- Apresentação
-- ---------------------------------------------------------------

-- | Texto legível para cada erro.
descreverErro :: Erro -> String
descreverErro (ProdutoInexistente p)    = "Produto inexistente: " ++ show p
descreverErro (FornecedorInexistente f) = "Fornecedor inexistente: " ++ show f
descreverErro (EncomendaInexistente e)  = "Encomenda inexistente: " ++ show e
descreverErro (EncomendaNaoPendente e)  = "A encomenda " ++ show e ++ " não está pendente"
descreverErro (StockInsuficiente p)     = "Stock insuficiente para o produto " ++ show p
descreverErro (QuantidadeInvalida p q)  =
  "Quantidade inválida (" ++ show q ++ ") para o produto " ++ show p ++ ": tem de ser > 0"
descreverErro EncomendaVazia            = "A encomenda não tem linhas"
descreverErro (ProdutoDeOutroFornecedor p f) =
  "O produto " ++ show p ++ " não pertence ao fornecedor " ++ show f

-- | 1234 -> "12.34 EUR"
formatarEuros :: Cents -> String
formatarEuros c = sinal ++ show euros ++ "." ++ pad (show cents) ++ " EUR"
  where
    sinal = if c < 0 then "-" else ""
    (euros, cents) = abs c `divMod` 100
    pad s = if length s < 2 then '0' : s else s
