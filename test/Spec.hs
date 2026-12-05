module Main (main) where

import Control.Monad (unless)
import Data.List (isInfixOf)
import System.Exit (exitFailure)

import Model
import Domain
import Reports
import DadosTeste

data Resultado = Resultado String Bool

teste :: String -> Bool -> Resultado
teste = Resultado

a :: Armazem
a = armazemExemplo

ids :: [Produto] -> [ProdutoId]
ids = map prodId

stockDe :: ProdutoId -> Armazem -> Maybe Int
stockDe i x = fmap prodStock (procurarProduto i (produtos x))

estadoDe :: EncomendaId -> Armazem -> Maybe EstadoEncomenda
estadoDe i x = fmap encEstado (procurarEncomenda i (encomendas x))

-- | Compara só o erro (ignora o armazém devolvido no Right).
erroDe :: Either Erro b -> Maybe Erro
erroDe (Left e)  = Just e
erroDe (Right _) = Nothing

produto :: ProdutoId -> Produto
produto i = case procurarProduto i (produtos a) of
  Just p  -> p
  Nothing -> error "produto de teste inexistente"

-- Armazém com encomendas com quantidades inválidas "escondidas" nos dados
aInvalido :: Armazem
aInvalido = a { encomendas = encomendas a ++
  [ Encomenda 10 1 [Linha 1 0]               Pendente
  , Encomenda 11 1 [Linha 1 (-5)]            Pendente
  , Encomenda 12 1 [Linha 1 5, Linha 99 3]   Pendente
  , Encomenda 13 1 []                        Pendente
  ] }

testes :: [Resultado]
testes =
  -- Pesquisa
  [ teste "procurarProduto existente"    (fmap prodNome (procurarProduto 3 (produtos a)) == Just "Caderno A4")
  , teste "procurarProduto inexistente"  (procurarProduto 99 (produtos a) == Nothing)
  , teste "procurarProduto lista vazia"  (procurarProduto 1 [] == Nothing)
  , teste "procurarFornecedor"           (fmap fornNome (procurarFornecedor 4 (fornecedores a)) == Just "TechPorto")
  , teste "procurarEncomenda"            (fmap encFornecedor (procurarEncomenda 2 (encomendas a)) == Just 4)

  -- Agregados (map/filter/fold)
  , teste "valorStock"                   (valorStock (produtos a) == 89*120 + 349*15 + 199*40 + 799*5 + 105*80 + 450*8 + 120*4)
  , teste "valorStock vazio"             (valorStock [] == 0)
  , teste "abaixo do mínimo"             (ids (produtosAbaixoMinimo (produtos a)) == [2,4,6,7])
  , teste "abaixo do mínimo: vazio"      (null (produtosAbaixoMinimo []))
  , teste "produtos do fornecedor 1"     (ids (produtosDoFornecedor 1 (produtos a)) == [1,5])
  , teste "produtos de fornecedor sem produtos" (null (produtosDoFornecedor 99 (produtos a)))
  , teste "qtd em encomenda (pendente)"  (quantidadeEmEncomenda 4 (encomendas a) == 20)
  , teste "qtd ignora recebidas"         (quantidadeEmEncomenda 1 (encomendas a) == 0)
  , teste "qtd sem encomendas"           (quantidadeEmEncomenda 4 [] == 0)
  , teste "a solicitar: coberto por encomenda" (quantidadeASolicitar (encomendas a) (produto 4) == 0)
  , teste "a solicitar: sem encomendas"  (quantidadeASolicitar [] (produto 2) == 5)
  , teste "a solicitar: produto 6"       (quantidadeASolicitar (encomendas a) (produto 6) == 17)
  , teste "a solicitar: stock acima do mínimo" (quantidadeASolicitar (encomendas a) (produto 1) == 0)
  , teste "totalEncomenda 2"             ((procurarEncomenda 2 (encomendas a) >>= totalEncomenda (produtos a)) == Just (799*20 + 199*5))
  , teste "totalLinhas produto inválido" (totalLinhas (produtos a) [Linha 99 1] == Nothing)
  , teste "totalLinhas vazio"            (totalLinhas (produtos a) [] == Just 0)

  -- Validação / quantidades inválidas
  , teste "validarQuantidade zero"       (validarQuantidade 1 0 == Left (QuantidadeInvalida 1 0))
  , teste "validarQuantidade negativa"   (validarQuantidade 1 (-3) == Left (QuantidadeInvalida 1 (-3)))
  , teste "validarQuantidade válida"     (validarQuantidade 1 5 == Right 5)
  , teste "validarLinha válida"          (validarLinha (produtos a) (Linha 1 5) == Right (Linha 1 5))
  , teste "validarLinha produto inexistente" (validarLinha (produtos a) (Linha 99 5) == Left (ProdutoInexistente 99))
  , teste "validarLinha quantidade 0"    (validarLinha (produtos a) (Linha 1 0) == Left (QuantidadeInvalida 1 0))
  , teste "validarLinhas vazia"          (validarLinhas (produtos a) [] == Left EncomendaVazia)
  , teste "validarLinhas falha na inválida" (validarLinhas (produtos a) [Linha 1 5, Linha 2 (-1)] == Left (QuantidadeInvalida 2 (-1)))
  , teste "validarLinhas válidas"        (validarLinhas (produtos a) [Linha 1 5, Linha 2 1] == Right [Linha 1 5, Linha 2 1])

  -- ajustarStock
  , teste "ajustarStock positivo"        (fmap (map prodStock) (ajustarStock 4 10 (produtos a)) == Right [120,15,40,15,80,8,4])
  , teste "ajustarStock até zero"        (fmap (map prodStock) (ajustarStock 4 (-5) (produtos a)) == Right [120,15,40,0,80,8,4])
  , teste "ajustarStock insuficiente"    (ajustarStock 4 (-6) (produtos a) == Left (StockInsuficiente 4))
  , teste "ajustarStock inexistente"     (ajustarStock 99 1 (produtos a) == Left (ProdutoInexistente 99))

  -- receberEncomenda
  , teste "receber 1: stock"             (fmap (stockDe 2) (receberEncomenda 1 a) == Right (Just 25))
  , teste "receber 1: estado Recebida"   (fmap (estadoDe 1) (receberEncomenda 1 a) == Right (Just Recebida))
  , teste "receber 2: duas linhas"       (fmap (\x -> (stockDe 4 x, stockDe 3 x)) (receberEncomenda 2 a) == Right (Just 25, Just 45))
  , teste "receber já recebida (seed)"   (erroDe (receberEncomenda 3 a) == Just (EncomendaNaoPendente 3))
  , teste "receber DUAS VEZES"           (erroDe (receberEncomenda 1 a >>= receberEncomenda 1) == Just (EncomendaNaoPendente 1))
  , teste "receber duas vezes: stock só sobe 1 vez" (fmap (stockDe 2) (receberEncomenda 1 a) == Right (Just 25))
  , teste "receber inexistente"          (erroDe (receberEncomenda 99 a) == Just (EncomendaInexistente 99))
  , teste "receber com qtd 0"            (erroDe (receberEncomenda 10 aInvalido) == Just (QuantidadeInvalida 1 0))
  , teste "receber com qtd negativa"     (erroDe (receberEncomenda 11 aInvalido) == Just (QuantidadeInvalida 1 (-5)))
  , teste "receber com produto inexistente" (erroDe (receberEncomenda 12 aInvalido) == Just (ProdutoInexistente 99))
  , teste "receber sem linhas"           (erroDe (receberEncomenda 13 aInvalido) == Just EncomendaVazia)
  , teste "receber falhada não altera o original" (stockDe 1 aInvalido == stockDe 1 a)

  -- cancelarEncomenda
  , teste "cancelar encomenda"           (fmap (estadoDe 2) (cancelarEncomenda 2 a) == Right (Just Cancelada))
  , teste "cancelar não altera stock"    (fmap produtos (cancelarEncomenda 2 a) == Right (produtos a))
  , teste "cancelar recebida falha"      (erroDe (cancelarEncomenda 3 a) == Just (EncomendaNaoPendente 3))
  , teste "cancelar inexistente"         (erroDe (cancelarEncomenda 99 a) == Just (EncomendaInexistente 99))
  , teste "cancelada deixa de contar como pedida" (fmap (\x -> quantidadeEmEncomenda 4 (encomendas x)) (cancelarEncomenda 2 a) == Right 0)

  -- criarEncomenda
  , teste "criar: válida"                (fmap (length . encomendas) (criarEncomenda 2 [Linha 7 8] a) == Right 4)
  , teste "criar: id seguinte e Pendente" (fmap (\x -> (fmap encId (procurarEncomenda 4 (encomendas x)), estadoDe 4 x)) (criarEncomenda 2 [Linha 7 8] a) == Right (Just 4, Just Pendente))
  , teste "criar: quantidade 0"          (erroDe (criarEncomenda 3 [Linha 6 0] a) == Just (QuantidadeInvalida 6 0))
  , teste "criar: quantidade negativa"   (erroDe (criarEncomenda 3 [Linha 6 (-5)] a) == Just (QuantidadeInvalida 6 (-5)))
  , teste "criar: sem linhas"            (erroDe (criarEncomenda 3 [] a) == Just EncomendaVazia)
  , teste "criar: produto inexistente"   (erroDe (criarEncomenda 3 [Linha 99 1] a) == Just (ProdutoInexistente 99))
  , teste "criar: fornecedor inexistente" (erroDe (criarEncomenda 99 [Linha 6 1] a) == Just (FornecedorInexistente 99))
  , teste "criar: produto de outro fornecedor" (erroDe (criarEncomenda 1 [Linha 2 1] a) == Just (ProdutoDeOutroFornecedor 2 1))
  , teste "criar: passa a contar como pedida" (fmap (quantidadeEmEncomenda 7 . encomendas) (criarEncomenda 2 [Linha 7 8] a) == Right 8)

  -- Relatórios
  , teste "itensReposicao: produtos 6 e 7" (ids (map irProduto (itensReposicao a)) == [6,7])
  , teste "itensReposicao: quantidades"  (map irQuantidade (itensReposicao a) == [17,8])
  , teste "relatório: fornecedores 2 e 3" (map (fornId . rfFornecedor) (relatorioReposicao a) == [2,3])
  , teste "relatório: totais"            (map rfTotal (relatorioReposicao a) == [8*120, 17*450])
  , teste "relatório: encomendar remove fornecedor" (fmap (map (fornId . rfFornecedor) . relatorioReposicao) (criarEncomenda 2 [Linha 7 8] a) == Right [3])
  , teste "relatório: tudo coberto fica vazio" (fmap (null . relatorioReposicao) (criarEncomenda 2 [Linha 7 8] a >>= criarEncomenda 3 [Linha 6 17]) == Right True)
  , teste "relatório: armazém vazio"     (null (relatorioReposicao (Armazem [] [] [])))
  , teste "formatarRelatorio vazio"      (formatarRelatorio [] == "Nenhuma reposição necessária.\n")
  , teste "formatarRelatorio conteúdo"   ("Limpeza Total" `isInfixOf` formatarRelatorio (relatorioReposicao a))
  , teste "valorPorCategoria Alimentar"  (lookup Alimentar (valorPorCategoria (produtos a)) == Just (89*120 + 105*80))
  , teste "valorPorCategoria soma = valorStock" (sum (map snd (valorPorCategoria (produtos a))) == valorStock (produtos a))
  , teste "valorPorCategoria: todas as categorias" (length (valorPorCategoria (produtos a)) == length [minBound .. maxBound :: Categoria])
  , teste "top 2 por valor"              (ids (topProdutosPorValor 2 (produtos a)) == [1,5])
  , teste "top 0"                        (null (topProdutosPorValor 0 (produtos a)))
  , teste "top maior que a lista"        (length (topProdutosPorValor 100 (produtos a)) == 7)
  , teste "formatarEncomenda mostra nomes" ("20 x Pen USB 64GB" `isInfixOf` formatarEncomenda (produtos a) (encomendas a !! 1))

  -- Apresentação
  , teste "formatarEuros"                (formatarEuros 1234 == "12.34 EUR")
  , teste "formatarEuros cêntimos < 10"  (formatarEuros 705 == "7.05 EUR")
  , teste "formatarEuros zero"           (formatarEuros 0 == "0.00 EUR")
  , teste "descreverErro"                ("3" `isInfixOf` descreverErro (EncomendaNaoPendente 3))
  ]

main :: IO ()
main = do
  let falhas = [n | Resultado n False <- testes]
  mapM_ (\n -> putStrLn ("FALHOU: " ++ n)) falhas
  putStrLn (show (length testes - length falhas) ++ "/" ++ show (length testes) ++ " testes passaram")
  unless (null falhas) exitFailure
