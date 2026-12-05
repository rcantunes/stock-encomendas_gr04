# Perguntas prováveis e respostas (GR04 — Stock e Encomendas)

## 1. Como é que `Linha` liga uma encomenda a um produto?

```haskell
data Linha = Linha { linhaProduto :: ProdutoId, linhaQtd :: Int }
data Encomenda = Encomenda { ..., encLinhas :: [Linha], ... }
```

Uma `Encomenda` não guarda produtos; guarda uma lista de `Linha`. Cada `Linha`
guarda o **id** do produto (`linhaProduto`) e a **quantidade** pedida
(`linhaQtd`). É uma relação "muitos para muitos" modelada por referência:
uma encomenda tem vários produtos, e um produto pode estar em várias encomendas.

Para obter o produto real usa-se `procurarProduto (linhaProduto l) produtos`,
que devolve `Maybe Produto` (pode não existir).

Demonstração: secção 1 do `cabal run stock-encomendas`.

## 2. Demonstrar `receberEncomenda` e o caso de receber duas vezes

No GHCi (`cabal repl`):

```haskell
import DadosTeste
import Domain
import Model

let a = armazemExemplo
let r1 = receberEncomenda 1 a      -- Right (...): stock do produto 2 passa de 15 para 25
fmap (fmap prodStock . procurarProduto 2 . produtos) r1   -- Right (Just 25)
r1 >>= receberEncomenda 1          -- Left (EncomendaNaoPendente 1)
```

Porquê: a 1.ª vez a encomenda está `Pendente`; a função soma as quantidades ao
stock e marca-a `Recebida`. À 2.ª vez a encomenda já está `Recebida`, por isso
`encomendaPendente` devolve `Left (EncomendaNaoPendente 1)` e o stock **não**
é somado outra vez (não há duplicação).

Também se recusa receber encomendas com quantidades inválidas (0 ou negativas),
produtos inexistentes ou sem linhas.

## 3. O que significam `Left` e `Right`?

`Either Erro Armazem` é um tipo com dois casos:

- `Left erro`: a operação **falhou**; o valor guarda o motivo (tipo `Erro`).
- `Right valor`: a operação **correu bem**; o valor é o resultado (novo `Armazem`).

Por convenção, `Right` é o lado "certo" (right = correto). Em `do`-notation
sobre `Either`, o primeiro `Left` interrompe a função e é devolvido; se tudo
for `Right`, a função continua. Assim as funções são **totais** (nunca rebentam)
e o erro é um valor que se pode testar.

`Maybe` é a versão sem motivo: `Nothing` (não existe) ou `Just x`.
Usamos `Maybe` para pesquisas e `Either` quando o motivo do erro interessa.

## 4. O que mudou da Fase 1 para a Fase 2?

| Função | Fase 1 | Fase 2 |
|---|---|---|
| `procurarProduto` | recursão explícita | `find ((== i) . prodId)` |
| `valorStock` | recursão explícita | `sum . map valorProduto` |
| `produtosAbaixoMinimo` | recursão explícita | `filter abaixoDoMinimo` |
| `quantidadeEmEncomenda` | 2 funções recursivas | `sum . map linhaQtd . filter ... . linhasPendentes` |
| `ajustarStock` | recursão + `Either String` | `map` + `Either Erro` |
| aplicar linhas | recursão | `foldM` (fold em `Either`) |
| erros | `String` | tipo `Erro` (testável) |
| novo | — | validação, `criarEncomenda`, relatório por fornecedor, estatísticas |

## 5. Onde estão map / filter / fold?

- `map`: `valorStock`, `atualizarEstado`, `ajustarStock`, `relatorioReposicao`
- `filter`: `produtosAbaixoMinimo`, `produtosDoFornecedor`, `itensReposicao`
- fold: `sum` (em `valorStock`), `foldr` (em `totalReposicao`, `proximoId`), `foldM` (em `aplicarLinhas`)
- composição (`.`): `quantidadeEmEncomenda`, `linhasPendentes`, `totalEncomenda`
