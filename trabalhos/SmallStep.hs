-- Definição das árvore sintática para representação dos programas:

data E = Num Int
      |Var String
      |Soma E E
      |Sub E E
      |Mult E E
   deriving(Eq,Show)

data B = TRUE
      | FALSE
      | Not B
      | And B B
      | Or  B B
      | Leq E E
      | Igual E E           -- verifica se duas expressões aritméticas são iguais
   deriving(Eq,Show)

data C = While B C
    | If B C C
    | Seq C C
    | Atrib E E
    | Skip
    | SevenTimes C          -- Executa o comando C 7 vezes
    | DoWhile C B           -- Do C While B: executa C enquanto B avalie para verdadeiro
    | DuplaAtrib E E E E    -- recebe 2 variáveis e 2 expressões (DuplaATrib (Var v1) (Var v2) e1 e2) e faz v1:=e1 e v2:=e2
    | AtribCond B E E E     -- AtribCond b (Var v1) e1 e2: se b for verdade, então faz v1:e1, se B for falso faz v1:=e2
    | Swap E E              -- swap(x,y): troca o conteúdo das variáveis x e y 
    | Unless B C C          -- Unless B C1 C2: se B avalia para falso, então executa C1, caso contrário, executa C2
    | Assert B C            -- caso B avalie para True então executa C. Caso contrário, não faz nada
   deriving(Eq,Show)         

-----------------------------------------------------
-----
----- As próximas funções, servem para manipular a memória (sigma)
-----
------------------------------------------------


-- A próxima linha de código diz que o tipo memória é equivalente a uma lista de tuplas, onde o
-- primeiro elemento da tupla é uma String (nome da variável) e o segundo um Inteiro (conteúdo da variável):
type Memoria = [(String,Int)]

exSigma :: Memoria
exSigma = [ ("x", 10), ("temp",0), ("y",0)]

-- A função procuraVar recebe uma memória, o nome de uma variável e retorna o conteúdo dessa variável na memória. 
-- Exemplo:
--
-- *Main> procuraVar exSigma "x"
-- 10
procuraVar :: Memoria -> String -> Int
procuraVar [] s = error ("Variavel " ++ s ++ " nao definida no estado") -- se recebe lista vazia retorna erro
procuraVar ((s,i):xs) v -- x=(s,i), par string,int. xs=cauda da lista. v nome em string da variavel
    | s == v     = i
    | otherwise  = procuraVar xs v


-- A função mudaVar, recebe uma memória, o nome de uma variável e um novo conteúdo para essa variável e 
-- devolve uma nova memória modificada com a varíável contendo o novo conteúdo. 
--
-- *Main> mudaVar exSigma "temp" 20
-- [("x",10),("temp",20),("y",0)]

mudaVar :: Memoria -> String -> Int -> Memoria -- essa chamada é equivalente a operação exSigma[temp->20]
mudaVar [] v n = error ("Variavel " ++ v ++ " nao definida no estado")
mudaVar ((s,i):xs) v n
    | s == v     = ((s,n):xs)
    | otherwise  = (s,i) : mudaVar xs v n -- constroi uma lista com os pares que não deram certo + a chamada pros outros pares


-------------------------------------
---
--- Completar os casos comentados das seguintes funções:
---
---------------------------------

smallStepE :: (E, Memoria) -> (E, Memoria)
smallStepE (Var x, mem) = (Num (procuraVar mem x), mem) -- recebe E(str, int) devolve E(Num, int). memória acompanha

-- --------------------------------------------------------------------------------------
-- Implementação da regra mais específica pra mais geral (pq o haskell avalia de cima pra baixo)
smallStepE (Soma (Num n1) (Num n2), mem) = (Num (n1 + n2), mem) -- soma 3

smallStepE (Soma (Num n) e, mem) =      -- soma 2
    let (el,meml) = smallStepE (e, mem) -- guarda em elinha e memlinha o resultado da avaliação de e
    in (Soma (Num n) el, meml)          -- retorna o par (num, expr) com a memória modificada q pode ser (num, num) e ir pra soma3

smallStepE (Soma e1 e2,mem) =           -- soma 1
    let (el,meml) = smallStepE (e1,mem) -- avalia a primeira expressão do par de (E, E)
    in (Soma el e2, meml)               -- retorna o par (expr, expr) que pode ser (num, expr) e ir pra soma2
-- --------------------------------------------------------------------------------------

-- --------------------------------------------------------------------------------------
smallStepE (Mult (Num n1) (Num n2), mem) = (Num (n1 * n2), mem) -- mult3

smallStepE (Mult (Num n) e, mem) =      -- mult2
    let (el,meml) = smallStepE (e,mem)
    in (Mult (Num n) el, meml)

smallStepE (Mult e1 e2,mem) =           -- mult1
    let (el,meml) = smallStepE (e1,mem)
    in (Mult el e2, meml)
-- --------------------------------------------------------------------------------------

-- --------------------------------------------------------------------------------------
smallStepE (Sub (Num n1) (Num n2), s) = (Num (n1 - n2), s)

smallStepE (Sub (Num n) e, s) = 
   let (el, sl) = smallStepE (e, s)
   in (Sub (Num n) el, sl)

smallStepE (Sub e1 e2, s) = 
   let (el, sl) = smallStepE (e1, s) 
   in (Sub el e2, sl)
-- --------------------------------------------------------------------------------------

-- --------------------------------------------------------------------------------------
-- semântica booleana
smallStepB :: (B,Memoria) -> (B, Memoria)

smallStepB (Not TRUE, s) = (FALSE, s)

smallStepB (Not FALSE, s) = (TRUE, s)

smallStepB (Not b, s) = 
   let (bl, sl) = smallStepB(b, s)
   in (Not bl, sl)
-- --------------------------------------------------------------------------------------

-- --------------------------------------------------------------------------------------
smallStepB (And FALSE b, s) = (FALSE, s)

smallStepB (And TRUE b, s) = smallStepB(b, s)

smallStepB (And b1 b2, s) =
   let (bl, sl) = smallStepB(b1, s)
   in (And bl b2, sl)
-- --------------------------------------------------------------------------------------

-- --------------------------------------------------------------------------------------
smallStepB (Or TRUE b, s) = (TRUE, s)

smallStepB (Or FALSE b, s) = smallStepB(b, s)

smallStepB (Or b1 b2, s) =
   let (bl, sl) = smallStepB(b1, s)
   in (Or bl b2, sl)
-- --------------------------------------------------------------------------------------

-- --------------------------------------------------------------------------------------
smallStepB (Leq (Num n1) (Num n2), s) 
    | (n1 <= n2) = (TRUE, s) 
    | otherwise = (FALSE, s)

smallStepB (Leq (Num n) e, s) = 
   let (el, sl) = smallStepE(e, s)
   in (Leq (Num n) el, sl)

smallStepB (Leq e1 e2, s) = 
   let (el, sl) = smallStepE(e1, s)
   in (Leq el e2, sl)
-- --------------------------------------------------------------------------------------

-- --------------------------------------------------------------------------------------
-- smallStepB (Igual e1 e2, s) = -- recebe duas expressões aritméticas e devolve um valor booleano dizendo se são iguais
smallStepB (Igual (Num n1) (Num n2), s)
    | (n1 == n2) = (TRUE, s)
    | otherwise = (FALSE, s)

smallStepB (Igual (Num n) e, s) = 
   let (el, sl) = smallStepE(e, s)
   in (Igual (Num n) el, sl)
   
smallStepB (Igual e1 e2, s) = 
   let (el, sl) = smallStepE(e1, s)
   in (Igual el e2, sl)
-- --------------------------------------------------------------------------------------

-- --------------------------------------------------------------------------------------
-- semântica de comandos
smallStepC :: (C,Memoria) -> (C,Memoria)

-- -------------------------------------------
-- condicionais
smallStepC (If TRUE c1 c2, mem) = (c1, mem)     -- if2
smallStepC (If FALSE c1 c2, mem) = (c2, mem)    -- if3

smallStepC (If b c1 c2, mem) =                  -- if1
    let (bl, meml) = smallStepB (b, mem) -- dá um passo na resolução da expressao booleana
    in (If bl c1 c2, meml)
-- -------------------------------------------

-- -------------------------------------------
-- sequencias
smallStepC (Seq Skip c2, mem) = (c2, mem) -- seq2
smallStepC (Seq c1 c2, mem) =             -- seq1
    let (cl, meml) = smallStepC (c1, mem) -- da um passo na avaliação do c1
    in (Seq cl c2, meml)
-- -------------------------------------------

-- -------------------------------------------
-- atribuições 
-- avalia primeiro o caso onde a expressão já é um num
smallStepC (Atrib (Var x) (Num i), mem) = (Skip, mudaVar mem x i) -- atrib2

-- Var x onde x é o nome em string da variavel
-- e é a expressão que vai ser atribuída
smallStepC (Atrib (Var x) e, mem) = -- atrib1
    let (el, meml) = smallStepE(e, mem) -- dá um passo na avaliação da expressao
    in (Atrib (Var x) el, meml)
-- -------------------------------------------
-- while
-- avalia a expr, se true executa comando e repete; se false, mandale skip
smallStepC (While b c, mem) = (If b (Seq c (While b c)) Skip, mem) 
-- -------------------------------------------

-- ------------------------------------------
-- Executa o comando C 7 vezes
smallStepC (SevenTimes c, mem) = (Seq c (Seq c (Seq c (Seq c (Seq c (Seq c c))))), mem)
-- ------------------------------------------

-- ------------------------------------------
-- Do C While B: executa C enquanto B avalia para verdadeiro
-- seq garante pelo menos uma execução do comando c
-- while ja vai fazer o teste do if pra saber se para de exec ou continua
smallStepC (DoWhile c b, mem) = (Seq c (While b c), mem) 
-- ------------------------------------------

-- ------------------------------------------
-- comandos DuplaAtribuição
-- recebe 2 variáveis e 2 expressões (DuplaAtrib (Var v1) (Var v2) e1 e2) e faz v1:=e1 e v2:=e2
smallStepC (DuplaAtrib (Var x) (Var y) (Num n1) (Num n2), mem) = 
    -- aplica a modificação do x em cima da memória resultando de modificar o y
    (Skip, mudaVar (mudaVar mem y n2) x n1)

smallStepC (DuplaAtrib (Var x) (Var y) (Num n1) e2, mem) =
    let (el, meml) = smallStepE(e2, mem) -- avanaça 1 step no e2
    in (DuplaAtrib (Var x) (Var y) (Num n1) el, meml)

smallStepC (DuplaAtrib (Var x) (Var y) e1 e2, mem) =
    let (el, meml) = smallStepE(e1, mem) -- avança 1 step no e1
    in (DuplaAtrib (Var x) (Var y) el e2, meml)
-- ------------------------------------------

-- ------------------------------------------
-- AtribCond b (Var v1) e1 e2: se b for verdade, então faz v1:e1, se B for falso faz v1:=e2

-- nesse caso b é TRUE e foi desenvolvendo E1 até ser um Num
smallStepC (AtribCond TRUE (Var v1) (Num n1) e2, mem) = (Skip, mudaVar mem v1 n1)
-- nesse caso b é FALSE e foi desenvolvendo e2
smallStepC (AtribCond FALSE (Var v1) e1 (Num n2), mem) = (Skip, mudaVar mem v1 n2)

-- TRUE (b já desenvolvido) dá um passo em E1
smallStepC (AtribCond TRUE (Var v1) e1 e2, mem) =
    let (el, meml) = smallStepE(e1, mem)
    in (AtribCond TRUE (Var v1) el e2, meml)    

-- FALSE (b ja desenvolvido) dá um passo em E2
smallStepC (AtribCond FALSE (Var v1) e1 e2, mem) =
    let (el, meml) = smallStepE(e2, mem)
    in (AtribCond FALSE (Var v1) e1 el, meml)    

-- casos aonde aonde o booleano ainda não foi desenvolvido
smallStepC (AtribCond b (Var v1) e1 e2, mem) =
    let (bl, meml) = smallStepB(b, mem)
    in (AtribCond bl (Var v1) e1 e2, meml)
-- ------------------------------------------

-- ------------------------------------------
-- swap(x,y): troca o conteúdo das variáveis x e y 
smallStepC (Swap (Var x) (Var y), mem) = 
    let temp = procuraVar mem y
    in (Skip, mudaVar (mudaVar mem y (procuraVar mem x)) x temp)
-- ------------------------------------------

-- ------------------------------------------
-- unless B C1 C2: se B avalia para falso, então executa C1, caso contrário, executa C2
smallStepC (Unless TRUE c1 c2, s) = (c2, s)

smallStepC (Unless FALSE c1 c2, s) = (c1, s)

smallStepC (Unless b c1 c2, s) = 
    let (bl, sl) = smallStepB(b, s)
    in (Unless bl c1 c2, sl)
-- ------------------------------------------

-- ------------------------------------------
-- Assert B C     --- caso B avalie para True então executa C. Caso contrário, não faz nada
smallStepC (Assert TRUE c, s) = (c, s)

smallStepC (Assert FALSE c, s) = (Skip, s)

smallStepC (Assert b c, s) = 
    let (bl, sl) = smallStepB(b, s)
    in (Assert bl c, sl)

----------------------
--  INTERPRETADORES
----------------------

--- Interpretador para Expressões Aritméticas:
isFinalE :: E -> Bool
isFinalE (Num n) = True
isFinalE _       = False -- o _ significa TUDO, ou seja, n é um Num n, retorna False

-- a lógica é que se chegou no final da expressão retorna.
-- se não, continua avançando 1 passo no smallstep
interpretadorE :: (E, Memoria) -> (E, Memoria)
interpretadorE (e,s) = if (isFinalE e) then (e,s) else interpretadorE (smallStepE (e,s))

-- mesma lógica do interpetador de expressões aritméticas pros 2 seguintes
--- Interpretador para expressões booleanas
isFinalB :: B -> Bool
isFinalB TRUE    = True
isFinalB FALSE   = True
isFinalB _       = False

interpretadorB :: (B,Memoria) -> (B, Memoria)
interpretadorB (b,s) = if (isFinalB b) then (b,s) else interpretadorB (smallStepB (b,s))

-- Interpretador da Linguagem Imperativa
isFinalC :: C -> Bool
isFinalC Skip    = True
isFinalC _       = False

interpretadorC :: (C,Memoria) -> (C, Memoria)
interpretadorC (c,s) = if (isFinalC c) then (c,s) else interpretadorC (smallStepC (c,s))


-- --------------------------------------------------------------------------------------
--
-- Exemplos de programas para teste
--
-- O ALUNO DEVE IMPLEMENTAR EXEMPLOS DE PROGRAMAS QUE USEM 
-- OS COMANDOS NOVOS PRINCIPALMENTE O TRATAMENTO DE EXCEÇÕES
-- --------------------------------------------------------------------------------------

exSigma2 :: Memoria
exSigma2 = [("x",3), ("y",0), ("z",0)]

-- --------------------------------------------------------------------------------------
--- para rodar:
-- A função smallStepE anda apenas um passo na avaliação da Expressão

-- *Main> smallStepE (progExp1, exSigma)
-- (Soma (Num 3) (Soma (Num 10) (Var "y")),[("x",10),("temp",0),("y",0)])

-- Note que no exemplo anterior, o (Var "x") foi substituido por (Num 10)

-- Para avaliar a expressão até o final, deve-se usar o interpretadorE:

-- *Main> interpretadorE (progExp1 , exSigma)
-- (Num 13,[("x",10),("temp",0),("y",0)])

-- *Main> interpretadorE (progExp1 , exSigma2)
-- (Num 6,[("x",3),("y",0),("z",0)])

--- Para rodar os próximos programas é necessário primeiro implementar as regras que faltam
--- e descomentar os respectivos interpretadores
--- O progExp1 é um programa que usa apenas a semântica das expressões aritméticas. Esse
--- programa já é possível rodar com a implementação que fornecida:
-- --------------------------------------------------------------------------------------
progExp1 :: E
progExp1 = Soma (Num 3) (Soma (Var "x") (Var "y"))

-- --------------------------------------------------------------------------------------
-- IMPLEMENTAÇÃO DOS PROGRAMAS DE EXEMPLO USANDO COMANDOS NOVOS
memTeste :: Memoria
memTeste = [("x", 0), ("y", 2), ("bool", 1), ("counter", 4)]

-- TESTA SEVENTIMES
-- sevenTimesNot: inverte bool 7 vezes (1 -> 0 -> 1 -> 0 -> 1 -> 0 -> 1 -> 0)
-- *Main> interpretadorC (sevenTimesNot, memTeste)
-- (Skip,[("x",0),("y",2),("bool",0),("counter",4)])
sevenTimesNot :: C
sevenTimesNot = SevenTimes (AtribCond (Igual (Var "bool") (Num 1)) -- testa se a Var bool é 1(TRUE)
                                      (Var "bool") -- indica a variável q a gente vai atribuir
                                      (Num 0)      -- se for TRUE, atribui o valor 0
                                      (Num 1))     -- se for FALSE, atribui o valor 1

-- TESTA DOWHILE
-- doWhile_1LeqCounter: roda o corpo enquanto 1 <= counter (4 iterações)
-- x sobe de 0 até 4, counter desce de 4 até 0
-- *Main> interpretadorC (doWhile_1LeqCounter, memTeste)
-- (Skip,[("x",4),("y",2),("bool",1),("counter",0)])
doWhile_1LeqCounter :: C
doWhile_1LeqCounter = DoWhile (Seq (Atrib (Var "x") (Soma (Var "x") (Num 1)))             -- soma 1 em x 
                                   (Atrib (Var "counter") (Sub (Var "counter") (Num 1)))) -- diminui 1 em counter
                              (Leq (Num 1) (Var "counter")) -- enquanto 1 <= counter

-- TESTA DUPLA ATRIB
-- resetVars: x e y recebem 0
-- *Main> interpretadorC (resetVars, memTeste)
-- (Skip,[("x",0),("y",0),("bool",1),("counter",4)])
resetVars :: C
resetVars = DuplaAtrib (Var "x") (Var "y") (Num 0) (Num 0)

-- TESTA ATRIBCOND
-- ifBoolPutX: bool == 1, então x recebe 999
-- *Main> interpretadorC (ifBoolPutX, memTeste)
-- (Skip,[("x",999),("y",2),("bool",1),("counter",4)])
ifBoolPutX :: C
ifBoolPutX = AtribCond (Igual (Var "bool") (Num 1)) -- testa se a var 1 é igual a true (equivalente Num 1)
                       (Var "x") -- coloca o conteúdo na variável X
                       (Num 999) -- se for verdadeiro, coloca 999
                       (Num 0)   -- se for falso, zera a variável

-- TESTA SWAP
-- swapXandCounter: troca x (0) e counter (4)
-- *Main> interpretadorC (swapXandCounter, memTeste)
-- (Skip,[("x",4),("y",2),("bool",1),("counter",0)])
swapXandCounter :: C
swapXandCounter = Swap (Var "x") (Var "counter")

-- testando uma combinação de programas
-- progCombinado: ifBoolPutX -> swapXandCounter -> doWhile_1LeqCounter
-- 1) x = 999
-- 2) troca: x = 4, counter = 999
-- 3) doWhile roda 999 vezes: x = 4 + 999 = 1003, counter = 0
-- *Main> interpretadorC (progCombinado, memTeste)
-- (Skip,[("x",1003),("y",2),("bool",1),("counter",0)])
progCombinado :: C
progCombinado = Seq (Seq ifBoolPutX swapXandCounter) doWhile_1LeqCounter

-- TESTA UNLESS (se false faz c1 senao c2)
-- unless_LeqX: se x (0) <= 2 então y = y + 10(12) e x = 20, se não y = y - 1 (1)
-- *Main> interpretadorC (unless_LeqX, memTeste)
-- (Skip,[("x",20),("y",12),("bool",1),("counter",4)])
unless_LeqX :: C
unless_LeqX = (Unless (Leq (Var "x") (Num 2))
                            (Atrib (Var "y") (Sub (Var "y") (Num 1)))        -- c2
                            (Seq (Atrib (Var "y") (Soma (Var "y") (Num 10))) -- c1
                                 (Atrib (Var "x") (Num 20))))

-- TESTA ASSERT (se true faz c, se n nada)
-- assert_IgualY: se y(2) == 2, y = y +5 e troca x e y
-- *Main> interpretadorC (assert_IgualY, memTeste)
-- (Skip,[("x",7),("y",0),("bool",1),("counter",4)])
assert_IgualY :: C
assert_IgualY = (Assert (Igual (Num 2) (Var "y"))
                            (Seq (Atrib (Var "y") (Soma (Var "y") (Num 5)))
                                 (Swap (Var "x") (Var "y"))))


-- --------------------------------------------------------------------------------------

--- Exemplos de expressões booleanas:
teste1 :: B
teste1 = (Leq (Soma (Num 3) (Num 3))  (Mult (Num 2) (Num 3)))

teste2 :: B
teste2 = (Leq (Soma (Var "x") (Num 3))  (Mult (Num 2) (Num 3)))


-- Exemplos de Programas Imperativos:
testec1 :: C
testec1 = (Seq (Seq (Atrib (Var "z") (Var "x")) (Atrib (Var "x") (Var "y"))) 
               (Atrib (Var "y") (Var "z")))

fatorial :: C
fatorial = (Seq (Atrib (Var "y") (Num 1))
                (While (Not (Igual (Var "x") (Num 1)))
                       (Seq (Atrib (Var "y") (Mult (Var "y") (Var "x")))
                            (Atrib (Var "x") (Sub (Var "x") (Num 1))))))








