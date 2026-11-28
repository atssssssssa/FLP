-- Вариант 12
-- 1.Перестановка четных и нечетных элементов списка
-- 2.Проверка на не принадлежность элемента списку
-- 3.Сформировать из исходного списка такой, в котором не содержатся элементы, входящие в первый список более, чем один раз
-- 4.Вычисление длины нового списка
-- 5.Вычисление минимального элемента нового списка
-- 6.Вычисление сумм элементов исходного и нового списка
-- 7.Вычисление максимального элемента из двух сумм
-- Для представления списков использовать двоичные деревья

data Tree a = Empty | Node (Tree a) a (Tree a)
    deriving (Show, Eq)

toList :: Tree a -> [a]
toList Empty = []
toList (Node left x right) =
    toList left ++ [x] ++ toList right

fromList :: [a] -> Tree a
fromList [] = Empty
fromList xs =
    Node (fromList left) middle (fromList right)
    where
        middleIndex = length xs `div` 2
        left = take middleIndex xs
        middle = xs !! middleIndex
        right = drop (middleIndex + 1) xs

-- 1. Перестановка четных и нечетных элементов списка
evenOdd :: Integral a => Tree a -> Tree a
evenOdd tree =
    fromList (evens ++ odds)
    where
        xs = toList tree
        evens = filter even xs
        odds = filter odd xs

-- 2. Проверка на непринадлежность элемента списку
notMember :: Eq a => a -> Tree a -> Bool
notMember x tree =
    not (elem x (toList tree))

-- 3. Удаление повторяющихся элементов
removeDuplicates :: Eq a => [a] -> [a]
removeDuplicates [] = []
removeDuplicates (x:xs)
    | elem x xs  = x : removeDuplicates (removeElement x xs)
    | otherwise  = x : removeDuplicates xs

removeElement :: Eq a => a -> [a] -> [a]
removeElement e [] = []
removeElement e (x:xs)
    | e == x = removeElement e xs
    | otherwise = x : removeElement e xs

uniqueTree :: Eq a => Tree a -> Tree a
uniqueTree tree =
    fromList (removeDuplicates (toList tree))

-- 4. Вычисление длины нового списка
treeLength :: Tree a -> Int
treeLength Empty = 0
treeLength (Node left _ right) =
    1 + treeLength left + treeLength right

-- 5. Вычисление минимального элемента нового списка
treeMin :: Ord a => Tree a -> Maybe a
treeMin Empty = Nothing
treeMin (Node left x right) =
    case (treeMin left, treeMin right) of
        (Nothing, Nothing) -> Just x
        (Just l, Nothing)  -> Just (min x l)
        (Nothing, Just r)  -> Just (min x r)
        (Just l, Just r)  -> Just (minimum [x, l, r])

-- 6. Вычисление суммы элементов дерева
treeSum :: Num a => Tree a -> a
treeSum Empty = 0
treeSum (Node left x right) =
    treeSum left + x + treeSum right

-- 7. Вычисление максимального элемента из двух сумм
maxSum :: (Ord a, Num a) => Tree a -> Tree a -> a
maxSum original newTree =
    max (treeSum original) (treeSum newTree)

-- Вывод дерева в виде списка
printTree :: Show a => Tree a -> IO ()
printTree tree =
    print (toList tree)

-- Главная функция
main :: IO ()
main = do
    let original = fromList [4, 7, 2, 7, 3, 8, 2, 5]

    putStrLn "Исходное дерево (в виде списка):"
    printTree original

    putStrLn "1. Перестановка четных и нечетных:"
    let rearranged = evenOdd original
    printTree rearranged

    putStrLn "2. Проверка на непринадлежность:"
    print (notMember 10 original)
    print (notMember 7 original)

    putStrLn "3. Новый список без повторений:"
    let newTree = uniqueTree original
    printTree newTree

    putStrLn "4. Длина нового списка:"
    print (treeLength newTree)

    putStrLn "5. Минимальный элемент нового списка:"
    print (treeMin newTree)

    putStrLn "6. Сумма исходного и нового списков:"
    print (treeSum original)
    print (treeSum newTree)

    putStrLn "7. Максимум из двух сумм:"
    print (maxSum original newTree)
