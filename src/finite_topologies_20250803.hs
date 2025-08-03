import Data.List (sort, union, intersect, intercalate)

type Xset a = [a]
type Tset a = [Xset a]
type ManyTset a = [Tset a]

allSubsets :: (Ord a) => Xset a -> Tset a
allSubsets = sort . allSubsetsRec

allSubsetsRec :: (Ord a) => Xset a -> Tset a
allSubsetsRec [] = []
allSubsetsRec [x] = [[], [x]]
allSubsetsRec (x:xs) = withoutX ++ withX
    where
        withoutX = allSubsetsRec xs
        withX = map (x:) withoutX

allPowerSubsets :: (Ord a) => Xset a -> ManyTset a
allPowerSubsets =
    sort .
    (map sort) .
    allSubsetsRec . allSubsetsRec

isTopology :: (Eq a, Ord a) => Xset a -> Tset a -> Bool
isTopology x t = result
    where
        sortedT = sort t
        allPairs = getPairs sortedT
        unions =
            (sort . (map sort) . unionPairs) allPairs
        intersections =
            (sort . (map sort) . intersectPairs) allPairs
        failedUnions =
            [s | s <- unions, not (s `elem` sortedT)]
        failedIntersects =
            [s | s <- intersections, not (s `elem` sortedT)]
        result =
            ([] `elem` t) && (x `elem` t) &&
            (null failedUnions) && (null failedIntersects)

getPairs :: [a] -> [(a,a)]
getPairs xs = [(x,y) | x <- xs, y <- xs]

unionPairs :: (Eq a) => [(Xset a, Xset a)] -> [Xset a]
unionPairs = map (uncurry union)

intersectPairs :: (Eq a) => [(Xset a, Xset a)] -> [Xset a]
intersectPairs = map (uncurry intersect)

allTopologies :: (Eq a, Ord a) => Xset a -> ManyTset a
allTopologies x =
    filter (isTopology x) (allPowerSubsets x)

allTopologiesPs :: (Eq a, Ord a) =>
    Xset a -> ManyTset a -> ManyTset a
allTopologiesPs x px = filter (isTopology x) px

main :: IO()
main = do
    let theList = [1,2,3]
    putStrLn "The list:"
    print theList
    putStrLn "Calculating power subsets..."
    let itsPower = allPowerSubsets theList
    putStrLn "Done"
    putStrLn "How many power subsets?"
    print (length itsPower)
    putStrLn "Calculating topologies..."
    let itsTops = allTopologiesPs theList itsPower
    putStrLn "Done"
    putStrLn "How many topologies?"
    print (length itsTops)
    putStrLn "They are:"
    putStrLn (intercalate "\n" (map show itsTops))
