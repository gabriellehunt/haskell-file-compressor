chomp :: String -> String
chomp [] = []
chomp (x:xs) = x: takeWhile (== x) xs

munch :: String -> String 
munch = take 9 . chomp

runs :: String -> [String]
runs [] = []
runs xs = ys : runs (drop(length ys) xs)
    where
        ys = munch xs

encode :: String -> [(Char,Int)]
encode xs = [(head x, length x) | x <- runs xs]

flatten :: [(Char,Int)] -> String
flatten xs = concat [x : show y | (x,y) <- xs]

compress :: String -> String
compress = flatten . encode

decode :: [(Char,Int)] -> String
decode xs = concat [replicate y x | (x,y) <-xs]

expand :: String -> [(Char, Int)]
expand [] = []
expand (x:y:zs) = (x, read [y]) : expand zs

decompress :: String -> String
decompress = decode . expand
