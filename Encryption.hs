--  A1E2_21297666.hs

module A1E2_21297666 ( 
   merge, 
   encrypt,
   decrypt
) where 


-- Function to created to merge two sorted list
-- The input is two sorted list and return a sorted list
-- Recursive function
merge :: Ord a => [a] -> [a] -> [a]
merge x [] = x
merge [] y = y
merge (x:xs) (y:ys) | x <= y = x:merge xs (y:ys)
                    | otherwise = y:merge (x:xs) ys


-- String which is used to encrypt and decrypt 		
encStr = "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ1234567890 "

-- Function used from Element 1 to find the index of character
-- in the encStr
find :: Eq a => a -> [a] -> Int
find v [] = 0
find v (x:xs) =
    if v == x then
        0 
    else
        1+ find v xs
        
 -- Function created to encrypt  string based on the shift
 -- if after adding shift if it exceeds 62 then 63 will subtracted
 -- to go back to 'a'
encrypt :: [Char] -> Int -> [Char]
encrypt [] v = []
encrypt (x:xs) v = 
        if (find x encStr) + v > 62 then
            encStr !! ((find x encStr) + v -63) : encrypt xs v
        else
            encStr !! ((find x encStr) + v) : encrypt xs v

 -- Function created to decrypt  string based on the shift
 -- if after adding shift if it less than 0 then 63 will added
 -- to reach to ' ' (space)

decrypt :: [Char] -> Int -> [Char]
decrypt [] v = []
decrypt (x:xs) v = 
        if (find x encStr) - v < 0 then
            encStr !! ((find x encStr) - v +63) : decrypt xs v
        else
            encStr !! ((find x encStr) - v) : decrypt xs v
            

-- Functor instance for a binary tree type
data Tree a = Leaf a | Node a (Tree a) (Tree a) deriving (Show)

instance Functor Tree where
  fmap f (Leaf a) = Leaf (f a)
  fmap f (Node a l r) = Node (f a) (fmap f l)  (fmap f r)  

