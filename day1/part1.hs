main = interact $ show . snd . foldl rotate (50, 0) . lines

rotate::(Int, Int) -> String -> (Int, Int) 
rotate (start, count) entry = (final, count + fromEnum (final == 0))
  where direction = if head entry == 'L' then -1 else 1
        steps = read (drop 1 entry)
        final = mod (start + direction * steps) 100
