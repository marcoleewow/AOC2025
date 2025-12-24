main = interact $ show . snd . foldl rotate (50, 0) . lines

rotate::(Int, Int) -> String -> (Int, Int) 
rotate (start, count) entry = (final, count + turns)
  where direction = if head entry == 'L' then -1 else 1
        steps = read (drop 1 entry)
        totalSteps = start + direction * steps
        final = mod totalSteps 100
        quotient = quot (abs totalSteps) 100
        turns = quotient + fromEnum crossInitialZero
        crossInitialZero = direction == -1 && start /= 0 && (start <= steps)
