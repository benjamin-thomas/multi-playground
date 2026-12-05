def solve(ids, order)
  ids.tally
     .sort_by { _2 }
     .then(&order)
     .map(&:first)
     .take(3)
     .inject(:*)
end

ids = File.readlines("../inputs/Day01.txt").map(&:to_i)

answer1 = solve(ids, :reverse)
puts "Part 1: #{answer1}"

answer2 = solve(ids, :itself)
puts "Part 2: #{answer2}"
