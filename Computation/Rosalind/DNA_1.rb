stats = { 'A' => 0, 'C' => 0, 'G' => 0, 'T' => 0 }

File.read('./data/rosalind_dna.txt').strip.each_char { |c| stats[c] += 1 }

puts "#{stats["A"]} #{stats["C"]} #{stats["G"]} #{stats["T"]}"
