t = File.read('./data/rosalind_dna.txt').strip

puts %w[A C G T].map { |c| t.scan(/#{c}/).size }.join ' '
