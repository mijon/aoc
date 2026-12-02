⍝ the test program
program ← 'vbgyor'

⍝ Generate a distance matrix where [i;j] is the distance in `roygbv` between i and j
dist_mat ← ↑(¯1×⍳6)⌽¨⊂⍳6

⍝ A dfn that will provide the [i;j] pair distance
get_dist ← {dist_mat[⍺;⍵]}
 
⍝ part 1
  +/2get_dist/1,'roygbv'⍳program
                                        
⍝               |--------------| converts the program (letters) into indices of 'roygbv'
⍝             || Adds a 1 at the start: i.e. we start on 'r'
⍝   |--------| Apply a length-2 windowed reduce over our indices, applying get_dist to each pair
⍝ || sum the result
