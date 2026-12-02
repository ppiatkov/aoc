f01:(prd')(-3 3#\:)key asc(count')group"J"$read0@

f02:{
	i:"roygbv"?first read0 x; / Instructions encoded as (periodic) colour positions
	j:{((d+x 0)mod 6;x[1]+0^d:1+(-1+y-x 0)mod 6)}; / Jumps to next x=(colour code; accumulated distance) according to instruction code y
	c:count each group i; / Instruction count per colour code
	r:(a-\:a:til 6)mod 6; / Ranked instruction codes (indexed by current colour code)
	s:{[r;j;(x;c)](j[x;k];@[c;k:(0<r[x 0]#c)?1b;-1+])}[r;j]; / Selects and applies the best remaining instruction for a given x
	(last 0 0 j/i;last first s/[(0 0;c)])}
