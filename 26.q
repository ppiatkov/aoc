f01:(prd')(-3 3#\:)key asc(count')group"J"$read0@

f02:{
	i:"roygbv"?first read0 x; / Instructions encoded as (periodic) colour positions
	j:{((d+x 0)mod 6;x[1]+0^d:1+(-1+y-x 0)mod 6)}; / Jumps to next x=(colour code; accumulated distance) according to instruction code y
	c:count each group i; / Instruction count per colour code
	r:(a-\:a:til 6)mod 6; / Ranked instruction codes (indexed by current colour code)
	s:{[r;j;(x;c)](j[x;k];@[c;k:(0<r[x 0]#c)?1b;-1+])}[r;j]; / Selects and applies the best remaining instruction for a given x
	(last 0 0 j/i;last first s/[(0 0;c)])}

f03:{
	n:raze til[count b],''where each b:"#"=read0 x; / Nodes
	l:raze n{x[y],/:(y+1)_x}/:til count n; / Links (potential diagonals)
	o:((sum'')l@[;;-1*]/:\:1 2 3 0)in 2*l; / Check if the other diagonal is also a link
	a:((=/)abs(-/)2 2#)each l; / Check if the diagonal's square is grid-aligned
	(sum')(a&o;o)}

f04:{
	c:{[s;(m;n;p)] / Checks (m) if the pattern p matches the full string s at position p
		$[not m;(0b;n;p);
			n>=count s;(1b;n;p);
			(b:p^@[a;where"?"=a:s n+til c:count p;:;" "])like p;(1b;n+c;@[p;w;:;b w:where"?"=p]);
			(0b;n;p)]};
	f:{[c;s;n](n+1;n)first c[s]/[(1b;n;n#s)]}c; / Checks if the repeated n first characters of s are a match
	m:{[f;s]f[s]/[1]}f; / Finds the minimum length of the matcing substring for a string s
	(sum m each t;m raze t:read0 x)}
