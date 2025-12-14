f01:{
	(s;n):50 100; / Starting position and total number of distinct positions
	v:"J"$1_'t:read0 x; / Absolute values of rotation "distances"
	d:1 -1"RL"?first each t; / Signs corresponding to rotation directions
	p:-1 1_\:sums s,v*d; / Positions before and after each rotation
	(sum 0=p[1]mod n;sum abs(-).(p*\:d)div n)} / Rest of the owl

f02:{
	t:"-"vs'","vs first read0 x; / Raw ID ranges (as strings)
	r:raze{0N 2#1 rotate(y;x),raze flip(0 1#'"1"),/:'(n+til count[y]-n:count x)#'/:"90"}.'t; / Split ranges so that each range has a fixed number of digits
	c:{[r]a where 0=n mod a:1_1+til n:count r 0}each r; / Possible counts of digit groups for each range
	h:{[r;c] / Calculates "invalid IDs" for a given range and digit group count
		d:"J"$raze 1_'((c;0N)#count[r 0]#"0"),'"1"; / Divisor (like 11, 1001, 1001001 etc) based on number of digits and group count
		d*{x+til 1+y-x}.(ceiling;floor)@'("J"$r)%d}; / Divide endpoints and find exact multiples in the range
	g:{[h;r;c]distinct raze r h/:c}h; / Calculates invalid IDs for a given range and all given group counts
	f:{[g;r;c]sum raze g .'flip(r;c)}g; / Sums invalid IDs for all ranges and all given group counts
	r f/:(c inter'2;c)}

f03:{
	f:{"J"$first{[(b;y);x](b,a;(1+y?a:max(1-x)_y)_y)}/[("";y);reverse 1+til x]};
	sum each 2 12 f/:\:read0 x}

f04:{
	e:enlist count[first t:read0 x]#" ";
	m:((').'v cross h),/(v;h):((e,-1_;,[;e]1_);(" ",'-1_';,'[;" "]1_'));
	r:{@[;;:;"x"]'[y;where each("@"=y)&4>sum"@"=x@\:y]}m;
	(sum/')"x"=(r;r/)@\:t}

f05:{
	b:(0=count each i:read0 x)?1b;
	r:"J"$"-"vs'b#i; / Ranges
	ids:"J"$(b+1)_i;
	m:{[r] / Merges adjacent and overlapping end-exclusive ranges
		(s;e):flip r;
		p:0!update sums s from select sum s by e from([]s,e;1 -1 where 2#count s); / Accumulated +/- are zero at merged ranges' endpoints
		p[`e]@/:(0,-1_w+1;w:where 0=p`s)};
	(s;e):m r+\:0 1;
	(sum max ids within/:r;sum e-s)}

f06:{
	o:(prd;sum)"+"=l w:where" "<>l:last t:read0 x;
	sum each o@'/:"J"$'''(flip';::)@\:w _flip -1_t}

f07:{(::;sum)@'{[(n;s);t](n+sum 0<a;(s*not b)+(1_a,0)+0,-1_a:s*b:"^"=t)}/[(0;"S"=t 0);1_t:read0 x]}

f08:{
	r:"J"$","vs'read0 x; / Junction box coordinates
	p:r j:raze j,''til each j:til c:count r; / Coordinates of junction box pairs
	i:j iasc sum each v*v:(-).'p; / Pairs of junction box indexes sorted by distance
	f:{[i;n] / Returns grouped indexes of junction boxes for a given number of them connected
		(s;e):reverse[a],'a:flip n#i; / Start and end indexes of each connected pair
		d:e group s; / Direct connections of each box
		g:{[(u;d)]$[count d;(u,enlist x;(x:{distinct y,/x y}[d]/[1#key d])_d);(u;d)]}; / Groups connected boxes
		first(g/)(();d)}i;
	a1:{prd 3#desc count each x}f 1000;
	b:{[c;f;(s;e)]$[1=e-s;(s;e);c=count first f m:(s+e)div 2;(s;m);(m;e)]}[c;f]; / Binary search of threshold connection number
	a2:first prd r i first(b/)(0;count i);
	(a1;a2)}

f09:{
	g:"J"$","vs'read0 x; / Coordinates of green tiles
	i:raze i,''til each i:til count g; / Tile pair indexes
	s:flip{distinct asc x}'[t]?'t:flip g; / Shrinked tile coordinates
	b:raze s{flip x+(y<>0)*\:signum[s]*til abs s:sum y}'1_deltas s,1#s; / Loop border coordinates
	a:.[;;not]/[(3+max s)#0b;1+b]; / Boolean mask of loop border positions (edges added to canvas)
	f:{[(a;x)] / Iteratively finds empty space outside border
		a:.[;;not]/[a;x]; / Mark previously found empty spots
		y:raze x+/:\:(0 1;1 0;0 -1;-1 0); / Next candidates
		y@:where(0<all each y within'\:0,'-1+count each(a;a 0))&not a ./:y; / Must be empty, inside canvas and not found previously
		(a;distinct y)};
	w:-1_'1_'-1_1_a|not first f/[(a;enlist 0 0)]; / Boolean mask for all tiles
	j:i where all each w ./:/:{(x;y;x[0],y 1;x[1],y 0)}.'s i; / All rectangle corners must have tiles
	j@:where{[w;x;y]l:(x&y)+til each abs x-y;all w ./:raze raze(l[0],'/:(x 1;y 1);(x 0;y 0),'\:l 1)}[w].'s j; / All edges must have tiles
	g{max prd each 1+abs(-).'x y}/:(i;j)}

f10:{
	(l;b;j):flip{(l;b;j):(0,x?"({")_x;("#"=1_-2_l;"J"$","vs'1_'-1_'" "vs -1_b;"J"$","vs 1_-1_j)}each read0 x; / Lights, buttons, joltages
	b:@[;;not]/:'[count'[l]#'0b;b]; / Buttons as boolean masks of lights/joltages
	s:{{raze x,/:'1+a+til each last[a]+1-a:last'[x]}/[y-1;(),/:til 1+x-y]}; / For a set of size 'x', returns indexes of all subsets of size 'y'
	a1:sum{[s;l;b]i:1;while[not any l~/:(<>/)@/:b s[count b;i];i+:1];i}[s]'[l;b];

	solver:{[j;b] / Solves system of linear equations for button presses
		m:min each j where each b; / Maximum number of presses for each button
		zero:{1e-9>abs x};
		t:{[zero;a] / Transforms augmented matrix 'a' to row echelon form
			{[zero;a;i] / Iterates over rows
				if[(-2+count r)<m:zero[r:a i]?0b;:a];
				w:where[not zero a[;m]]except til 1+i;
				a[w]:a[w]-\:r;
				zero{[zero;r]$[(-2+count r)<i:zero[r]?0b;r;r%r i]}/:a iasc zero a}[zero]/[a;til count a]}zero;
		np:max j; / Initial guess for total button presses
		slv:{[m;zero;np;a] / Solves linear system for augmented matrix 'a' that is already in row echelon form
			$[any not zero last'[a]where o:all'[zero -1_'a];:0b;a@:where not o];
			if[any e:til[c]<>(c:-1+count flip a)#zero[a]?'0b; / Some variables are linearly dependent
				p:til 1+m i:e?1b; / Possible values of dependent variable
				:{[(m;zero;fn;np;i;c;a);r;k] / Retry after introducing a constraint with a guess for dependent variable
					if[first r;:r]; / Already found the solution
					a:(i#a),enlist[@[(c+1)#0f;(i;c);:;"f"$(1;k)]],i _a;
					fn[m;zero;np;a]}[(m;zero;.z.s;np;i;c;a)]/[0b;p]];
			d:{[a]{[a;i]a[til i]-:a[i]*/:a[til i;i];a}/[a;reverse 1_til count a]}; / Eliminates entries above diagonal
			v:last each d a;
			$[not all zero v-r:"j"$v;0b;np<>sum r;0b;any r<0;0b;(1b;r)]}[m;zero];
		while[[a:desc"f"$flip[b,'1b],'j,np; / Augmented matrix
			not first r:slv[np;t a]];
			np+:1];
		r};
	a2:sum sum each last each solver .'flip(j;b);
	(a1;a2)}

f11:{
	m:(!). flip{(a;b):":"vs x;a:`$a;b:`$" "vs 1_b;(a;b)}each read0 x; / Map
	f:{[m;e;sd] / Finds number of paths for given exit nodes 'e' and source/destination node pair 'sd'
		g:{[m;e;d;(f;c)] / For given exit nodes 'e' and destination 'd', iterates count of finished paths 'f' and path counts for currently examined nodes 'c'
			if[0=count c;:(f;c)];
			a:sum each(value[c]where count each v)group raze v:m key c;
			b:key[a]in e;
			(f+0^a d;(key[a]where not b)#a)}[m;e;sd 1];
		first g/[(0;enlist[sd 0]!enlist 1)]}m;
	a1:f[`out;`you`out];
	p:(`svr`fft`dac`out;`svr`dac`fft`out); / Possible paths
	a2:sum f{[f;p]prd f'[1 2 3_\:p;1_({y,x}':)p]}'p;
	(a1;a2)}

f12:{
	(shapes;index):(1_'-1_;last)@\:1_'where[0=count each p]_p:enlist[""],read0 x;
	(sizes;inds):flip{(size;ind):(0,x?":")_x;size:"J"$"x"vs size;ind:"J"$" "vs 2_ind;(size;ind)}each index;
	sum 0<prd'[sizes]-sum each inds*\:{sum sum x}each shapes="#"}
