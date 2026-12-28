# I5B: explicit MRG32k3a states; no calls to host RNG, no distribution sampling.
# All residues are unsigned 32-bit words stored as exact binary64 integers.
sl_5b_m <- c(4294967087,4294944443)
sl_5b_backend <- 'R-explicit-MRG32k3a-R-init-r1'
sl_5b_norm <- 0x1.000000d00000bp-32
# For all internal inputs x < 2^49, m close to 2^32: the quotient
# is < 2^18, so binary64 division cannot round a noninteger quotient
# across an integer (distance >= 1/m, larger than division error).
sl_5b_mod <- function(x,m) x-floor(x/m)*m
sl_5b_mul <- function(a,b,m){h<-floor(a/65536);l<-a-65536*h;sl_5b_mod(sl_5b_mod(h*b,m)*65536+l*b,m)}
sl_5b_mm <- function(a,b,m){z<-matrix(0,3L,3L);for(i in 1:3)for(j in 1:3){v<-0;for(k in 1:3)v<-sl_5b_mod(v+sl_5b_mul(a[i,k],b[k,j],m),m);z[i,j]<-v};z}
sl_5b_mv <- function(a,b,m){vapply(1:3,function(i){v<-0;for(k in 1:3)v<-sl_5b_mod(v+sl_5b_mul(a[i,k],b[k],m),m);v},numeric(1),USE.NAMES=FALSE)}
sl_5b_A <- function(i){m<-sl_5b_m[[i]];matrix(if(i==1L)c(0,1,0,0,0,1,m-810728,1403580,0)else c(0,1,0,0,0,1,m-1370589,0,527612),3L,3L,byrow=TRUE)}
# Independently generated 2^127 jump matrices; native tests rederive from A.
sl_5b_J <- function(i)matrix(if(i==1L)c(2427906178,3580155704,949770784,226153695,1230515664,3580155704,1988835001,986791581,1230515664)else c(1464411153,277697599,1610723613,32183930,1464411153,1022607788,2824425944,32183930,2093834863),3L,3L,byrow=TRUE)
sl_5b_state <- function(s){sl_5a_need(is.double(s)&&is.null(attributes(s))&&length(s)==6L&&all(is.finite(s))&&all(s==floor(s))&&all(s>=0)&&all(s<rep(sl_5b_m,each=3L))&&any(s[1:3]!=0)&&any(s[4:6]!=0),'STATE','invalid unsigned six-word CMRG state');s}
# Deterministic R-compatible initialization. Never invoke set.seed or RNGkind.
sl_5b_master <- function(seed){seed<-as.double(sl_5a_int(seed,0L,2147483647L));advance<-function(s)sl_5b_mod(69069*s+1,4294967296);for(i in 1:50)seed<-advance(seed);s<-numeric(6L)
  for(i in 1:6){seed<-advance(seed);while(seed>=sl_5b_m[[2L]])seed<-advance(seed);s[[i]]<-seed};sl_5b_state(s)}
# Binary exponentiation applied directly to a vector, avoids materializing giant offsets.
sl_5b_apply_power <- function(a,n,x,m){while(n>0){if(n%%2==1)x<-sl_5b_mv(a,x,m);n<-floor(n/2);if(n>0)a<-sl_5b_mm(a,a,m)};x}
sl_5b_jump <- function(s,slot,offset=0L){s<-sl_5b_state(s);slot<-sl_5a_int(slot,0L,999999L);offset<-sl_5a_int(offset,0L,2147483647L)
  z<-unlist(lapply(1:2,function(i){m<-sl_5b_m[[i]];x<-s[(3L*i-2L):(3L*i)];x<-sl_5b_apply_power(sl_5b_J(i),slot,x,m);sl_5b_apply_power(sl_5b_A(i),offset,x,m)}),use.names=FALSE);sl_5b_state(z)}
# Pure recurrence. Output numerator retained, binary64 uses the fixed R multiplier.
sl_5b_step <- function(s){s<-sl_5b_state(s);m1<-sl_5b_m[[1L]];m2<-sl_5b_m[[2L]];x<-sl_5b_mod(sl_5b_mul(1403580,s[[2L]],m1)+sl_5b_mul(m1-810728,s[[1L]],m1),m1);y<-sl_5b_mod(sl_5b_mul(527612,s[[6L]],m2)+sl_5b_mul(m2-1370589,s[[4L]],m2),m2)
  k<-x-y;if(k<=0)k<-k+m1;list(state=c(s[2:3],x,s[5:6],y),numerator=k,uniform=k*sl_5b_norm)}
# Cursor is a value, not an authenticated or exclusive consumption ledger.
# Its position is reconstructible from the original registry and used count.
sl_5b_at <- function(config,record,used){used<-sl_5a_int(used,0L,record$request$budget);s<-sl_5b_jump(sl_5b_master(config$seed),record$slot,used)
  list(schema='SimLang-I5B-cursor-v0.1',backend=sl_5b_backend,config=config,record=record,used=used,state=s,distribution_dispatch_authorized=FALSE,scientific_admission='not_established')}
sl_5b_open <- function(reg,address,contract){record<-sl_5a_lookup(reg,address);sl_5a_need(identical(sl_5a_id(contract),record$request$contract),'CONTRACT','operation contract differs from allocation');sl_5b_at(reg$config,record,0L)}
sl_5b_check <- function(reg,cursor){sl_5a_fields(cursor,c('schema','backend','config','record','used','state','distribution_dispatch_authorized','scientific_admission'));record<-sl_5a_lookup(reg,cursor$record$request$address);expected<-sl_5b_at(reg$config,record,cursor$used);sl_5a_need(identical(cursor,expected),'CURSOR','cursor differs from registered state reconstruction');expected}
sl_5b_draw <- function(reg,cursor,n){cursor<-sl_5b_check(reg,cursor);sl_5b_draw_local(cursor,n)}
# Internal only: cursor reconstructed in this call from a validated allocation.
sl_5b_draw_local <- function(cursor,n){n<-sl_5a_int(n,0L,100000L);sl_5a_need(n<=cursor$record$request$budget-cursor$used,'BUDGET','primitive-step budget exhausted');u<-k<-numeric(n);s<-cursor$state
  for(i in seq_len(n)){z<-sl_5b_step(s);s<-z$state;u[[i]]<-z$uniform;k[[i]]<-z$numerator};cursor$state<-s;cursor$used<-as.integer(cursor$used+n);list(schema='SimLang-I5B-uniform-batch-v0.1',backend=sl_5b_backend,numerators=k,uniforms=u,primitive_steps=n,cursor=cursor,scientific_admission='not_established')}
