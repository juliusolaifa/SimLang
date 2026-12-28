# I5A: pure allocation plans. No PRNG calls, states, sampling, execution or
# scientific admission. Registry records are immutable values, not transactions.
sl_5a_fail <- function(code,message) stop(structure(list(message=message,call=NULL,code=code),class=c('simlang_i5a_error','error','condition')))
sl_5a_need <- function(ok,code,message) if(!isTRUE(ok))sl_5a_fail(code,message)
sl_5a_int <- function(x,lo,hi){sl_5a_need(is.integer(x)&&length(x)==1L&&!is.na(x)&&is.null(attributes(x))&&x>=lo&&x<=hi,'INTEGER','bounded exact integer required');x}
sl_5a_id <- function(x){x<-sl_i3_id(x);sl_5a_need(nchar(x,type='bytes')<=4096L,'IDENTITY_BUDGET','identity exceeds byte profile');x}
sl_5a_seq <- function(x){sl_5a_need(is.list(x)&&is.null(attributes(x)),'SEQUENCE','unattributed ordered list required');x}
sl_5a_fields <- function(x,n){sl_5a_need(is.list(x)&&identical(names(x),n)&&identical(names(attributes(x)),'names'),'SCHEMA','exact ordered record fields required')}
sl_5a_roles <- c('data','method','resampling','partition','reference','policy','other')
sl_5a_address <- function(namespace,scenario,replicate,role,component,path=list()){
  namespace<-sl_5a_id(namespace);scenario<-sl_5a_id(scenario);replicate<-sl_5a_int(replicate,1L,2147483647L)
  role<-sl_5a_id(role);sl_5a_need(role %in% sl_5a_roles,'ROLE','unsupported outer-unit randomization role')
  component<-sl_5a_id(component);path<-sl_5a_seq(path);sl_5a_need(length(path)<=32L,'PATH_BUDGET','nested logical path too long');path<-lapply(path,sl_5a_id)
  list(namespace=namespace,scenario=scenario,replicate=replicate,role=role,component=component,path=path)
}
sl_5a_address_check <- function(a){sl_5a_fields(a,c('namespace','scenario','replicate','role','component','path'));z<-do.call(sl_5a_address,a);sl_5a_need(identical(a,z),'ADDRESS','noncanonical address');z}
# c is the role-qualified component. Length prefixes refer to UTF-8 bytes.
sl_5a_token <- function(a){a<-sl_5a_address_check(a);do.call(sl_i3_path,c(list('SimLang-I5A-address-v0.1',a$namespace,a$scenario,as.character(a$replicate),a$role,a$component,as.character(length(a$path))),a$path))}
sl_5a_config <- function(namespace,seed,capacity=100000L){
  list(schema='SimLang-I5A-config-v0.1',namespace=sl_5a_id(namespace),seed=sl_5a_int(seed,0L,2147483647L),capacity=sl_5a_int(capacity,1L,1000000L),allocator='append-only-full-stream-r1',backend_candidate="R-L'Ecuyer-CMRG",spacing_exponent=127L,state_realized=FALSE,dispatch_authorized=FALSE)
}
sl_5a_config_check <- function(c){sl_5a_fields(c,c('schema','namespace','seed','capacity','allocator','backend_candidate','spacing_exponent','state_realized','dispatch_authorized'));z<-sl_5a_config(c$namespace,c$seed,c$capacity);sl_5a_need(identical(z,c),'CONFIG','unsupported or mutated master configuration');z}
# Contract is the exact caller-supplied scientific operation identity/revision.
# Budget refers to primitive generator steps, NOT number of returned variates.
sl_5a_request <- function(address,contract,budget){list(address=sl_5a_address_check(address),contract=sl_5a_id(contract),budget=sl_5a_int(budget,1L,2147483647L))}
sl_5a_request_check <- function(q){sl_5a_fields(q,c('address','contract','budget'));z<-do.call(sl_5a_request,q);sl_5a_need(identical(z,q),'REQUEST','noncanonical allocation request');z}
sl_5a_start <- function(config){list(schema='SimLang-I5A-registry-v0.1',config=sl_5a_config_check(config),records=list(),state_realized=FALSE,dispatch_authorized=FALSE,scientific_admission='not_established')}
sl_5a_record <- function(q,slot){list(request=q,slot=slot,primitive_step_bound=q$budget,state_realized=FALSE,consumption_qualified=FALSE)}
sl_5a_check <- function(reg){
  sl_5a_fields(reg,c('schema','config','records','state_realized','dispatch_authorized','scientific_admission'));c<-sl_5a_config_check(reg$config);base<-sl_5a_start(c)
  sl_5a_need(identical(reg[names(base)!='records'],base[names(base)!='records']),'REGISTRY','registry header mutated')
  rec<-sl_5a_seq(reg$records);sl_5a_need(length(rec)<=c$capacity,'CAPACITY','allocation capacity exceeded')
  tokens<-vapply(seq_along(rec),function(i){z<-rec[[i]];sl_5a_fields(z,c('request','slot','primitive_step_bound','state_realized','consumption_qualified'));q<-sl_5a_request_check(z$request)
    sl_5a_need(identical(q$address$namespace,c$namespace),'NAMESPACE','foreign randomization namespace');sl_5a_need(identical(z,sl_5a_record(q,as.integer(i-1L))),'RECORD','slot, bound or qualification record mismatch');sl_5a_token(q$address)},character(1),USE.NAMES=FALSE)
  sl_5a_need(!anyDuplicated(tokens),'DUPLICATE_ADDRESS','duplicate logical address');tokens
}
# Batch registration is functional; on refusal no successor is returned.
# Matching uses full UTF-8 identity tokens, never a truncated hash.
sl_5a_register <- function(reg,requests){
  tokens<-sl_5a_check(reg);requests<-sl_5a_seq(requests);sl_5a_need(length(requests)<=1000000L,'BATCH_BUDGET','too many requests')
  qs<-lapply(requests,sl_5a_request_check)
  for(q in qs)sl_5a_need(identical(q$address$namespace,reg$config$namespace),'NAMESPACE','foreign randomization namespace')
  keys<-vapply(qs,function(q)sl_5a_token(q$address),character(1),USE.NAMES=FALSE)
  newkeys<-unique(keys[!keys %in% tokens]);n<-length(tokens)
  sl_5a_need(n+length(newkeys)<=reg$config$capacity,'CAPACITY','no unreserved slot remains')
  first<-match(newkeys,keys);added<-lapply(seq_along(first),function(i)sl_5a_record(qs[[first[[i]]]],as.integer(n+i-1L)))
  allrec<-c(reg$records,added);j<-match(keys,c(tokens,newkeys));slots<-integer(length(j))
  for(i in seq_along(j)){z<-allrec[[j[[i]]]];sl_5a_need(identical(z$request,qs[[i]]),'ADDRESS_CONFLICT','same address with changed contract or budget');slots[[i]]<-z$slot}
  reg$records<-c(reg$records,added);list(registry=reg,slots=as.list(slots),added=as.integer(length(added)))
}
sl_5a_lookup <- function(reg,address){tokens<-sl_5a_check(reg);a<-sl_5a_address_check(address);sl_5a_need(identical(a$namespace,reg$config$namespace),'NAMESPACE','foreign randomization namespace');j<-match(sl_5a_token(a),tokens);sl_5a_need(!is.na(j),'UNREGISTERED','lookup cannot allocate');reg$records[[j]]}
sl_5a_extension <- function(old,new){sl_5a_check(old);sl_5a_check(new);n<-length(old$records);identical(old$config,new$config)&&length(new$records)>=n&&identical(old$records,new$records[seq_len(n)])}
# Portable ASCII wire: hex of exact UTF-8 identities, canonical unsigned decimal
# integers, fixed header, ordered records. No evaluation/deserialization of code.
sl_5a_hex <- function(s)paste(sprintf('%02x',as.integer(charToRaw(enc2utf8(s)))),collapse='')
sl_5a_unhex <- function(s){sl_5a_need(is.character(s)&&length(s)==1L&&nchar(s)<=8192L&&grepl('^([0-9a-f]{2})+$',s,perl=TRUE),'WIRE_HEX','noncanonical identity hex');j<-seq.int(1L,nchar(s),by=2L);b<-as.raw(strtoi(substring(s,j,j+1L),16L));sl_5a_need(!any(b==as.raw(0)),'WIRE_HEX','embedded NUL');x<-rawToChar(b);Encoding(x)<-'UTF-8';sl_5a_need(validUTF8(x),'WIRE_HEX','invalid UTF-8');sl_5a_id(x)}
sl_5a_uint <- function(s,lo=0L,hi=2147483647L){sl_5a_need(is.character(s)&&length(s)==1L&&nchar(s)<=10L&&grepl('^(0|[1-9][0-9]*)$',s),'WIRE_INTEGER','noncanonical integer');v<-as.double(s);sl_5a_need(v>=lo&&v<=hi,'WIRE_INTEGER','integer outside profile');as.integer(v)}
sl_5a_encode <- function(reg){sl_5a_check(reg);c<-reg$config;h<-paste('SimLang-I5A-wire-v0.1',sl_5a_hex(c$namespace),c$seed,c$capacity,c$allocator,sep='\t')
  lines<-vapply(reg$records,function(z){q<-z$request;a<-q$address;paste(c(as.character(z$slot),sl_5a_hex(a$scenario),as.character(a$replicate),sl_5a_hex(a$role),sl_5a_hex(a$component),sl_5a_hex(q$contract),as.character(q$budget),as.character(length(a$path)),vapply(a$path,sl_5a_hex,character(1),USE.NAMES=FALSE)),collapse='\t')},character(1),USE.NAMES=FALSE);c(h,lines)}
sl_5a_decode <- function(lines){
  sl_5a_need(is.character(lines)&&is.null(attributes(lines))&&length(lines)>=1L&&length(lines)<=1000001L&&!anyNA(lines)&&all(nchar(lines,type='bytes')<=300000L),'WIRE','bounded character line sequence required');sl_5a_need(all(grepl('^[\t -~]+$',lines,perl=TRUE))&&!any(endsWith(lines,'\t')),'WIRE','invalid ASCII record or trailing delimiter')
  h<-strsplit(lines[[1L]],'\t',fixed=TRUE)[[1L]];sl_5a_need(length(h)==5L&&h[[1L]]=='SimLang-I5A-wire-v0.1'&&h[[5L]]=='append-only-full-stream-r1','WIRE_HEADER','unsupported wire header')
  c<-sl_5a_config(sl_5a_unhex(h[[2L]]),sl_5a_uint(h[[3L]]),sl_5a_uint(h[[4L]],1L,1000000L));reg<-sl_5a_start(c);sl_5a_need(length(lines)-1L<=c$capacity,'CAPACITY','wire exceeds capacity')
  rec<-lapply(seq_len(length(lines)-1L),function(i){f<-strsplit(lines[[i+1L]],'\t',fixed=TRUE)[[1L]];sl_5a_need(length(f)>=8L,'WIRE_RECORD','short record');k<-sl_5a_uint(f[[8L]],0L,32L);sl_5a_need(length(f)==8L+k,'WIRE_RECORD','path length mismatch');a<-sl_5a_address(c$namespace,sl_5a_unhex(f[[2L]]),sl_5a_uint(f[[3L]],1L),sl_5a_unhex(f[[4L]]),sl_5a_unhex(f[[5L]]),lapply(f[8L+seq_len(k)],sl_5a_unhex));sl_5a_record(sl_5a_request(a,sl_5a_unhex(f[[6L]]),sl_5a_uint(f[[7L]],1L)),sl_5a_uint(f[[1L]],0L,999999L))})
  reg$records<-rec;sl_5a_need(identical(sl_5a_encode(reg),lines),'WIRE_CANONICAL','wire does not roundtrip exactly');reg
}
