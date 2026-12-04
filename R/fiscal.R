# Cash-accounting satellite: actual official accounts plus explicit conditional projections.
# This module is calibrated/accounting-based; its individual lines are not DSGE observables.
fiscal_history <- function(macro, directory = NULL) {
 if(is.null(directory))directory<-attr(macro,'extension_directory')
 if(is.null(directory))directory<-'data/extension'
 read <- function(name) read.csv(file.path(directory,paste0(name,'.csv')),stringsAsFactors=FALSE,check.names=FALSE)
 main<-read('finance');rev<-read('revenue');oe<-read('operating');de<-read('development');debt<-read('debt')
 dates<-macro$date
 take<-function(d){
  if(anyDuplicated(d$date))stop('Duplicate fiscal dates after selecting a specific account.')
  as.numeric(d$value[match(dates,as.Date(d$date))])
 }
 h<-data.frame(date=dates,nominal_gdp=macro$nominal_gdp)
 for(v in unique(main$variable))h[[paste0('main_',v)]]<-take(main[main$variable==v,])
 definitions<-data.frame(account=character(),group=character(),label=character())
 add<-function(name,group,label,d){h[[name]]<<-take(d);definitions<<-rbind(definitions,data.frame(account=name,group=group,label=label))}
 lookup<-read('fiscal_lookup')
 label<-function(file,category,variable){
  d<-lookup[lookup$file==file & lookup$variable==variable & (is.na(lookup$category)|lookup$category==category),]
  if(nrow(d))as.character(d$variable_en[1])else gsub('_',' ',variable)
 }
 for(cat in unique(rev$category[rev$category!='total'])){
  d<-rev[rev$category==cat,];vars<-unique(d$variable[d$variable!='total'])
  if(!length(vars))vars<-'total'
  for(v in vars)add(paste0('rev_',cat,'_',v),'Revenue',paste(gsub('_',' ',cat),label('revenue',cat,v),sep=': '),d[d$variable==v,])
 }
 for(v in setdiff(unique(oe$object),c('total','debt_service_dom','debt_service_ext')))
  add(paste0('oe_',v),'Operating expenditure',label('oe','',v),oe[oe$object==v,])
 for(cat in setdiff(unique(de$category),'total')){
  d<-de[de$category==cat,];vars<-setdiff(unique(d[["function"]]),'total');if(!length(vars))vars<-'total'
  for(v in vars)add(paste0('de_',cat,'_',v),'Development expenditure',paste(cat,v,sep=': '),d[d[["function"]]==v,])
 }
 h$debt<-take(subset(debt,sector=='total' & type=='total' & maturity=='total'))
 rev_names<-definitions$account[definitions$group=='Revenue'];oe_names<-definitions$account[definitions$group=='Operating expenditure'];de_names<-definitions$account[definitions$group=='Development expenditure']
 sum_rows<-function(keys)rowSums(h[,keys,drop=FALSE],na.rm=FALSE)
 h$revenue_reconciliation<-h$main_revenue-sum_rows(rev_names)
 h$oe_reconciliation<-h$main_spending_oe-sum_rows(oe_names)
 h$de_reconciliation<-h$main_spending_de_gross-sum_rows(de_names)
 h$covid19<-h$main_spending_covid19;h$covid19[is.na(h$covid19)&is.finite(h$main_balance)]<-0
 h$loan_recoveries<-h$main_spending_de_gross-h$main_spending_de_net
 h$balance_residual<-h$main_revenue-h$main_spending_oe-h$main_spending_de_net-h$covid19-h$main_balance
 h$financing_residual<-h$main_balance+h$main_domestic_net+h$main_foreign_net+h$main_asset_use
 debt_total<-subset(debt,sector=='total' & type=='total' & maturity=='total')
 h$debt_opening<-debt_total$value[match(quarter_start(dates-1),as.Date(debt_total$date))];h$stock_flow_adjustment<-h$debt-h$debt_opening+h$main_balance
 attr(h,'definitions')<-definitions
 h
}

fiscal_audit <- function(history) {
 keys<-c('balance_residual','financing_residual','revenue_reconciliation','oe_reconciliation','de_reconciliation')
 do.call(rbind,lapply(keys,function(key){x<-history[[key]];data.frame(check=key,n=sum(is.finite(x)),max_abs_RM_million=if(any(is.finite(x)))max(abs(x),na.rm=TRUE)else NA_real_)}))
}

# Fiscal forecasts are central-path accounting projections, not posterior credible intervals.
fiscal_projection <- function(fit, forecast, directory=NULL, rollover=.05) {
 if(!is.finite(rollover)||rollover<0||rollover>1)stop('Refinancing pass-through must be between zero and one (inclusive).')
 macro<-fit$training$raw;origin<-max(macro$date);history<-fiscal_history(macro,directory)
 definitions<-attr(history,'definitions')
 finite<-is.finite(history$main_balance)&is.finite(history$debt)
 if(!any(finite))stop('No joint fiscal/debt anchor in the estimation window.')
 anchor<-max(which(finite));anchor_date<-history$date[anchor]
 paths<-intersect(c('Baseline','Scenario A','Scenario B','Scenario'),unique(forecast$path))
 if(!'Baseline'%in%paths)stop('A paired baseline is required for fiscal projections.')
 dates<-seq(anchor_date,max(forecast$date),by='quarter')[-1]
 qtr<-function(x)as.integer(format(x,'%m'))
 value<-function(path,key,date,default=0){
  x<-forecast$median[forecast$path==path&forecast$variable==key&forecast$date==date]
  if(length(x)&&is.finite(x[1]))x[1]else default
 }
 # Seasonal expenditure/GDP ratios from the last three matching fiscal quarters only.
 ratio<-function(account,date){
  ok<-which(history$date<=anchor_date&qtr(history$date)==qtr(date)&is.finite(history[[account]])&history$nominal_gdp>0)
  if(!length(ok))return(0)
  ok<-tail(ok,3L);mean(history[[account]][ok]/history$nominal_gdp[ok])
 }
 seasonal<-function(date){
  ok<-which(qtr(macro$date)==qtr(date)&macro$real_gdp_sa>0&macro$real_gdp_nsa>0)
  if(!length(ok))return(1)
  ok<-tail(ok,3L);mean(macro$real_gdp_nsa[ok]/macro$real_gdp_sa[ok])
 }
 base_levels<-data.frame(date=dates,gdp=NA_real_,employment=NA_real_,real_gdp=NA_real_,deflator=NA_real_)
 real<-tail(macro$real_gdp_sa,1);price<-tail(macro$deflator_index,1);emp<-tail(macro$employment_persons,1)
 for(j in seq_along(dates)){
  d<-dates[j];m<-match(d,macro$date)
  if(!is.na(m)){
   base_levels$gdp[j]<-macro$nominal_gdp[m];base_levels$employment[j]<-macro$employment_persons[m]
   base_levels$real_gdp[j]<-macro$real_gdp_sa[m];base_levels$deflator[j]<-macro$deflator_index[m]
  }else{
   real<-real*(1+value('Baseline','gdp',d)/100);price<-price*(1+value('Baseline','deflator',d)/100);emp<-emp*(1+value('Baseline','employment_growth',d)/100)
   emp<-value('Baseline','employment_persons',d,emp)
   base_levels$gdp[j]<-real*price*seasonal(d);base_levels$employment[j]<-emp;base_levels$real_gdp[j]<-real;base_levels$deflator[j]<-price
  }
 }
 ds<-history$oe_debt_service;stock<-history$debt_opening
 use<-tail(which(is.finite(ds)&is.finite(stock)&stock>0&history$date<=anchor_date),4L)
 if(length(use)<4L)stop('Four quarters of debt-service/debt stock data are required.')
 effective_rate<-sum(ds[use])/sum(stock[use])
 output<-list()
 for(path in paths){
  debt_previous<-history$debt[anchor];delta_rate<-0
  nominal_history<-macro$nominal_gdp[macro$date<=anchor_date]
  real<-tail(macro$real_gdp_sa,1);price<-tail(macro$deflator_index,1);emp<-tail(macro$employment_persons,1)
  for(j in seq_along(dates)){
   d<-dates[j];base<-base_levels[j,];historical_macro<-d<=origin
   if(historical_macro){real<-base$real_gdp;price<-base$deflator;emp<-base$employment}else{
    real<-real*(1+value(path,'gdp',d)/100);price<-price*(1+value(path,'deflator',d)/100);emp<-value(path,'employment_persons',d,emp*(1+value(path,'employment_growth',d)/100))
   }
   nominal<-if(historical_macro)base$gdp else real*price*seasonal(d)
   real_gap<-100*log(real/base$real_gdp);price_gap<-100*log(price/base$deflator)
   consumption_gap<-value(path,'consumption',d)-value('Baseline','consumption',d)
   government_gap<-value(path,'government',d)-value('Baseline','government',d)
   tax<-value(path,'tax_wedge',d)-value('Baseline','tax_wedge',d)
   transfers<-value(path,'transfers_wedge',d)-value('Baseline','transfers_wedge',d)
   capex<-value(path,'public_capex_wedge',d)-value('Baseline','public_capex_wedge',d)
   accounts<-setNames(numeric(nrow(definitions)),definitions$account)
   for(k in names(accounts)){
    gap<-if(startsWith(k,'rev_tax_direct'))real_gap+price_gap+tax else
     if(startsWith(k,'rev_tax_indirect'))consumption_gap+price_gap else
     if(startsWith(k,'rev_non_tax'))real_gap+price_gap else
     if(startsWith(k,'rev_'))0 else
     if(k%in%c('oe_emoluments','oe_supplies_services'))government_gap+price_gap else
     if(k=='oe_subsidies_sa')transfers+price_gap else
     if(startsWith(k,'de_'))capex+price_gap else price_gap
    accounts[k]<-ratio(k,d)*base$gdp*exp(gap/100)
   }
   delta_rate<-(1-rollover)*delta_rate+rollover*(value(path,'opr',d)-value('Baseline','opr',d))/400
   accounts['oe_debt_service']<-(effective_rate+delta_rate)*debt_previous
   if(accounts['oe_debt_service']<0)stop('Scenario implies negative debt service; review the shock scale.')
   revenue_reconciliation<-ratio('revenue_reconciliation',d)*base$gdp
   oe_reconciliation<-ratio('oe_reconciliation',d)*base$gdp
   de_reconciliation<-ratio('de_reconciliation',d)*base$gdp
   revenue<-sum(accounts[definitions$group=='Revenue'])+revenue_reconciliation
   operating<-sum(accounts[definitions$group=='Operating expenditure'])+oe_reconciliation
   gross_de<-sum(accounts[definitions$group=='Development expenditure'])+de_reconciliation
   recoveries<-ratio('loan_recoveries',d)*base$gdp
   net_de<-gross_de-recoveries
   covid<-0 # The historical Fund is retained; no future appropriation is assumed.
   balance<-revenue-operating-net_de-covid
   sfa<-0 # Explicit future stock-flow assumption; historical residual is never hidden.
   debt_closing<-debt_previous-balance+sfa
   if(!is.finite(debt_closing)||debt_closing<0)stop('The projection implies a negative gross debt stock; review the scenario scale.')
   aggregate<-c(revenue_total=revenue,operating_total=operating,development_gross=gross_de,
    loan_recoveries=recoveries,development_net=net_de,covid19=covid,overall_balance=balance,
    primary_balance=balance+accounts['oe_debt_service'],net_financing=-balance,
    debt_opening=debt_previous,stock_flow_adjustment=sfa,debt_closing=debt_closing,
    revenue_reconciliation=revenue_reconciliation,oe_reconciliation=oe_reconciliation,de_reconciliation=de_reconciliation)
   names(aggregate)<-sub('\\.oe_debt_service$','',names(aggregate))
   nominal_history<-c(nominal_history,nominal)
   annual_gdp<-sum(tail(nominal_history,4L))
   long<-data.frame(date=d,path=path,status=if(historical_macro)'Fiscal nowcast; observed macro'else'Conditional projection',
    account=c(names(accounts),names(aggregate)),value_RM_million=c(unname(accounts),unname(aggregate)),
    nominal_GDP_RM_million=nominal,employment_persons=emp,
    employment_difference_persons=emp-base$employment,
    debt_to_annual_GDP_pct=100*debt_closing/annual_gdp,
    effective_quarterly_debt_rate=effective_rate+delta_rate)
   output[[length(output)+1L]]<-long
   debt_previous<-debt_closing
  }
 }
 result<-do.call(rbind,output)
 attr(result,'definitions')<-definitions
 attr(result,'assumptions')<-list(refinancing_pass_through=rollover,effective_quarterly_rate=effective_rate,
   fiscal_anchor=anchor_date,future_stock_flow_adjustment=0,forecast_type='Central-path accounting projection; no fiscal credible intervals')
 result
}
