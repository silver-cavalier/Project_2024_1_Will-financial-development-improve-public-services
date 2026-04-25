xtset citynum year
xtunitroot ht service,trend demean

xtreg service financial fdi stru gov pgdp peo , fe  //个体固定效应
est store fe  //储存命名为fe
xtreg service financial fdi stru gov pgdp peo , re  //随机效应
est store re  //储存命名为re
hausman fe re,constant sigmamore //豪斯曼检验

// 描述性统计
tabstat financial env cul edu tra med fdi hc stru service pgdp gov peo urban sponge, stats(mean sd min max) col(stat) // 可以全选然后复制表格导出

// 基准回归
xtreg service financial i.year , fe robust
xtreg service financial pgdp gov urban fdi hc peo stru sponge i.year , fe robust
// xtreg service financial fin2 i.year , fe robust
xtreg service financial fin2 pgdp gov urban fdi hc peo stru sponge i.year , fe robust

// GMM
xtabond2 service L.service financial fdi stru gov pgdp hc urban peo sponge, gmm (service financial fdi stru pgdp urban gov hc peo, lag(1 2)) iv(gov hc sponge) robust small orthogonal

// 工具变量
// xtivreg service gov hc sponge (financial fdi stru pgdp urban peo = L.financial L.fdi L.stru L.pgdp L.urban L.peo) i.year, first fe
// gen iv = dis*user
xtivreg service gov hc fdi stru pgdp urban peo sponge (financial = iv) i.year, first fe 

// 其他稳健性检验
xtreg service L.financial pgdp gov urban fdi hc stru peo sponge i.year , fe robust
xtreg service L.L.financial pgdp gov urban fdi hc stru peo sponge i.year , fe robust
xtreg service L.L.L.financial pgdp gov urban fdi hc stru peo sponge i.year , fe robust

xtreg service_entropy financial fdi stru gov hc pgdp urban peo sponge i.year, fe robust

gen year1 = year if year<2016
xtset citynum year1
xtreg service financial pgdp gov urban fdi hc stru peo sponge i.year1 , fe robust
gen year2 = year if year>2015
xtset citynum year2
xtreg service financial pgdp gov urban fdi hc stru peo sponge i.year2 , fe robust



