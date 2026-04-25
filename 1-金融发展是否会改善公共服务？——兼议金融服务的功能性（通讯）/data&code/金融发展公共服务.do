xtset citynum year
xtunitroot ht service,trend demean
// xtunitroot ht edu,trend demean
// xtunitroot ht tra,trend demean
// xtunitroot ht env,trend demean
// xtunitroot ht cul,trend demean
// xtunitroot ht med,trend demean
// xtunitroot ht financial,trend demean

xtreg service financial fdi stru gov pgdp peo , fe  //个体固定效应
est store fe  //储存命名为fe
xtreg service financial fdi stru gov pgdp peo , re  //随机效应
est store re  //储存命名为re
hausman fe re,constant sigmamore //豪斯曼检验

// 描述性统计
tabstat financial env cul edu tra med fdi hc stru service pgdp gov peo urban, stats(mean sd min max) col(stat) // 可以全选然后复制表格导出

// 基准回归
xtreg service financial pgdp gov urban fdi hc peo stru i.year , fe robust
xtreg service financial fin2 pgdp gov urban fdi hc peo stru i.year , fe robust


// GMM
xtabond2 service L.service financial fdi stru gov pgdp hc urban peo, gmm (service financial fdi stru pgdp urban gov hc peo, lag(1 2)) iv(gov hc) robust small orthogonal

// 工具变量
xtivreg service gov hc (financial fdi stru pgdp urban peo = L.financial L.fdi L.stru L.pgdp L.urban L.peo) i.year, first fe
gen iv = dis*user
xtivreg service gov hc fdi stru pgdp urban peo (financial = iv) i.year, first fe 
// mmeiv service dyear2 dyear3 dyear4 dyear5 dyear6 dyear7 dyear8 dyear9 dyear10 dyear11 dyear12 dyear13 gov hc (financial fdi stru = iv5 {gov hc})


// 其他稳健性检验
xtreg service L.financial pgdp gov urban fdi hc stru peo i.year , fe robust
xtreg service L.L.financial pgdp gov urban fdi hc stru peo i.year , fe robust
xtreg service L.L.L.financial pgdp gov urban fdi hc stru peo i.year , fe robust

xtreg service_entropy financial fdi stru gov hc pgdp urban peo i.year, fe robust

gen year1 = year if year<2016
xtset citynum year1
xtreg service financial pgdp gov urban fdi hc stru peo i.year1 , fe robust
gen year2 = year if year>2015
xtset citynum year2
xtreg service financial pgdp gov urban fdi hc stru peo i.year2 , fe robust





// 产业升级交互影响
// 二三产业数据在gsy处
xtile chan_quintile = ersan_chan, nq()
tabulate chan_quintile
bysort chan_quintile: summarize ersan_chan

gen p1 = (ersan_chan  < 0.8)
gen p3 = (ersan_chan >= 0.8 & ersan_chan < 0.9)
gen p4 = (ersan_chan >= 0.9 )

gen fin_p1 = financial * p1
gen fin_p3 = financial * p3
gen fin_p4 = financial * p4

xtreg service financial pgdp gov urban fdi hc peo stru i.year fin_p1, fe robust
xtreg service financial pgdp gov urban fdi hc peo stru i.year fin_p3, fe robust
xtreg service financial pgdp gov urban fdi hc peo stru i.year fin_p4, fe robust



gen fin_p1_g = financial * p1*gov
gen fin_p3_g = financial * p3*gov
gen fin_p4_g = financial * p4*gov

xtreg service financial pgdp gov urban fdi hc peo stru i.year fin_p1_g, fe robust
xtreg service financial pgdp gov urban fdi hc peo stru i.year fin_p3_g, fe robust
xtreg service financial pgdp gov urban fdi hc peo stru i.year fin_p4_g, fe robust




// 产业结构交互影响
gen inter_stru = stru*financial
xtreg service financial gov inter_stru pgdp urban fdi hc peo stru i.year, fe robust

gen ind = (stru>1.2)
gen turn = (stru<=1.2 & stru>0.8)
gen serve = (stru<0.8)

gen fin_ind = financial * ind
gen fin_turn = financial * turn
gen fin_serve = financial * serve

xtreg service financial fin_ind pgdp gov urban fdi hc peo stru i.year , fe robust
xtreg service financial fin_turn pgdp gov urban fdi hc peo stru i.year , fe robust
xtreg service financial fin_serve pgdp gov urban fdi hc peo stru i.year , fe robust


gen fin_ind_g = financial * ind * gov
gen fin_turn_g = financial * turn * gov
gen fin_serve_g = financial * serve * gov

xtreg service financial fin_ind_g pgdp gov urban fdi hc peo stru i.year , fe robust
xtreg service financial fin_turn_g pgdp gov urban fdi hc peo stru i.year , fe robust
xtreg service financial fin_serve_g pgdp gov urban fdi hc peo stru i.year , fe robust



// 经济发展异质性
// 一线城市虚拟变量
gen first_tier = (strpos(city, "北京") > 0) | (strpos(city, "上海") > 0) | ///
                 (strpos(city, "广州") > 0) | (strpos(city, "深圳") > 0)


// 新一线城市虚拟变量
gen new_first_tier = (strpos(city, "成都") > 0) | (strpos(city, "重庆") > 0) | ///
                     (strpos(city, "杭州") > 0) | (strpos(city, "武汉") > 0) | ///
                     (strpos(city, "西安") > 0) | (strpos(city, "郑州") > 0) | ///
                     (strpos(city, "青岛") > 0) | (strpos(city, "长沙") > 0) | ///
                     (strpos(city, "天津") > 0) | (strpos(city, "苏州") > 0) | ///
                     (strpos(city, "南京") > 0) | (strpos(city, "东莞") > 0) | ///
                     (strpos(city, "宁波") > 0) | (strpos(city, "合肥") > 0) | ///
                     (strpos(city, "昆明") > 0)

// 二线城市虚拟变量
gen second_tier = (strpos(city, "佛山") > 0) | (strpos(city, "福州") > 0) | ///
                  (strpos(city, "无锡") > 0) | (strpos(city, "厦门") > 0) | ///
                  (strpos(city, "哈尔滨") > 0) | (strpos(city, "长春") > 0) | ///
                  (strpos(city, "南昌") > 0) | (strpos(city, "济南") > 0) | ///
                  (strpos(city, "沈阳") > 0) | (strpos(city, "大连") > 0) | ///
                  (strpos(city, "贵阳") > 0) | (strpos(city, "温州") > 0) | ///
                  (strpos(city, "石家庄") > 0) | (strpos(city, "泉州") > 0) | ///
                  (strpos(city, "南宁") > 0) | (strpos(city, "金华") > 0) | ///
                  (strpos(city, "常州") > 0) | (strpos(city, "珠海") > 0) | ///
                  (strpos(city, "惠州") > 0) | (strpos(city, "嘉兴") > 0) | ///
                  (strpos(city, "南通") > 0) | (strpos(city, "中山") > 0) | ///
                  (strpos(city, "保定") > 0) | (strpos(city, "兰州") > 0) | ///
                  (strpos(city, "台州") > 0) | (strpos(city, "徐州") > 0) | ///
                  (strpos(city, "太原") > 0) | (strpos(city, "绍兴") > 0) | ///
                  (strpos(city, "烟台") > 0)

//三线
gen third_tier = (strpos(city, "海口") > 0) | (strpos(city, "乌鲁木齐") > 0) | (strpos(city, "洛阳") > 0) | (strpos(city, "廊坊") > 0) | (strpos(city, "汕头") > 0) | (strpos(city, "聊城") > 0) | (strpos(city, "湖州") > 0) | (strpos(city, "咸阳") > 0) | (strpos(city, "盐城") > 0) | (strpos(city, "济宁") > 0) | (strpos(city, "漳州") > 0) | (strpos(city, "呼和浩特") > 0) | (strpos(city, "扬州") > 0) | (strpos(city, "赣州") > 0) | (strpos(city, "阜阳") > 0) | (strpos(city, "唐山") > 0) | (strpos(city, "镇江") > 0) | (strpos(city, "邯郸") > 0) | (strpos(city, "银川") > 0) | (strpos(city, "南阳") > 0) | (strpos(city, "桂林") > 0) | (strpos(city, "泰州") > 0) | (strpos(city, "遵义") > 0) | (strpos(city, "江门") > 0) | (strpos(city, "揭阳") > 0) | (strpos(city, "芜湖") > 0) | (strpos(city, "商丘") > 0) | (strpos(city, "连云港") > 0) | (strpos(city, "新乡") > 0) | (strpos(city, "淮安") > 0) | (strpos(city, "淄博") > 0) | (strpos(city, "绵阳") > 0) | (strpos(city, "菏泽") > 0) | (strpos(city, "渭南") > 0) | (strpos(city, "周口") > 0) | (strpos(city, "沧州") > 0) | (strpos(city, "信阳") > 0) | (strpos(city, "衡阳") > 0) | (strpos(city, "湛江") > 0) | (strpos(city, "三亚") > 0) | (strpos(city, "上饶") > 0) | (strpos(city, "邢台") > 0) | (strpos(city, "莆田") > 0) | (strpos(city, "柳州") > 0) | (strpos(city, "宿迁") > 0) | (strpos(city, "九江") > 0) | (strpos(city, "襄阳") > 0) | (strpos(city, "驻马店") > 0) | (strpos(city, "宜昌") > 0) | (strpos(city, "岳阳") > 0) | (strpos(city, "肇庆") > 0) | (strpos(city, "滁州") > 0) | (strpos(city, "威海") > 0) | (strpos(city, "德州") > 0) | (strpos(city, "泰安") > 0) | (strpos(city, "安阳") > 0) | (strpos(city, "荆州") > 0) | (strpos(city, "运城") > 0) | (strpos(city, "安庆") > 0) | (strpos(city, "宜春") > 0) | (strpos(city, "潮州") > 0) | (strpos(city, "清远") > 0) | (strpos(city, "开封") > 0) | (strpos(city, "宿州") > 0) | (strpos(city, "株洲") > 0) | (strpos(city, "蚌埠") > 0) | (strpos(city, "许昌") > 0) | (strpos(city, "宁德") > 0) | (strpos(city, "六安") > 0)			  
				  

gen first = financial*first_tier
gen new_first = financial*new_first_tier
gen best = first+ new_first

gen second = financial*second_tier
gen third = financial*third_tier
gen mid = second+ third

gen else = !(first_tier | new_first_tier | second_tier | third_tier)
gen last = financial*else


xtreg service financial last pgdp gov urban fdi hc peo stru i.year , fe robust
xtreg service financial mid pgdp gov urban fdi hc peo stru i.year , fe robust
xtreg service financial best pgdp gov urban fdi hc peo stru i.year , fe robust


gen last_g = last*gov
gen mid_g = mid*gov
gen best_g = best*gov

xtreg service financial last_g pgdp gov urban fdi hc peo stru i.year , fe robust
xtreg service financial mid_g pgdp gov urban fdi hc peo stru i.year , fe robust
xtreg service financial best_g pgdp gov urban fdi hc peo stru i.year , fe robust




//xthreg service fdi hc stru unemp gov pgdp peo, rx( financial ) qx( financial ) thnum(1) grid(300) trim(0.01) bs(3)


//内生性检验
// xtivreg service financial stru hc unemp gov pgdp peo (fdi=L.fdi), fe
// dmexogxt
// xtivreg service financial fdi hc unemp gov pgdp peo (stru=L.stru), fe
// dmexogxt
// xtivreg service financial fdi stru unemp gov pgdp peo (hc=L.hc), fe
// dmexogxt
// xtivreg service financial fdi hc stru gov pgdp peo (unemp=L.unemp), fe
// dmexogxt
// xtivreg service financial fdi hc unemp stru pgdp peo (gov=L.gov), fe
// dmexogxt
// xtivreg service financial fdi hc unemp gov stru peo (pgdp=L.pgdp), fe
// dmexogxt
// xtivreg service financial fdi hc unemp gov stru pgdp (peo=L.peo), fe
// dmexogxt


//调节效应
// gen inter1 = financial*gov
// xtreg service financial fdi stru gov pgdp inter1 , fe vce(cluster citynum)
// gen inter2 = financial*stru
// xtreg service financial fdi stru unemp gov gdp peo inter2 i.year, fe vce(cluster citynum)

// //交互效应
// xthreg service fdi hc stru unemp gov gdp peo, rx( financial ) qx( gov ) thnum(1) grid(300) trim(0.01) bs(3)
// xthreg service financial fdi hc stru unemp gdp peo, rx( gov ) qx( financial ) thnum(1) grid(300) trim(0.01) bs(3)

//分位数回归
//qregpd service financial fdi stru gov pgdp, id(citynum) fix(year) quantile(.2 .5 .8) instruments(financial fdi stru gov pgdp)
// qregpd service financial fdi stru gov pgdp, id(citynum) fix(year) quantile(.5) instruments(area fdi stru gov SC)



// distplot stru, recast(spike)
//
// gen s1 = (stru >= 0 & stru < 0.4)
// gen s2 = (stru >= 0.4 & stru < 0.8)
// gen s3 = (stru >= 0.8 & stru < 1.2)
// gen s4 = (stru >= 1.2 & stru < 1.6)
// gen s5 = (stru >= 1.6)
//
// gen fin_s1 = financial * s1
// gen fin_s2 = financial * s2
// gen fin_s3 = financial * s3
// gen fin_s4 = financial * s4
// gen fin_s5 = financial * s5
//
// xtreg service financial pgdp gov urban fdi hc peo stru i.year fin_s1, fe robust
// xtreg service financial pgdp gov urban fdi hc peo stru i.year fin_s2, fe robust
// xtreg service financial pgdp gov urban fdi hc peo stru i.year fin_s3, fe robust
// xtreg service financial pgdp gov urban fdi hc peo stru i.year fin_s4, fe robust
// xtreg service financial pgdp gov urban fdi hc peo stru i.year fin_s5, fe robust
//
//
// xtreg service financial pgdp gov urban fdi hc peo stru i.year if stru > 1, fe robust
// xtreg service financial pgdp gov urban fdi hc peo stru i.year if stru <= 1, fe robust



// // 政府规模交互影响
// gen inter = gov*financial
// xtreg service financial gov inter pgdp urban fdi hc peo stru i.year, fe robust
//
// gen iv0 = iv*gov
// xtivreg service gov hc fdi stru pgdp urban peo (financial inter = iv iv0) i.year, first fe
// xtivreg service gov hc (financial fdi stru pgdp urban peo inter = L.financial L.fdi L.stru L.pgdp L.urban L.peo L.inter) i.year, first fe 
// xtabond2 service L.service financial fdi stru gov pgdp hc urban peo inter , gmm (service financial fdi stru pgdp urban gov hc peo , lag(1 2)) iv(gov hc inter) robust small orthogonal
//
// distplot gov, recast(spike) //分布图
// histogram gov
//
// gen p1 = (gov >= 0 & gov < 1)
// gen p4 = (gov >= 1 & gov <= 2)
// gen p2 = (gov >= 2 & gov < 3)
// gen p3 = (gov >= 3 & gov < 4)
// gen p5 = (gov >= 4)
//
// gen fin_p1 = financial * p1
// gen fin_p2 = financial * p2
// gen fin_p3 = financial * p3
// gen fin_p4 = financial * p4
// gen fin_p5 = financial * p5
//
// xtreg service financial pgdp gov urban fdi hc peo stru i.year fin_p1, fe robust
// xtreg service financial pgdp gov urban fdi hc peo stru i.year fin_p2, fe robust
// xtreg service financial pgdp gov urban fdi hc peo stru i.year fin_p3, fe robust
// xtreg service financial pgdp gov urban fdi hc peo stru i.year fin_p4, fe robust
// xtreg service financial pgdp gov urban fdi hc peo stru i.year fin_p5, fe robust
//
//
//
// // 地理异质性
// gen east = (strpos(pro, "北京") > 0) | (strpos(pro, "天津") > 0) | ///
//            (strpos(pro, "河北") > 0) | (strpos(pro, "上海") > 0) | ///
//            (strpos(pro, "江苏") > 0) | (strpos(pro, "浙江") > 0) | ///
//            (strpos(pro, "福建") > 0) | (strpos(pro, "山东") > 0) | ///
//            (strpos(pro, "广东") > 0) | (strpos(pro, "海南") > 0) | ///
//            (strpos(pro, "辽宁") > 0)
//
// gen central = (strpos(pro, "山西") > 0) | (strpos(pro, "安徽") > 0) | ///
//               (strpos(pro, "江西") > 0) | (strpos(pro, "河南") > 0) | ///
//               (strpos(pro, "湖北") > 0) | (strpos(pro, "湖南") > 0) | ///
//               (strpos(pro, "重庆") > 0) | (strpos(pro, "吉林") > 0) | ///
//               (strpos(pro, "黑龙江") > 0)
//
// gen west = (strpos(pro, "内蒙古") > 0) | (strpos(pro, "广西") > 0) | ///
//            (strpos(pro, "四川") > 0) | (strpos(pro, "贵州") > 0) | ///
//            (strpos(pro, "云南") > 0) | (strpos(pro, "陕西") > 0) | ///
//            (strpos(pro, "甘肃") > 0) | (strpos(pro, "青海") > 0) | ///
//            (strpos(pro, "宁夏") > 0) | (strpos(pro, "新疆") > 0)
//		   
// xtreg service financial pgdp gov urban fdi hc peo stru i.year if east == 1, fe robust
// xtreg service financial pgdp gov urban fdi hc peo stru i.year if central == 1, fe robust
// xtreg service financial pgdp gov urban fdi hc peo stru i.year if west == 1, fe robust
//
//
//
//
// // 行政异质性
// gen municipality = (strpos(city, "北京") > 0) | (strpos(city, "天津") > 0) | ///
//                    (strpos(city, "上海") > 0) | (strpos(city, "重庆") > 0)
//				   
// gen provincial_capital = (strpos(city, "沈阳") > 0) | (strpos(city, "石家庄") > 0) | ///
//                          (strpos(city, "济南") > 0) | (strpos(city, "南京") > 0) | ///
//                          (strpos(city, "杭州") > 0) | (strpos(city, "福州") > 0) | ///
//                          (strpos(city, "广州") > 0) | (strpos(city, "南宁") > 0) | ///
//                          (strpos(city, "海口") > 0) | (strpos(city, "哈尔滨") > 0) | ///
//                          (strpos(city, "长春") > 0) | (strpos(city, "呼和浩特") > 0) | ///
//                          (strpos(city, "太原") > 0) | (strpos(city, "郑州") > 0) | ///
//                          (strpos(city, "武汉") > 0) | (strpos(city, "合肥") > 0) | ///
//                          (strpos(city, "南昌") > 0) | (strpos(city, "长沙") > 0) | ///
//                          (strpos(city, "西安") > 0) | (strpos(city, "兰州") > 0) | ///
//                          (strpos(city, "西宁") > 0) | (strpos(city, "银川") > 0) | ///
//                          (strpos(city, "乌鲁木齐") > 0) | (strpos(city, "成都") > 0) | ///
//                          (strpos(city, "贵阳") > 0) | (strpos(city, "昆明") > 0) | ///
//                          (strpos(city, "拉萨") > 0)
//
// gen general_city = !(municipality | provincial_capital)
//
//
// xtreg service financial pgdp gov urban fdi hc peo stru i.year if municipality == 1, fe robust
// xtreg service financial pgdp gov urban fdi hc peo stru i.year if provincial_capital == 1, fe robust
// xtreg service financial pgdp gov urban fdi hc peo stru i.year if general_city == 1, fe robust
//
//
//