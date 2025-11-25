

*---------------------------------------------------------------
*            
*            人工智能、资本-技能互补与企业全要素生产率
*
*---------------------------------------------------------------
clear all
use 人工智能_资本技能互补与企业全要素生产率_数据.dta,clear
xtset 上市代码 Year

global control_w1 "WSize_w1 Age_w1 Lev_w1 SaleGrowth_w1 Cfo_w1 ROA_w1 Tobin_q_w1 Liquid_w1 Board_w1 SOE_w1"

*------------------
*（1）描述性统计
*------------------
logout,save(result) word replace dec(4):tabstat lp_w1 ln_AI_w1 $control_w1 ,stat(count mean sd min median max) c(s)

*------------------------------
*（2）基准回归结果
*------------------------------
xtreg lp_w1 ln_AI_w1 i.Year , fe cluster(上市代码)
est sto b1
xtreg lp_w1 ln_AI_w1 i.Year $control_w1, fe cluster(上市代码)
est sto b2
esttab b1 b2 ,b(%7.4f) t(%12.4f) ar2(%6.4f) star(* 0.1 ** 0.05 *** 0.01) scalar(N) compress nogaps replace  drop(*.Year)

*------------------
*（3）稳健性检验
*------------------
*（3.1）替换全要素生产率指标
xtreg op_w1 ln_AI_w1 i.Year $control_w1, fe cluster(上市代码)
est sto b3
xtreg WRDG_w1 ln_AI_w1 i.Year $control_w1, fe cluster(上市代码)
est sto b4
xtreg lpacf_w1 ln_AI_w1 i.Year $control_w1, fe cluster(上市代码)
est sto b5
xtreg opacf_w1 ln_AI_w1 i.Year $control_w1, fe cluster(上市代码)
est sto b6
xtreg labprod_w1 ln_AI_w1 i.Year $control_w1, fe cluster(上市代码)
est sto b7
esttab b3 b4 b5 b6 b7 ,b(%7.4f) t(%12.4f) ar2(%6.4f) star(* 0.1 ** 0.05 *** 0.01) scalar(N) compress nogaps replace  drop(*.Year)

*（3.2）替换人工智能技术创新水平指标、解释变量滞后一期
xtreg lp_w1 ln_AI1_w1 i.Year $control_w1, fe cluster(上市代码)
est sto b8
xtreg lp_w1 ln_AI2_w1 i.Year $control_w1, fe cluster(上市代码)
est sto b9
xtreg lp_w1 ln_AIrobdrop_w1 i.Year $control_w1, fe cluster(上市代码)
est sto b10
xtreg lp_w1 ln_AIcnipa_w1 i.Year $control_w1, fe cluster(上市代码)
est sto b11
esttab b8 b9 b10 b11 ,b(%7.4f) t(%12.4f) ar2(%6.4f) star(* 0.1 ** 0.05 *** 0.01) scalar(N) compress nogaps replace  drop(*.Year)

*（3.3）高维固定效应
reghdfe lp_w1 ln_AI_w1 $control_w1, absorb(上市代码 i.Year#i.Industry) vce(cluster 上市代码)
est sto b12
reghdfe lp_w1 ln_AI_w1 $control_w1, absorb(上市代码 i.Year#i.Province) vce(cluster 上市代码)
est sto b13
reghdfe lp_w1 ln_AI_w1 $control_w1, absorb(上市代码 i.Year#i.Industry i.Year#i.Province) vce(cluster 上市代码)
est sto b14
esttab b12 b13 b14,b(%7.4f) t(%12.4f) ar2(%6.4f) star(* 0.1 ** 0.05 *** 0.01) scalar(N) compress nogaps replace 

**（3.4）外生事件冲击：
*2015年以后，POST 为1，否则为0；企业申请人工智能专利，TREAT 为1，否则为0
dropvars post treat treat_post
gen post=1 if Year>=2016          //2015年10月分布式版AlphaGo分先以5:0击败了欧洲围棋冠军华裔法籍职业棋手樊麾二段
replace post=0 if Year<2016

gen treat=1 if AI发明专利数量!=0  //企业申请人工智能专利
replace treat=0 if treat==.

gen treat_post=treat*post         //AI与时间的交乘项
xtreg lp_w1  treat_post $control_w1 i.Year, fe cluster(上市代码)
est sto b15
xtreg op_w1  treat_post $control_w1 i.Year, fe cluster(上市代码)
est sto b16
esttab b15 b16,b(%7.4f) t(%12.4f) ar2(%6.4f) star(* 0.1 ** 0.05 *** 0.01) scalar(N) compress nogaps replace drop(*.Year)

*（3.5）内生性检验
dropvars ln_iv1 ln_iv2
egen asset_rank=xtile(Size),nq(10) by(Year)
bysort Year asset_rank:egen asset_sum=sum(ln_AI_w1)
bysort Year asset_rank:egen asset_count=count(ln_AI_w1)
g asset_mean=(asset_sum-ln_AI_w1)/(asset_count-1)    //同一年度、同一规模其他企业平均数
g ln_iv1=ln(1+asset_mean)

replace 每万人固定电话数量=20 if 每万人固定电话数量==. //缺失值设置为20
gen ln_iv2=上期互联网宽带接入端口*每万人固定电话数量/10000  //1984 年各城市每万人平均固定电话数量
tab Year,g(year_)

xtivreg2 lp_w1 $control_w1 year_2-year_11 (ln_AI_w1=ln_iv1 ln_iv2), fe cluster(上市代码) first small savefprefix(first)
eststo second
est restore firstln_AI_w1
outreg2 using 内生性.doc,keep(ln_iv1 ln_iv2) nocons noni nor2 noobs tstat e(N r2_a) tdec(4) bdec(4)  addtext(control_var, YES, year fe, YES, firm fe, YES) word title(endogeneity) ctitle(ln_AI) nonotes  //tstat:输出t检验值
est restore second
outreg2 using 内生性.doc,keep(ln_AI_w1) nocons noni nor2 noobs tstat e(N r2_a) tdec(4) bdec(4)  addtext(control_var, YES, year fe, YES, firm fe, YES) word title(endogeneity) ctitle(TFP_LP) nonotes

*------------------
*（4）机制检验
*------------------
*(4.1)资本份额（研发投入和固定资产规模）
dropvars intangible intangible_w1 fixed fixed_w1 新增无形资产投资_原值1 本期增加数_非无形资本投资_原值1
gen fixed=(新增固定资产投资/总资产)*100
gen 新增无形资产投资_原值1=新增无形资产投资_原值
gen 本期增加数_非无形资本投资_原值1=本期增加数_非无形资本投资_原值
replace 新增无形资产投资_原值1=0 if 新增无形资产投资_原值1==.
replace 本期增加数_非无形资本投资_原值1=0 if 本期增加数_非无形资本投资_原值1==.
gen intangible=((新增无形资产投资_原值1-本期增加数_非无形资本投资_原值1)/总资产)*100
winsor2 intangible fixed, suffix(_w1) cuts(1 99) by(Year)

xtreg fixed_w1 ln_AI_w1 i.Year $control_w1, fe cluster(上市代码)
est sto b17
xtreg intangible_w1 ln_AI_w1 i.Year $control_w1, fe cluster(上市代码)
est sto b18
esttab b17 b18,b(%7.4f) t(%12.4f) ar2(%6.4f) star(* 0.1 ** 0.05 *** 0.01) scalar(N) compress nogaps replace  drop(*.Year)

*(4.2)劳动力份额
dropvars high_edu low_edu  high_edu_w1 low_edu_w1
gen high_edu=((研究生及以上+本科)/(员工人数))*100
gen low_edu=((专科以上学历+高中及以下)/(员工人数))*100
winsor2 high_edu low_edu, suffix(_w1) cuts(1 99) by(Year)
xtreg high_edu_w1 ln_AI_w1 i.Year $control_w1, fe cluster(上市代码)
est sto b19
xtreg low_edu_w1 ln_AI_w1 i.Year $control_w1, fe cluster(上市代码) 
est sto b20
esttab b19 b20,b(%7.4f) t(%12.4f) ar2(%6.4f) star(* 0.1 ** 0.05 *** 0.01) scalar(N) compress nogaps replace  drop(*.Year)

*(4.3)要素替代效应和互补效应：物质资本密集度和无形资本密集度
dropvars kl_high1 kl_high1_w1 kl_high2  kl_high2_w1 kl_low1 kl_low2 kl_low1_w1 kl_low2_w1
gen kl_low1=((固定资产资产投资净值)/10000/(高中及以下+专科以上学历))
gen kl_low2=((无形资产投资余额-期末数_非无形资本投资)/10000/(高中及以下+专科以上学历))
gen kl_high1=((固定资产资产投资净值)/10000/(研究生及以上+本科))
gen kl_high2=((无形资产投资余额-期末数_非无形资本投资)/10000/(研究生及以上+本科))
winsor2 kl_high1 kl_high2 kl_low1 kl_low2, suffix(_w1) cuts(1 99) by(Year)
xtreg kl_low1_w1 ln_AI_w1 i.Year $control_w1, fe cluster(上市代码)
est sto b21
xtreg kl_low2_w1 ln_AI_w1 i.Year $control_w1, fe cluster(上市代码)
est sto b22
xtreg kl_high1_w1 ln_AI_w1 i.Year $control_w1, fe cluster(上市代码)
est sto b23
xtreg kl_high2_w1 ln_AI_w1 i.Year $control_w1, fe cluster(上市代码)
est sto b24
esttab b21 b22 b23 b24,b(%7.4f) t(%12.4f) ar2(%6.4f) star(* 0.1 ** 0.05 *** 0.01) scalar(N) compress nogaps replace  drop(*.Year)

*------------------
*（5）异质性分析
*------------------
*(5.1)高技术产业与非高技术产业
gen hightechp=0
replace hightechp=1 if 行业代码=="C26"|行业代码=="C27"|行业代码=="C34"|行业代码=="C35"|行业代码=="C37"|行业代码=="C38"|行业代码=="C39"|行业代码=="C40"|行业代码=="C43"

xtreg lp_w1 ln_AI_w1 i.Year $control_w1 if hightechp==1, fe cluster(上市代码)
est sto b25
xtreg lp_w1 ln_AI_w1 i.Year $control_w1 if hightechp==0, fe cluster(上市代码)
est sto b26
esttab b25 b26,b(%7.4f) t(%12.4f) ar2(%6.4f) star(* 0.1 ** 0.05 *** 0.01) scalar(N) compress nogaps replace  drop(*.Year)
*组间系数检验
bdiff, group(hightechp) model(cap xtreg lp_w1 ln_AI_w1 i.Year $control_w1,fe cluster(上市代码)) seed(620) reps(500) pdec(4) bs

*(5.2)行业数字化应用场景——中位数
dropvars digital_sum企业 上市公司数量_每年 digital_sum行业 digital_sum企业平均 digitalind_med highdigital
gen digital_sum企业=digital_sum云计算+digital_sum人工智能+digital_sum区块链+digital_sum大数据+digital_sum数字技术应用
replace digital_sum企业=0 if digital_sum企业==.
bys Year Industry:gen 上市公司数量_每年=_N
bys Year Industry:egen digital_sum行业=sum(digital_sum企业)
gen digital_sum企业平均=digital_sum行业/上市公司数量_每年
bys Year:egen digitalind_med = median(digital_sum企业平均)  //行业中位数

gen highdigital=1 if digital_sum企业平均>=digitalind_med
replace highdigital=0 if digital_sum企业平均<digitalind_med

xtreg lp_w1 ln_AI_w1 i.Year $control_w1 if highdigital==1, fe cluster(上市代码)
est sto b27
xtreg lp_w1 ln_AI_w1 i.Year $control_w1 if highdigital==0, fe cluster(上市代码)
est sto b28
esttab b27 b28,b(%7.4f) t(%12.4f) ar2(%6.4f) star(* 0.1 ** 0.05 *** 0.01) scalar(N) compress nogaps replace  drop(*.Year)
*组间系数检验
bdiff, group(highdigital) model(cap xtreg lp_w1 ln_AI_w1 i.Year $control_w1,fe cluster(上市代码)) seed(620) reps(500) pdec(4) bs

*-----------------------------------
*（6）人工智能技术创新细分类别的影响
*-----------------------------------
xtreg lp_w1 ln_symbols_w1 i.Year $control_w1 , fe cluster(上市代码)
est sto b29
xtreg lp_w1 ln_learning_w1 i.Year $control_w1 , fe cluster(上市代码)
est sto b30
xtreg lp_w1 ln_robotics_w1 i.Year $control_w1 , fe cluster(上市代码)
est sto b31
xtreg lp_w1 ln_symbols_w1 ln_learning_w1 ln_robotics_w1 i.Year $control_w1 , fe cluster(上市代码)
est sto b32
esttab b29 b30 b31 b32,b(%7.4f) t(%12.4f) ar2(%6.4f) star(* 0.1 ** 0.05 *** 0.01) scalar(N) compress nogaps replace  drop(*.Year)

