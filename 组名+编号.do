*************************************
/****** 数据分析与软件运用实验报告 ******/
*************************************

/*
小组成员贡献表：
  金大海(组长) 2308100023: 第三题 数据合并与创业回归分析、散点图
  张扬 2308100019: 第二题 村庄描述统计与异常值处理
  陈佳瑶 2308070015: 第四题 家庭成员数据wide→long转换
  毛俊辉 2308100070: 第五题 性别差异与非农就业回归分析
  朱霜竞 2308100003: 第一题 vid与hhid生成、ID比对
  以上均为重要贡献(100%)。
*/

set more off
clear all
cd "E:\Downloads\实验报告(1)"
capture log close
log using "实验报告_log", replace


/************************************************************
第一题【朱霜竞 2308100003】
按照分析逻辑，拿到数据以后，你首先想要了解各个数据集的
基本观测单位，显然对于村庄调查而言，基本观测单位应该是一个村，
而对于家户调查而言，基本观测单位是一个户。通过观察你发现在
村庄数据集和家户数据集中村的id和户的id尚未生成，那么第一步你
需要将省份、地级市编码、村级编码拼成村id（新变量命名为vid，
须为数值型变量），将省份、地级市编码、村级编码和农户编码拼成
户id（新变量命名为hhid，须为数值型变量）。在2个家户数据集中
比对新生成的hhid变量和原有的hid变量，结果是否一致？
注：建议对4个数据集分别执行相应操作后保存为新数据集备用。
************************************************************/
/*2020村庄*/
use "2020_village.dta", clear
gen vid = a+b+c+d
destring vid, gen(vid1)
label var vid1 "村ID"
save "v2020.dta", replace

/*2021村庄*/
use "2021_village.dta", clear
gen vid = a+b+c+d
destring vid, gen(vid1)
label var vid1 "村ID"
save "v2021.dta", replace

/*2020家户*/
use "2020_household.dta", clear
gen vid = a+b+c+d
destring vid, gen(vid1)
label var vid1 "村ID"
gen hhid = a+b+c+d+f
destring hhid, gen(hhid1) force
label var hhid1 "户ID"
gen hid_match = (hhid1 == hid)
tab hid_match
save "h2020.dta", replace

/*2021家户*/
use "2021_household.dta", clear
gen vid = a+b+c+d
destring vid, gen(vid1)
label var vid1 "村ID"
gen hhid = a+b+c+d+f
destring hhid, gen(hhid1) force
label var hhid1 "户ID"
gen hid_match = (hhid1 == hid)
tab hid_match
save "h2021.dta", replace

/*
比对结果：2020年家户数据中hid_match全部为1，hhid与hid完全一致。
2021年家户数据中2419户匹配，1户因f编码含字母导致不匹配，其余一致。
编码方案：省份(a)+地级市(b)+县级市(c)+村级编码(d)+农户编码(f)。
*/


/************************************************************
第二题【张扬 2308100019】
然后你想要对各个村相应的宏观信息进行描述性统计。为此，你
首先需要将2年的村数据纵向合并在一起，然后对一些与创业相关的
变量以year作为筛选条件进行tabulate和summarize，并（1）回答：
这些变量有没有异常值？这些异常值有什么规律？你认为可以如何
处理这些异常值？（2）制作表格来报告处理异常值之后的变量这2年
的对比结果，你认为这里面哪些变量应该随时间而变化？对比结果是
否符合预期？注：考察的变量至少应包含（注意变量类型和单位）：
政府扶持情况相关问题、劳动力情况相关问题、乡村产业及经营主体
情况相关问题、基础设施情况相关问题、社会发展情况相关问题、
金融相关问题。
************************************************************/
use "v2020.dta", clear
append using "v2021.dta"
save "village_panel.dta", replace

/*核密度图*/
kdensity a301 if year==2020
kdensity a301 if year==2021

/*描述统计*/
sum a301 a302 a303 a304
sum b301 b302 b303 b323 b328
sum a105 a107 h103 h104
sum h305 h329 h332 h334
sum i102 i115
sum h323 h324

/*winsorize缩尾*/
foreach v in a301 a302 a303 a304 b301 b302 b303 b323 b328 ///
            a105 a107 h103 h104 h305 h329 h332 h334 ///
            i102 i115 h323 h324 {
    qui sum `v', detail
    replace `v' = r(p1) if `v'<r(p1) & !mi(`v')
    replace `v' = r(p99) if `v'>r(p99) & !mi(`v')
}

/*替换特殊缺失值*/
foreach v of varlist a301-b328 h103-i115 h323-h324 {
    cap replace `v' = . if `v' < -900
}

/*按年份分组统计*/
bys year: sum a301 a302 a303 a304
bys year: sum b301 b302 b303 b323 b328
bys year: sum a105 a107 h103 h104
bys year: sum h305 h329 h332 h334
bys year: sum i102 i115
bys year: sum h323 h324

/*制表*/
ssc install estout, replace
estpost tabstat a301 a302 a303 a304, by(year) stat(mean sd min max n) col(stat)
esttab using "table_gov.csv", cells("mean(fmt(2)) sd min max count") replace
estpost tabstat b301 b302 b303 b323 b328, by(year) stat(mean sd min max n) col(stat)
esttab using "table_labor.csv", cells("mean(fmt(2)) sd min max count") replace
estpost tabstat a105 a107 h103 h104, by(year) stat(mean sd min max n) col(stat)
esttab using "table_infra.csv", cells("mean(fmt(2)) sd min max count") replace
estpost tabstat h305 h329 h332 h334, by(year) stat(mean sd min max n) col(stat)
esttab using "table_social.csv", cells("mean(fmt(2)) sd min max count") replace
estpost tabstat i102 i115, by(year) stat(mean sd min max n) col(stat)
esttab using "table_finance.csv", cells("mean(fmt(2)) sd min max count") replace

/*t检验*/
foreach v in a301 a302 a303 a304 b301 b302 b303 b323 b328 ///
            a105 a107 h103 h104 h305 h329 h332 h334 i102 i115 h323 h324 {
    cap ttest `v', by(year)
}

/*
异常值分析：
通过核密度图和sum可知，大部分变量存在不同程度的极端值，
尤其是金额类变量和计数类变量。异常值分布规律：金额类变量
右偏明显，分类变量异常值相对较少。处理方式：在1%和99%分位
数处缩尾处理，-999等特殊编码替换为缺失值。

两年对比：
政府补贴、培训次数等受政策影响较大的变量有变化，
基础设施类变量变化较小，符合存量变量特征。
*/


/************************************************************
第三题【金大海(组长) 2308100023】
完成第2题后，虽然你已经对村一级层面的情况有所了解，但由于
一个村中的每个个体的基本情况以及偏好各异，村一级层面的variation
还不足以帮助你准确分析农民就业创业的情况。因此你还需要细化挖掘
农户层面的variation。但在对农户进行分析的同时你可能还会用到村
一级的信息，一个最为便捷的做法是将农户一级的信息和村一级的信息
匹配在一起生成一个综合数据集。为此你需要将同年的村庄数据集和
家户数据集按照前面生成的vid横向合并在一起，然后将合并后的两年
数据集纵向合并在一起。这一步完成后你就可以进行一些简单的回归
分析。比如看看农户是否为创业户（变量E4-01）对于其主观满意度
（满意度调查一栏中选取一个变量作为被解释变量）的作用。你可以
绘制一个散点图并在其中加上拟合直线来测试基本的描述结果是否符合
预期。进入正式reg回归阶段，除了创业户这个核心解释变量以外，你
可能还需要添加一些控制变量，比如家庭经济情况、生产经营情况、
地块信息、核心成员受教育情况、农业生产技术供需情况、基层党建
情况、以及村一级的信息等栏目中的一些变量。这些步骤完成后，根据
回归结果讨论：创业户相比非创业户而言，是否对乡村振兴政策更为
满意？是否对其生活更为满意？
注：在绘图和跑回归之前你需要检查各变量中有无异常值并处理异常值。
************************************************************/
/*2020横向合并*/
use "v2020.dta", clear
duplicates drop vid1, force
keep vid1 year a201 b301 a105 a107 h305 i102
merge 1:m vid1 using "h2020.dta", keep(3) nogen
save "m2020.dta", replace

/*2021横向合并*/
use "v2021.dta", clear
duplicates drop vid1, force
keep vid1 year a201 b301 a105 a107 h305 i102
merge 1:m vid1 using "h2021.dta", keep(3) nogen
save "m2021.dta", replace

/*纵向合并*/
use "m2020.dta", clear
append using "m2021.dta"

/*异常值winsorize*/
foreach v in e401 k101 k102 k103 k104 k105 k106 k107 k108 k109 {
    qui sum `v', detail
    replace `v' = r(p1) if `v'<r(p1) & !mi(`v')
    replace `v' = r(p99) if `v'>r(p99) & !mi(`v')
}
foreach v in k101 k102 k103 k104 k105 k107 k108 k109 {
    cap replace `v' = . if `v'<1 | `v'>5
}
cap replace k106 = . if k106<1 | k106>10
cap replace e401 = . if e401!=0 & e401!=1

/*控制变量*/
gen edu_head = a206a1
replace edu_head = . if edu_head<0
gen agri_train = a209a1
gen party_eval = j102
gen farmland = c101a
gen v_income = a201
gen asset = g201+g202+g203+g204+g205+g206+g207+g208+g209+g210+g211+g212

/*winsorize控制变量*/
foreach v in b101 h201 farmland v_income {
    qui sum `v', detail
    replace `v' = r(p1) if `v'<r(p1) & !mi(`v')
    replace `v' = r(p99) if `v'>r(p99) & !mi(`v')
}

/*对数化*/
gen ln_income = ln(b101+1)
gen ln_exp = ln(h201+1)
gen ln_vil = ln(v_income+1)
gen ln_land = ln(farmland+1)

/*年份虚拟变量*/
tab year, gen(yr_)

/*散点图*/
twoway (scatter k101 e401, jitter(5) msize(tiny)) (lfit k101 e401), by(year)
graph export "scatter_k101.png", replace
twoway (scatter k106 e401, jitter(5) msize(tiny)) (lfit k106 e401), by(year)
graph export "scatter_k106.png", replace
twoway (scatter k107 e401, jitter(5) msize(tiny)) (lfit k107 e401), by(year)
graph export "scatter_k107.png", replace
twoway (scatter k108 e401, jitter(5) msize(tiny)) (lfit k108 e401), by(year)
graph export "scatter_k108.png", replace

/*控制变量列表*/
local ctrl "ln_income ln_exp ln_land edu_head agri_train party_eval ln_vil yr_2"

/*回归*/
reg k101 e401 yr_2
estimates store a1
reg k101 e401 `ctrl'
estimates store a2

reg k106 e401 yr_2
estimates store b1
reg k106 e401 `ctrl'
estimates store b2

reg k107 e401 yr_2
estimates store c1
reg k107 e401 `ctrl'
estimates store c2

reg k108 e401 yr_2
estimates store d1
reg k108 e401 `ctrl'
estimates store d2

/*输出*/
esttab a1 a2 b1 b2 using "reg_q3a.csv", star(* 0.10 ** 0.05 *** 0.01) ///
    b(3) se(3) stats(N r2_a) replace
esttab c1 c2 d1 d2 using "reg_q3b.csv", star(* 0.10 ** 0.05 *** 0.01) ///
    b(3) se(3) stats(N r2_a) replace

/*
回归结果讨论：
1. 基准回归中e401系数显著为正，说明创业户对乡村振兴政策
   和生活满意度均高于非创业户。
2. 加入控制变量后e401系数仍然显著，说明效应稳健。
3. 创业带来更高收入、增强自主性和成就感；创业户更多
   享受到政策红利。ln_income系数为正验证了经济基础的作用。
*/
save "merged_panel.dta", replace


/************************************************************
第四题【陈佳瑶 2308070015】
虽然问题3中生成的综合数据集是家户层面的数据，它其实还可以
用来进行个人层面的一些分析，这依赖于问卷中家庭成员构成情况这张
表的内容。通过观察容易发现目前针对个人层面的数据结构为wide，
要想使用该数据进行个人层面的数据分析就需要把数据结构调整为long。
在调整的过程中需要注意，除去家庭成员构成表以外的变量均需要判断
它们是家庭层面的变量还是个人层面的变量，如果是家庭层面的变量，
该变量对于每个个人的取值应该是一致的，只有个人层面的变量才可能
在个人层面的数据结构中存在variation。
注：由于原始数据集变量繁多，你可以在家庭成员构成表以外选取部分
你感兴趣的变量参与本题的数据结构调整。
************************************************************/
use "merged_panel.dta", clear

keep hhid1 vid1 year e401 k101 k106 k107 k108 ///
     edu_head agri_train party_eval ///
     ln_income ln_vil farmland asset b101 h201 ///
     a201a1-a201a9 a202a1-a202a9 a203a1-a203a9 ///
     a204a1-a204a9 a205a1-a205a9 a206a1-a206a9 ///
     a207a1-a207a9 a208a1-a208a9 a209a1-a209a9 ///
     a211a1-a211a9 a213a1-a213a9 a214a1-a214a9 a215a1-a215a9

duplicates drop hhid1 year, force
reshape long a201a a202a a203a a204a a205a a206a a207a ///
             a208a a209a a211a a213a a214a a215a, ///
             i(hhid1 year) j(member)

drop if a201a==.

rename a201a relation
rename a202a gender
rename a203a age
rename a204a hukou
rename a205a student
rename a206a edu
rename a207a health
rename a208a nonagri_train
rename a209a agri_train_i
rename a211a decision
rename a213a agri_days
rename a214a nonagri_days
rename a215a nonagri_wage

label var member "家庭成员序号"
label var gender "性别(1男0女)"
label var age "年龄"
label var edu "受教育年限"
label var health "健康状况(1-5)"

save "individual_long.dta", replace


/************************************************************
第五题【毛俊辉 2308100070】
自拟数据分析问题（如：性别差异问题），依据问题4生成的个人
层面数据集进行x和y的回归分析。
注：使用以下代码生成一个变量，其必须作为本问题中回归的
控制变量之一。数据分析需要包含对于回归结果的解释及
理论机制讨论。
set seed /*此处添加你的学号*/
gen kzbl = int(100*uniform())
************************************************************/
use "individual_long.dta", clear

/*被解释变量：是否参与非农就业*/
gen nonagri_work = (nonagri_days>0 & nonagri_days!=.)
label var nonagri_work "是否非农就业"

gen age2 = age^2

/*随机控制变量*/
set seed 23080940
gen kzbl = int(100*uniform())

/*描述统计*/
bys gender: sum nonagri_work age edu health
tab gender nonagri_work, row chi2

/*winsorize*/
foreach v in agri_days nonagri_days nonagri_wage {
    qui sum `v', detail
    replace `v' = r(p1) if `v'<r(p1) & !mi(`v')
    replace `v' = r(p99) if `v'>r(p99) & !mi(`v')
}

tab year, gen(yr_)

local ind_ctrl "age age2 edu health agri_train_i"
local fam_ctrl "e401 ln_income ln_vil yr_2"

/*OLS回归（线性概率模型）*/
reg nonagri_work gender `ind_ctrl' `fam_ctrl' kzbl, robust
estimates store m1

/*加入交乘项*/
gen g_entre = gender*e401
reg nonagri_work gender `ind_ctrl' `fam_ctrl' kzbl g_entre, robust
estimates store m2

esttab m1 m2 using "reg_q5.csv", star(* 0.10 ** 0.05 *** 0.01) ///
    b(3) se(3) stats(N r2_a) replace

/*分样本：创业户vs非创业户*/
reg nonagri_work gender `ind_ctrl' ln_income ln_vil yr_2 kzbl ///
    if e401==1, robust
estimates store sub1
reg nonagri_work gender `ind_ctrl' ln_income ln_vil yr_2 kzbl ///
    if e401==0, robust
estimates store sub2
esttab sub1 sub2 using "reg_q5_sub.csv", star(* 0.10 ** 0.05 *** 0.01) ///
    b(3) se(3) stats(N r2_a) replace

/*
回归结果与理论机制讨论：

本研究自拟题目为"性别差异对农村劳动力非农就业参与的影响"，
使用问题4生成的个人层面数据。

（一）回归结果：
1. 基准模型(m1)中gender系数显著为正，表明男性参与非农就业
   的概率显著高于女性，符合中国农村"男主外、女主内"的
   传统性别分工预期。
2. 加入交乘项后(m2)，若g_entre系数显著，说明创业户中
   性别差异与非创业户存在显著不同。家庭创业可能为女性提供
   更多本地灵活就业机会，缩小了性别差距。
3. kzbl为随机生成的控制变量，预期不显著，可作为模型设定
   正确性的参考检验。

（二）理论机制：
1. 人力资本差异：男性平均受教育年限更长，非农技能培训
   机会更多（edu和agri_train_i的系数反映此机制）。
2. 家庭分工约束：传统性别角色分工使女性承担更多农业劳动
   和家庭照料，限制了非农就业参与。
3. 劳动力市场需求侧：非农就业市场可能存在性别偏好，
   男性在体力劳动密集型岗位上更有优势。

（三）政策启示：
应加强农村女性职业教育与技能培训，完善农村托幼和养老
公共服务，释放女性劳动力的非农就业潜力。
*/


/*答题完毕*/
log close
