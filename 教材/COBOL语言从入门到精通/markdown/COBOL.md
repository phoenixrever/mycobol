![](images/Image00072.jpg)

<span id="text00000.html"></span>

<div id="text00000.html_chapter" class="chapter">

<img src="images/Image00000.jpg" style="width:100.0%" alt="image" />

</div>

<span id="text00001.html"></span>

<div id="text00001.html_chapter" class="chapter">

# 内容简介

本书以了解COBOL语言为基础，通过由浅入深的讲解，循序渐进地介绍了如何使用COBOL语言进行实际开发。同时在讲解的过程中，也穿插了部分IBM大型机的知识及其在实际应用中的操作。

本书共分14章，从内容上可分为COBOL的入门篇、高级处理篇与实战篇。入门篇介绍了掌握一门语言必须了解的基础知识，包括数据类型、流程控制和各种运算；高级处理篇是针对COBOL有难度的一些技术点，包括表、子程序、数据处理、VSAM面向对象等；实战篇是通过一个完整的实例带你走完一个用COBOL开发的流程。

本书通俗易懂，适合广大COBOL程序开发人员、大型机培训班学员和大专院校学生阅读，尤其适合具有一定编程基础的人员进行学习。

</div>

<span id="text00002.html"></span>

<div id="text00002.html_chapter" class="chapter">

**未经许可，不得以任何方式复制或抄袭本书之部分或全部内容。**

**版权所有，侵权必究。**  

**图书在版编目（CIP）数据**  

大数据时代的编程：COBOL语言从入门到精通／杨佩璐等编著. —北京：电子工业出版社，2015.2

ISBN 978-7-121-25234-1  

Ⅰ．①大…　Ⅱ．①杨…　Ⅲ．①COBOL语言－程序设计　Ⅳ．①TP312  

中国版本图书馆CIP数据核字（2014）第302739号  

责任编辑：张月萍

特约编辑：梁卫红

印　　刷：三河市双峰印刷装订有限公司

装　　订：三河市双峰印刷装订有限公司

出版发行：电子工业出版社

北京市海淀区万寿路173信箱　邮编：100036

开　　本：787×1092　1/16　　印张：21.25　　字数：598千字

版　　次：2015年2月第1版

印　　次：2015年2月第1次印刷

印　　数：3000册　　定价：59.00元  

凡所购买电子工业出版社图书有缺损问题，请向购买书店调换。若书店售缺，请与本社发行部联系，联系及邮购电话：（010）88254888。

质量投诉请发邮件至zlts@phei.com.cn，盗版侵权举报请发邮件至dbqq@phei.com.cn。

服务热线：（010）88258888。

</div>

<span id="text00003.html"></span>

<a id="text00003.html_chapter"></a>

<div class="chapter">

# 前言

随着IBM大型机市场份额的不断增加，而COBOL又是用于大型机进行商业开发的程序设计语言，且大型机的许多软件都是通过COBOL进行调用与交互的，因此，COBOL逐渐成了当今较为热门的一种语言。COBOL语言广泛应用于银行业、保险业、大型超市、航空业等大数据行业。COBOL在处理大数据交互方面有着良好的稳定性和安全性。因此从20世纪60年代到今天，COBOL语言一直经久不衰。近10多年来，由于软件外包的大力发展，国内COBOL开发的职位猛增。只是之前很多从业人员都是企业自行培养，但是近几年，人员一直供不应求，学习COBOL的热潮又卷土重来了。

近几年由于人才稀缺，诞生了很多培训机构，但是由于水平参差不齐，学员很难系统地学习到整个COBOL的编程知识。本书不仅从最新的角度对COBOL进行了全面讲解，同时也涵盖了各行业与COBOL紧密相关的内容。本书内容安排上循序渐进，讲解详尽，不仅可以作为COBOL初学者的入门书籍，也可以作为初入COBOL行业人员的参考资料。

#### 本书特色

1．内容全面，对COBOL各方面的知识都做了系统详尽的讲解。

2．结构清晰，全书整体结构上遵循从易到难的顺序，且各章节之间都有较强的连续性。

3．内容新颖，结合当前流行的外包行业要求，从最新的角度对COBOL进行了讲解。

4．实用性强，本书在各章节中都有大量程序示例，并在最后一章中讲解了一个实际系统的综合应用开发实例。

5．针对性强，本书主要立足于实际应用，同当前就业市场的要求联系紧密。

6．用语规范，对于计算机方面的专业术语应用到位，严格遵循计算机科学的学术要求。

7．实例丰富，对于每一个知识点都有相应的应用实例。

8．实例典型，突出COBOL语言的应用特点，同时涉及部分外包业和金融业方面的内容。

9．顺应市场，借助外包业的发展，当前COBOL需求旺盛，COBOL从业人员供不应求。

#### 本书内容及知识体系

**第1篇　COBOL的入门（第1～6章）**

本篇介绍了COBOL开发环境的配置、一般常用的语法以及程序的基本结构。

<span id="text00003.html_pg0"></span>

**第2篇　COBOL高级处理（第7～13章）**

本篇进一步讲解了数据排序、表（与其他语言数组类似）以及程序的调试，同时还介绍了子程序、输入／输出文件等应用。通过一些实例，详细讲解了在开发过程中如何调试、调用程序。

**第3篇　项目案例实战（第14章）**

本篇模拟一个小型账户管理系统，将之前学习的COBOL编程知识进行串联，并结合大型机的CICS、MAP进行小项目的设计及开发。

#### 适合阅读本书的读者

- COBOL初学者
- 大型机培训班学员
- 高校学生
- 大型机开发人员

本书由杨佩璐编写，同时参与编写的还有范凯旋、张家磊、周伟杰、张增强、郭丽、顼宇峰、赵桂芹、陈娜、刘志群、张宇、刘桂珍、李亚杰、张彦梅、刘媛媛、李亚伟等，在此一并表示感谢！

</div>

<span id="text00004.html"></span>

# 目　录

- <span id="text00004.html_ch4"></span> [前言](#text00003.html_chapter)
- <span id="text00004.html_ch5"></span> [第1章　认识COBOL的结构](#text00005.html_chapter)
  - <span id="text00004.html_ch5-1"></span> [1.1　COBOL学习环境配置](#text00005.html_hh2-1)
    - <span id="text00004.html_ch5-2"></span> [1.1.1　模拟大型机系统——Hercules](#text00005.html_hh3-2)
    - <span id="text00004.html_ch5-3"></span> [1.1.2　终端连接软件——PCOM](#text00005.html_hh3-3)
  - <span id="text00004.html_ch5-4"></span> [1.2　创建第一个COBOL程序](#text00005.html_hh2-4)
  - <span id="text00004.html_ch5-5"></span> [1.3　标志部——IDENTIFICATION DIVISION](#text00005.html_hh2-5)
  - <span id="text00004.html_ch5-6"></span> [1.4　环境部——ENVIRONMENT DIVISION](#text00005.html_hh2-6)
    - <span id="text00004.html_ch5-7"></span> [1.4.1 环境部的标识](#text00005.html_hh3-7)
    - <span id="text00004.html_ch5-8"></span> [1.4.2　输入／输出节](#text00005.html_hh3-8)
  - <span id="text00004.html_ch5-9"></span> [1.5　数据部——DATA DIVISION](#text00005.html_hh2-9)
    - <span id="text00004.html_ch5-10"></span> [1.5.1　文件节](#text00005.html_hh3-10)
    - <span id="text00004.html_ch5-11"></span> [1.5.2　工作存储节](#text00005.html_hh3-11)
  - <span id="text00004.html_ch5-12"></span> [1.6　过程部](#text00005.html_hh2-12)
  - <span id="text00004.html_ch5-13"></span> [1.7　小结](#text00005.html_hh2-13)
    - <span id="text00004.html_ch5-14"></span> [习题](#text00005.html_hh3-14)
- <span id="text00004.html_ch6"></span> [第2章　语言的基本类型](#text00006.html_chapter)
  - <span id="text00004.html_ch6-15"></span> [2.1　基本数据类别](#text00006.html_hh2-15)
    - <span id="text00004.html_ch6-16"></span> [2.1.1　变量](#text00006.html_hh3-16)
    - <span id="text00004.html_ch6-17"></span> [2.1.2　常量](#text00006.html_hh3-17)
    - <span id="text00004.html_ch6-18"></span> [2.1.3　直接数](#text00006.html_hh3-18)
    - <span id="text00004.html_ch6-19"></span> [2.1.4　结构体](#text00006.html_hh3-19)
  - <span id="text00004.html_ch6-20"></span> [2.2　字符类型](#text00006.html_hh2-20)
  - <span id="text00004.html_ch6-21"></span> [2.3　整型数类型](#text00006.html_hh2-21)
  - <span id="text00004.html_ch6-22"></span> [2.4　浮点数类型](#text00006.html_hh2-22)
  - <span id="text00004.html_ch6-23"></span> [2.5　Signed Numbers符号类型](#text00006.html_hh2-23)
    - <span id="text00004.html_ch6-24"></span> [2.5.1　Signed Numbers符号类型的作用](#text00006.html_hh3-24)
    - <span id="text00004.html_ch6-25"></span> [2.5.2　Signed Numbers符号类型的输出](#text00006.html_hh3-25)
  - <span id="text00004.html_ch6-26"></span> [2.6　Numeric Edited Fields格式输出类型](#text00006.html_hh2-26)
    - <span id="text00004.html_ch6-27"></span> [2.6.1　货币](#text00006.html_hh3-27)
    - <span id="text00004.html_ch6-28"></span> [2.6.2　算术符号](#text00006.html_hh3-28)
    - <span id="text00004.html_ch6-29"></span> [2.6.3　算术数](#text00006.html_hh3-29)
    - <span id="text00004.html_ch6-30"></span> [2.6.4　日期](#text00006.html_hh3-30)
    - <span id="text00004.html_ch6-31"></span> [2.6.5　其他](#text00006.html_hh3-31)
    - <span id="text00004.html_ch6-32"></span> [2.6.6　综合应用实例](#text00006.html_hh3-32)
  - <span id="text00004.html_ch6-33"></span> [2.7　小结](#text00006.html_hh2-33)
    - <span id="text00004.html_ch6-34"></span> [习题](#text00006.html_hh3-34)
- <span id="text00004.html_ch7"></span> [第3章　表达式语句](#text00007.html_chapter)
  - <span id="text00004.html_ch7-35"></span> [3.1　MOVE语句](#text00007.html_hh2-35)
    - <span id="text00004.html_ch7-36"></span> [3.1.1　传送单个数据项](#text00007.html_hh3-36)
    - <span id="text00004.html_ch7-37"></span> [3.1.2　传送不同类型和长度的单个数据项](#text00007.html_hh3-37)
    - <span id="text00004.html_ch7-38"></span> [3.1.3　传送一组数据](#text00007.html_hh3-38)
  - <span id="text00004.html_ch7-39"></span> [3.2　PERFORM语句](#text00007.html_hh2-39)
  - <span id="text00004.html_ch7-40"></span> [3.3　ACCEPT和DISPLAY语句](#text00007.html_hh2-40)
    - <span id="text00004.html_ch7-41"></span> [3.3.1　使用ACCEPT语句接受数据](#text00007.html_hh3-41)
    - <span id="text00004.html_ch7-42"></span> [3.3.2　使用DISPLAY语句输出数据](#text00007.html_hh3-42)
  - <span id="text00004.html_ch7-43"></span> [3.4　REDEFINES语句](#text00007.html_hh2-43)
  - <span id="text00004.html_ch7-44"></span> [3.5　文件相关语句](#text00007.html_hh2-44)
    - <span id="text00004.html_ch7-45"></span> [3.5.1　OPEN和CLOSE语句](#text00007.html_hh3-45)
    - <span id="text00004.html_ch7-46"></span> [3.5.2　READ语句](#text00007.html_hh3-46)
    - <span id="text00004.html_ch7-47"></span> [3.5.3　WRITE语句](#text00007.html_hh3-47)
  - <span id="text00004.html_ch7-48"></span> [3.6　小结](#text00007.html_hh2-48)
    - <span id="text00004.html_ch7-49"></span> [习题](#text00007.html_hh3-49)
- <span id="text00004.html_ch8"></span> [第4章　字符串及其操作](#text00008.html_chapter)
  - <span id="text00004.html_ch8-50"></span> [4.1　字符串的基本概念](#text00008.html_hh2-50)
  - <span id="text00004.html_ch8-51"></span> [4.2　使用STRING语句合并字符串](#text00008.html_hh2-51)
    - <span id="text00004.html_ch8-52"></span> [4.2.1　STRING语句的基本用法](#text00008.html_hh3-52)
    - <span id="text00004.html_ch8-53"></span> [4.2.2　STRING语句的综合应用](#text00008.html_hh3-53)
  - <span id="text00004.html_ch8-54"></span> [4.3　使用UNSTRING语句拆分字符串](#text00008.html_hh2-54)
    - <span id="text00004.html_ch8-55"></span> [4.3.1　UNSTRING语句的基本用法](#text00008.html_hh3-55)
    - <span id="text00004.html_ch8-56"></span> [4.3.2　UNSTRING语句的综合应用](#text00008.html_hh3-56)
  - <span id="text00004.html_ch8-57"></span> [4.4　利用INSPECT语句替换字符串](#text00008.html_hh2-57)
    - <span id="text00004.html_ch8-58"></span> [4.4.1　对全体字符进行替换](#text00008.html_hh3-58)
    - <span id="text00004.html_ch8-59"></span> [4.4.2　对前缀字符进行替换](#text00008.html_hh3-59)
    - <span id="text00004.html_ch8-60"></span> [4.4.3　对首字符进行替换](#text00008.html_hh3-60)
    - <span id="text00004.html_ch8-61"></span> [4.4.4　字符串替换的综合应用](#text00008.html_hh3-61)
  - <span id="text00004.html_ch8-62"></span> [4.5　字符串转换](#text00008.html_hh2-62)
    - <span id="text00004.html_ch8-63"></span> [4.5.1　字符串中字母大小写的转换](#text00008.html_hh3-63)
    - <span id="text00004.html_ch8-64"></span> [4.5.2　将字符串转换为具体数值](#text00008.html_hh3-64)
  - <span id="text00004.html_ch8-65"></span> [4.6　子字符串的概念及应用](#text00008.html_hh2-65)
  - <span id="text00004.html_ch8-66"></span> [4.7　通过MAX和MIN得到最大和最小字符串](#text00008.html_hh2-66)
  - <span id="text00004.html_ch8-67"></span> [4.8　求取字符串的长度](#text00008.html_hh2-67)
  - <span id="text00004.html_ch8-68"></span> [4.9　小结](#text00008.html_hh2-68)
    - <span id="text00004.html_ch8-69"></span> [习题](#text00008.html_hh3-69)
- <span id="text00004.html_ch9"></span> [第5章　数据的运算](#text00009.html_chapter)
  - <span id="text00004.html_ch9-70"></span> [5.1　算术运算](#text00009.html_hh2-70)
    - <span id="text00004.html_ch9-71"></span> [5.1.1　四舍五入运算ROUNDED](#text00009.html_hh3-71)
    - <span id="text00004.html_ch9-72"></span> [5.1.2　溢出错误ON SIZE ERROR](#text00009.html_hh3-72)
    - <span id="text00004.html_ch9-73"></span> [5.1.3　算术加运算ADD](#text00009.html_hh3-73)
    - <span id="text00004.html_ch9-74"></span> [5.1.4　算术减运算SUBTRACT](#text00009.html_hh3-74)
    - <span id="text00004.html_ch9-75"></span> [5.1.5　算术乘运算MULTIPLY](#text00009.html_hh3-75)
    - <span id="text00004.html_ch9-76"></span> [5.1.6　算术除运算DIVIDE](#text00009.html_hh3-76)
    - <span id="text00004.html_ch9-77"></span> [5.1.7　乘方运算COMPUTE](#text00009.html_hh3-77)
    - <span id="text00004.html_ch9-78"></span> [5.1.8　复合算术运算COMPUTE](#text00009.html_hh3-78)
    - <span id="text00004.html_ch9-79"></span> [5.1.9　统计算术运算COMPUTE](#text00009.html_hh3-79)
  - <span id="text00004.html_ch9-80"></span> [5.2　关系运算](#text00009.html_hh2-80)
  - <span id="text00004.html_ch9-81"></span> [5.3　逻辑运算](#text00009.html_hh2-81)
    - <span id="text00004.html_ch9-82"></span> [5.3.1　逻辑与运算](#text00009.html_hh3-82)
    - <span id="text00004.html_ch9-83"></span> [5.3.2　逻辑或运算](#text00009.html_hh3-83)
    - <span id="text00004.html_ch9-84"></span> [5.3.3　逻辑非运算](#text00009.html_hh3-84)
    - <span id="text00004.html_ch9-85"></span> [5.3.4　复合逻辑运算](#text00009.html_hh3-85)
    - <span id="text00004.html_ch9-86"></span> [5.3.5　逻辑常用的省略方式](#text00009.html_hh3-86)
  - <span id="text00004.html_ch9-87"></span> [5.4　小结](#text00009.html_hh2-87)
    - <span id="text00004.html_ch9-88"></span> [习题](#text00009.html_hh3-88)
- <span id="text00004.html_ch10"></span> [第6章　流程控制](#text00010.html_chapter)
  - <span id="text00004.html_ch10-89"></span> [6.1　顺序结构](#text00010.html_hh2-89)
  - <span id="text00004.html_ch10-90"></span> [6.2　选择结构](#text00010.html_hh2-90)
    - <span id="text00004.html_ch10-91"></span> [6.2.1　选择结构的基本流程](#text00010.html_hh3-91)
    - <span id="text00004.html_ch10-92"></span> [6.2.2　条件判断表达式](#text00010.html_hh3-92)
    - <span id="text00004.html_ch10-93"></span> [6.2.3　使用IF语句控制选择结构流程](#text00010.html_hh3-93)
    - <span id="text00004.html_ch10-94"></span> [6.2.4　使用嵌套IF语句控制选择结构流程](#text00010.html_hh3-94)
    - <span id="text00004.html_ch10-95"></span> [6.2.5　使用EVALUATE语句控制多分支选择结构流程](#text00010.html_hh3-95)
    - <span id="text00004.html_ch10-96"></span> [6.2.6　使用ZERO简化选择结构编码](#text00010.html_hh3-96)
    - <span id="text00004.html_ch10-97"></span> [6.2.7　使用88层条件名简化选择结构编码](#text00010.html_hh3-97)
    - <span id="text00004.html_ch10-98"></span> [6.2.8　选择结构的综合应用](#text00010.html_hh3-98)
  - <span id="text00004.html_ch10-99"></span> [6.3　循环结构](#text00010.html_hh2-99)
    - <span id="text00004.html_ch10-100"></span> [6.3.1　循环结构的基本流程](#text00010.html_hh3-100)
    - <span id="text00004.html_ch10-101"></span> [6.3.2　使用PERFORM UNTIL语句控制循环结构流程](#text00010.html_hh3-101)
    - <span id="text00004.html_ch10-102"></span> [6.3.3　使用线上PERFORM语句控制循环结构流程](#text00010.html_hh3-102)
    - <span id="text00004.html_ch10-103"></span> [6.3.4　循环结构的综合应用](#text00010.html_hh3-103)
  - <span id="text00004.html_ch10-104"></span> [6.4　小结](#text00010.html_hh2-104)
    - <span id="text00004.html_ch10-105"></span> [习题](#text00010.html_hh3-105)
- <span id="text00004.html_ch11"></span> [第7章　数据的排序与合并](#text00011.html_chapter)
  - <span id="text00004.html_ch11-106"></span> [7.1　排序与合并](#text00011.html_hh2-106)
    - <span id="text00004.html_ch11-107"></span> [7.1.1　什么是排序](#text00011.html_hh3-107)
    - <span id="text00004.html_ch11-108"></span> [7.1.2　什么是合并](#text00011.html_hh3-108)
  - <span id="text00004.html_ch11-109"></span> [7.2　数据的排序](#text00011.html_hh2-109)
    - <span id="text00004.html_ch11-110"></span> [7.2.1　定义排序中间文件](#text00011.html_hh3-110)
    - <span id="text00004.html_ch11-111"></span> [7.2.2　指定排序输入文件](#text00011.html_hh3-111)
    - <span id="text00004.html_ch11-112"></span> [7.2.3　指定排序输出文件](#text00011.html_hh3-112)
    - <span id="text00004.html_ch11-113"></span> [7.2.4　进行排序](#text00011.html_hh3-113)
    - <span id="text00004.html_ch11-114"></span> [7.2.5　编写排序中的输入处理过程](#text00011.html_hh3-114)
    - <span id="text00004.html_ch11-115"></span> [7.2.6　编写排序中的输出处理过程](#text00011.html_hh3-115)
    - <span id="text00004.html_ch11-116"></span> [7.2.7　包含输入／输出处理过程的SORT语句排序](#text00011.html_hh3-116)
  - <span id="text00004.html_ch11-117"></span> [7.3　数据的合并](#text00011.html_hh2-117)
    - <span id="text00004.html_ch11-118"></span> [7.3.1　指定合并输入／输出文件](#text00011.html_hh3-118)
    - <span id="text00004.html_ch11-119"></span> [7.3.2　编写合并中的输出处理过程](#text00011.html_hh3-119)
    - <span id="text00004.html_ch11-120"></span> [7.3.3　使用MERGE语句进行合并](#text00011.html_hh3-120)
  - <span id="text00004.html_ch11-121"></span> [7.4　小结](#text00011.html_hh2-121)
    - <span id="text00004.html_ch11-122"></span> [习题](#text00011.html_hh3-122)
- <span id="text00004.html_ch12"></span> [第8章　COBOL中的表](#text00012.html_chapter)
  - <span id="text00004.html_ch12-123"></span> [8.1　认识表](#text00012.html_hh2-123)
    - <span id="text00004.html_ch12-124"></span> [8.1.1　为什么要使用表](#text00012.html_hh3-124)
    - <span id="text00004.html_ch12-125"></span> [8.1.2　什么是表](#text00012.html_hh3-125)
    - <span id="text00004.html_ch12-126"></span> [8.1.3　表的基本用途](#text00012.html_hh3-126)
    - <span id="text00004.html_ch12-127"></span> [8.1.4　几类具有典型结构的表](#text00012.html_hh3-127)
  - <span id="text00004.html_ch12-128"></span> [8.2　下标表](#text00012.html_hh2-128)
    - <span id="text00004.html_ch12-129"></span> [8.2.1　如何定义下标表](#text00012.html_hh3-129)
    - <span id="text00004.html_ch12-130"></span> [8.2.2　下标的作用](#text00012.html_hh3-130)
    - <span id="text00004.html_ch12-131"></span> [8.2.3　下标的格式要求](#text00012.html_hh3-131)
  - <span id="text00004.html_ch12-132"></span> [8.3　定义表语句OCCURS](#text00012.html_hh2-132)
    - <span id="text00004.html_ch12-133"></span> [8.3.1　OCCURS语句的使用方法](#text00012.html_hh3-133)
    - <span id="text00004.html_ch12-134"></span> [8.3.2　使用OCCURS语句得到的表空间结构](#text00012.html_hh3-134)
  - <span id="text00004.html_ch12-135"></span> [8.4　浏览表语句PERFORM VARYING](#text00012.html_hh2-135)
    - <span id="text00004.html_ch12-136"></span> [8.4.1　PERFORM VARYING语句的使用方法](#text00012.html_hh3-136)
    - <span id="text00004.html_ch12-137"></span> [8.4.2　如何使用PERFORM VARYING语句处理表中数据](#text00012.html_hh3-137)
    - <span id="text00004.html_ch12-138"></span> [8.4.3　PERFORM VARYING语句的一些灵活应用](#text00012.html_hh3-138)
    - <span id="text00004.html_ch12-139"></span> [8.4.4　PERFORM VARYING语句和PERFORM语句的比较](#text00012.html_hh3-139)
  - <span id="text00004.html_ch12-140"></span> [8.5　表的初始化](#text00012.html_hh2-140)
    - <span id="text00004.html_ch12-141"></span> [8.5.1　使用硬性编码方式初始化表](#text00012.html_hh3-141)
    - <span id="text00004.html_ch12-142"></span> [8.5.2　使用输入文件载入方式初始化表](#text00012.html_hh3-142)
    - <span id="text00004.html_ch12-143"></span> [8.5.3　对表初始化的一些灵活技巧](#text00012.html_hh3-143)
  - <span id="text00004.html_ch12-144"></span> [8.6　直接查找方式](#text00012.html_hh2-144)
    - <span id="text00004.html_ch12-145"></span> [8.6.1　如何定义用于直接查找的表](#text00012.html_hh3-145)
    - <span id="text00004.html_ch12-146"></span> [8.6.2　如何进行直接查找](#text00012.html_hh3-146)
    - <span id="text00004.html_ch12-147"></span> [8.6.3　对查找数据的处理](#text00012.html_hh3-147)
    - <span id="text00004.html_ch12-148"></span> [8.6.4　直接查找方式的适用范围](#text00012.html_hh3-148)
  - <span id="text00004.html_ch12-149"></span> [8.7　顺序查找方式](#text00012.html_hh2-149)
    - <span id="text00004.html_ch12-150"></span> [8.7.1　如何进行顺序查找](#text00012.html_hh3-150)
    - <span id="text00004.html_ch12-151"></span> [8.7.2　使用顺序查找方式时的注意事项](#text00012.html_hh3-151)
  - <span id="text00004.html_ch12-152"></span> [8.8　二分查找方式](#text00012.html_hh2-152)
    - <span id="text00004.html_ch12-153"></span> [8.8.1　可用于二分查找的表的特征](#text00012.html_hh3-153)
    - <span id="text00004.html_ch12-154"></span> [8.8.2　如何进行二分查找](#text00012.html_hh3-154)
    - <span id="text00004.html_ch12-155"></span> [8.8.3　二分查找方式的优点](#text00012.html_hh3-155)
  - <span id="text00004.html_ch12-156"></span> [8.9　三种查找方式的比较和总结](#text00012.html_hh2-156)
    - <span id="text00004.html_ch12-157"></span> [8.9.1　对表的要求](#text00012.html_hh3-157)
    - <span id="text00004.html_ch12-158"></span> [8.9.2　具体查找过程](#text00012.html_hh3-158)
    - <span id="text00004.html_ch12-159"></span> [8.9.3　查找效率](#text00012.html_hh3-159)
    - <span id="text00004.html_ch12-160"></span> [8.9.4　查找方式小结](#text00012.html_hh3-160)
  - <span id="text00004.html_ch12-161"></span> [8.10　对表中数据进行统计计算](#text00012.html_hh2-161)
    - <span id="text00004.html_ch12-162"></span> [8.10.1　计算数据总和](#text00012.html_hh3-162)
    - <span id="text00004.html_ch12-163"></span> [8.10.2　计算平均数](#text00012.html_hh3-163)
    - <span id="text00004.html_ch12-164"></span> [8.10.3　计算中位数](#text00012.html_hh3-164)
    - <span id="text00004.html_ch12-165"></span> [8.10.4　统计计算小结](#text00012.html_hh3-165)
  - <span id="text00004.html_ch12-166"></span> [8.11　小结](#text00012.html_hh2-166)
    - <span id="text00004.html_ch12-167"></span> [习题](#text00012.html_hh3-167)
- <span id="text00004.html_ch13"></span> [第9章　COBOL中的高级表](#text00013.html_chapter)
  - <span id="text00004.html_ch13-168"></span> [9.1　索引表](#text00013.html_hh2-168)
    - <span id="text00004.html_ch13-169"></span> [9.1.1　为何要使用索引表](#text00013.html_hh3-169)
    - <span id="text00004.html_ch13-170"></span> [9.1.2　如何定义索引表](#text00013.html_hh3-170)
    - <span id="text00004.html_ch13-171"></span> [9.1.3　索引的特点](#text00013.html_hh3-171)
    - <span id="text00004.html_ch13-172"></span> [9.1.4　索引表的内部存储结构](#text00013.html_hh3-172)
    - <span id="text00004.html_ch13-173"></span> [9.1.5　索引表和下标表的比较](#text00013.html_hh3-173)
  - <span id="text00004.html_ch13-174"></span> [9.2　处理索引语句SET](#text00013.html_hh2-174)
    - <span id="text00004.html_ch13-175"></span> [9.2.1　使用SET语句对索引变量赋值](#text00013.html_hh3-175)
    - <span id="text00004.html_ch13-176"></span> [9.2.2　使用SET语句对索引变量进行算术运算](#text00013.html_hh3-176)
  - <span id="text00004.html_ch13-177"></span> [9.3　查找索引表语句SEARCH](#text00013.html_hh2-177)
    - <span id="text00004.html_ch13-178"></span> [9.3.1　SEARCH语句的格式](#text00013.html_hh3-178)
    - <span id="text00004.html_ch13-179"></span> [9.3.2　SEARCH语句的功能](#text00013.html_hh3-179)
  - <span id="text00004.html_ch13-180"></span> [9.4　查找索引表语句SEARCH ALL](#text00013.html_hh2-180)
    - <span id="text00004.html_ch13-181"></span> [9.4.1　SEARCH ALL语句的格式要求](#text00013.html_hh3-181)
    - <span id="text00004.html_ch13-182"></span> [9.4.2　SEARCH ALL语句的实际应用](#text00013.html_hh3-182)
  - <span id="text00004.html_ch13-183"></span> [9.5　定长表和变长表](#text00013.html_hh2-183)
    - <span id="text00004.html_ch13-184"></span> [9.5.1　定长表](#text00013.html_hh3-184)
    - <span id="text00004.html_ch13-185"></span> [9.5.2　如何定义变长表](#text00013.html_hh3-185)
    - <span id="text00004.html_ch13-186"></span> [9.5.3　变长表中数据的引用范围](#text00013.html_hh3-186)
    - <span id="text00004.html_ch13-187"></span> [9.5.4　变长表应用举例](#text00013.html_hh3-187)
  - <span id="text00004.html_ch13-188"></span> [9.6　嵌套表](#text00013.html_hh2-188)
    - <span id="text00004.html_ch13-189"></span> [9.6.1　如何定义嵌套表](#text00013.html_hh3-189)
    - <span id="text00004.html_ch13-190"></span> [9.6.2　嵌套下标表](#text00013.html_hh3-190)
    - <span id="text00004.html_ch13-191"></span> [9.6.3　嵌套索引表](#text00013.html_hh3-191)
  - <span id="text00004.html_ch13-192"></span> [9.7　小结](#text00013.html_hh2-192)
    - <span id="text00004.html_ch13-193"></span> [习题](#text00013.html_hh3-193)
- <span id="text00004.html_ch14"></span> [第10章　程序的调试与测试](#text00014.html_chapter)
  - <span id="text00004.html_ch14-194"></span> [10.1　调试与测试](#text00014.html_hh2-194)
    - <span id="text00004.html_ch14-195"></span> [10.1.1　什么是程序的调试](#text00014.html_hh3-195)
    - <span id="text00004.html_ch14-196"></span> [10.1.2　什么是程序的测试](#text00014.html_hh3-196)
  - <span id="text00004.html_ch14-197"></span> [10.2　调试所需处理的错误类型](#text00014.html_hh2-197)
    - <span id="text00004.html_ch14-198"></span> [10.2.1　语法错误](#text00014.html_hh3-198)
    - <span id="text00004.html_ch14-199"></span> [10.2.2　逻辑错误](#text00014.html_hh3-199)
  - <span id="text00004.html_ch14-200"></span> [10.3　增殖式调试方法](#text00014.html_hh2-200)
  - <span id="text00004.html_ch14-201"></span> [10.4　使用DISPLAY语句辅助调试](#text00014.html_hh2-201)
  - <span id="text00004.html_ch14-202"></span> [10.5　测试基本类型](#text00014.html_hh2-202)
    - <span id="text00004.html_ch14-203"></span> [10.5.1　黑盒测试](#text00014.html_hh3-203)
    - <span id="text00004.html_ch14-204"></span> [10.5.2　白盒测试](#text00014.html_hh3-204)
  - <span id="text00004.html_ch14-205"></span> [10.6　测试基本步骤](#text00014.html_hh2-205)
  - <span id="text00004.html_ch14-206"></span> [10.7　数据合法性检测](#text00014.html_hh2-206)
    - <span id="text00004.html_ch14-207"></span> [10.7.1　数字与字母检测](#text00014.html_hh3-207)
    - <span id="text00004.html_ch14-208"></span> [10.7.2　数据正负性检测](#text00014.html_hh3-208)
    - <span id="text00004.html_ch14-209"></span> [10.7.3　数据范围检测](#text00014.html_hh3-209)
    - <span id="text00004.html_ch14-210"></span> [10.7.4　数据顺序检测](#text00014.html_hh3-210)
    - <span id="text00004.html_ch14-211"></span> [10.7.5　数据存在检测](#text00014.html_hh3-211)
  - <span id="text00004.html_ch14-212"></span> [10.8　错误信息列表](#text00014.html_hh2-212)
  - <span id="text00004.html_ch14-213"></span> [10.9　小结](#text00014.html_hh2-213)
    - <span id="text00004.html_ch14-214"></span> [习题](#text00014.html_hh3-214)
- <span id="text00004.html_ch15"></span> [第11章　子程序的调用](#text00015.html_chapter)
  - <span id="text00004.html_ch15-215"></span> [11.1　子程序调用的作用](#text00015.html_hh2-215)
    - <span id="text00004.html_ch15-216"></span> [11.1.1　提高代码可重用性](#text00015.html_hh3-216)
    - <span id="text00004.html_ch15-217"></span> [11.1.2　提高部分功能段执行效率](#text00015.html_hh3-217)
    - <span id="text00004.html_ch15-218"></span> [11.1.3　防止数据意外丢失或被更改](#text00015.html_hh3-218)
  - <span id="text00004.html_ch15-219"></span> [11.2　子程序调用的特点](#text00015.html_hh2-219)
    - <span id="text00004.html_ch15-220"></span> [11.2.1　子程序的命名规则](#text00015.html_hh3-220)
    - <span id="text00004.html_ch15-221"></span> [11.2.2　子程序的调用顺序](#text00015.html_hh3-221)
    - <span id="text00004.html_ch15-222"></span> [11.2.3　子程序的终止方式](#text00015.html_hh3-222)
  - <span id="text00004.html_ch15-223"></span> [11.3　主调用程序](#text00015.html_hh2-223)
    - <span id="text00004.html_ch15-224"></span> [11.3.1　主调用程序中参数的定义](#text00015.html_hh3-224)
    - <span id="text00004.html_ch15-225"></span> [11.3.2　主调用程序中的调用过程](#text00015.html_hh3-225)
  - <span id="text00004.html_ch15-226"></span> [11.4　被调用程序](#text00015.html_hh2-226)
    - <span id="text00004.html_ch15-227"></span> [11.4.1　被调用程序中参数的定义](#text00015.html_hh3-227)
    - <span id="text00004.html_ch15-228"></span> [11.4.2　被调用程序中参数的引用](#text00015.html_hh3-228)
    - <span id="text00004.html_ch15-229"></span> [11.4.3　被调用程序中的入口地址](#text00015.html_hh3-229)
  - <span id="text00004.html_ch15-230"></span> [11.5　静态调用](#text00015.html_hh2-230)
    - <span id="text00004.html_ch15-231"></span> [11.5.1　静态调用的基本概念](#text00015.html_hh3-231)
    - <span id="text00004.html_ch15-232"></span> [11.5.2　静态调用程序示例](#text00015.html_hh3-232)
  - <span id="text00004.html_ch15-233"></span> [11.6　动态调用](#text00015.html_hh2-233)
    - <span id="text00004.html_ch15-234"></span> [11.6.1　动态调用的基本概念](#text00015.html_hh3-234)
    - <span id="text00004.html_ch15-235"></span> [11.6.2　动态调用程序示例](#text00015.html_hh3-235)
  - <span id="text00004.html_ch15-236"></span> [11.7　嵌套子程序](#text00015.html_hh2-236)
    - <span id="text00004.html_ch15-237"></span> [11.7.1　嵌套子程序的结构](#text00015.html_hh3-237)
    - <span id="text00004.html_ch15-238"></span> [11.7.2　嵌套子程序的调用权限](#text00015.html_hh3-238)
  - <span id="text00004.html_ch15-239"></span> [11.8　小结](#text00015.html_hh2-239)
    - <span id="text00004.html_ch15-240"></span> [习题](#text00015.html_hh3-240)
- <span id="text00004.html_ch16"></span> [第12章　面向对象开发](#text00016.html_chapter)
  - <span id="text00004.html_ch16-241"></span> [12.1　面向对象的基本概念](#text00016.html_hh2-241)
    - <span id="text00004.html_ch16-242"></span> [12.1.1　对象](#text00016.html_hh3-242)
    - <span id="text00004.html_ch16-243"></span> [12.1.2　类](#text00016.html_hh3-243)
    - <span id="text00004.html_ch16-244"></span> [12.1.3　继承的概念](#text00016.html_hh3-244)
    - <span id="text00004.html_ch16-245"></span> [12.1.4　消息](#text00016.html_hh3-245)
    - <span id="text00004.html_ch16-246"></span> [12.1.5　多态](#text00016.html_hh3-246)
    - <span id="text00004.html_ch16-247"></span> [12.1.6　接口](#text00016.html_hh3-247)
  - <span id="text00004.html_ch16-248"></span> [12.2　定义类](#text00016.html_hh2-248)
    - <span id="text00004.html_ch16-249"></span> [12.2.1　标志部中的定义](#text00016.html_hh3-249)
    - <span id="text00004.html_ch16-250"></span> [12.2.2　环境部中的定义](#text00016.html_hh3-250)
    - <span id="text00004.html_ch16-251"></span> [12.2.3　数据部中的定义](#text00016.html_hh3-251)
    - <span id="text00004.html_ch16-252"></span> [12.2.4　类的完整定义](#text00016.html_hh3-252)
  - <span id="text00004.html_ch16-253"></span> [12.3　定义方法](#text00016.html_hh2-253)
    - <span id="text00004.html_ch16-254"></span> [12.3.1　方法的定义](#text00016.html_hh3-254)
    - <span id="text00004.html_ch16-255"></span> [12.3.2　嵌套在类与对象中的方法](#text00016.html_hh3-255)
  - <span id="text00004.html_ch16-256"></span> [12.4　定义客户程序](#text00016.html_hh2-256)
    - <span id="text00004.html_ch16-257"></span> [12.4.1　客户程序的定义](#text00016.html_hh3-257)
    - <span id="text00004.html_ch16-258"></span> [12.4.2　通过客户程序调用方法](#text00016.html_hh3-258)
    - <span id="text00004.html_ch16-259"></span> [12.4.3　包含实例变量的方法调用](#text00016.html_hh3-259)
  - <span id="text00004.html_ch16-260"></span> [12.5　定义子类](#text00016.html_hh2-260)
    - <span id="text00004.html_ch16-261"></span> [12.5.1　子类的定义](#text00016.html_hh3-261)
    - <span id="text00004.html_ch16-262"></span> [12.5.2　子类的应用](#text00016.html_hh3-262)
  - <span id="text00004.html_ch16-263"></span> [12.6　定义工厂对象](#text00016.html_hh2-263)
    - <span id="text00004.html_ch16-264"></span> [12.6.1　工厂对象的定义](#text00016.html_hh3-264)
    - <span id="text00004.html_ch16-265"></span> [12.6.2　工厂对象的应用](#text00016.html_hh3-265)
  - <span id="text00004.html_ch16-266"></span> [12.7　异常处理](#text00016.html_hh2-266)
  - <span id="text00004.html_ch16-267"></span> [12.8　小结](#text00016.html_hh2-267)
    - <span id="text00004.html_ch16-268"></span> [习题](#text00016.html_hh3-268)
- <span id="text00004.html_ch17"></span> [第13章　VSAM文件](#text00017.html_chapter)
  - <span id="text00004.html_ch17-269"></span> [13.1　VSAM文件的概念](#text00017.html_hh2-269)
    - <span id="text00004.html_ch17-270"></span> [13.1.1　分类及作用](#text00017.html_hh3-270)
    - <span id="text00004.html_ch17-271"></span> [13.1.2　管理方式](#text00017.html_hh3-271)
    - <span id="text00004.html_ch17-272"></span> [13.1.3　组织结构](#text00017.html_hh3-272)
    - <span id="text00004.html_ch17-273"></span> [13.1.4　设计步骤](#text00017.html_hh3-273)
  - <span id="text00004.html_ch17-274"></span> [13.2　LDS](#text00017.html_hh2-274)
    - <span id="text00004.html_ch17-275"></span> [13.2.1　LDS的结构及特征](#text00017.html_hh3-275)
    - <span id="text00004.html_ch17-276"></span> [13.2.2　计算LDS的空间大小](#text00017.html_hh3-276)
  - <span id="text00004.html_ch17-277"></span> [13.3　ESDS](#text00017.html_hh2-277)
    - <span id="text00004.html_ch17-278"></span> [13.3.1　ESDS的结构及特征](#text00017.html_hh3-278)
    - <span id="text00004.html_ch17-279"></span> [13.3.2　ESDS的访问方式](#text00017.html_hh3-279)
    - <span id="text00004.html_ch17-280"></span> [13.3.3　Spanned Record技术](#text00017.html_hh3-280)
    - <span id="text00004.html_ch17-281"></span> [13.3.4　计算ESDS的空间大小](#text00017.html_hh3-281)
  - <span id="text00004.html_ch17-282"></span> [13.4　RRDS](#text00017.html_hh2-282)
    - <span id="text00004.html_ch17-283"></span> [13.4.1　RRDS的结构及特征](#text00017.html_hh3-283)
    - <span id="text00004.html_ch17-284"></span> [13.4.2　RRDS的访问方式](#text00017.html_hh3-284)
    - <span id="text00004.html_ch17-285"></span> [13.4.3　计算RRDS的空间大小](#text00017.html_hh3-285)
  - <span id="text00004.html_ch17-286"></span> [13.5　KSDS](#text00017.html_hh2-286)
    - <span id="text00004.html_ch17-287"></span> [13.5.1　KSDS的结构及特征](#text00017.html_hh3-287)
    - <span id="text00004.html_ch17-288"></span> [13.5.2　KSDS中的Key及索引](#text00017.html_hh3-288)
    - <span id="text00004.html_ch17-289"></span> [13.5.3　KSDS的访问方式](#text00017.html_hh3-289)
    - <span id="text00004.html_ch17-290"></span> [13.5.4　CI及CA分割技术](#text00017.html_hh3-290)
    - <span id="text00004.html_ch17-291"></span> [13.5.5　次索引技术](#text00017.html_hh3-291)
    - <span id="text00004.html_ch17-292"></span> [13.5.6　计算KSDS数据部分的空间大小](#text00017.html_hh3-292)
  - <span id="text00004.html_ch17-293"></span> [13.6　VRRDS](#text00017.html_hh2-293)
    - <span id="text00004.html_ch17-294"></span> [13.6.1　VRRDS的结构及特征](#text00017.html_hh3-294)
    - <span id="text00004.html_ch17-295"></span> [13.6.2　计算VRRDS数据部分的空间大小](#text00017.html_hh3-295)
  - <span id="text00004.html_ch17-296"></span> [13.7　VSAM文件及其空间计算总结](#text00017.html_hh2-296)
  - <span id="text00004.html_ch17-297"></span> [13.8　通过COBOL操作VSAM文件](#text00017.html_hh2-297)
    - <span id="text00004.html_ch17-298"></span> [13.8.1　在程序中指定VSAM文件](#text00017.html_hh3-298)
    - <span id="text00004.html_ch17-299"></span> [13.8.2　实现对VSAM文件的操作](#text00017.html_hh3-299)
  - <span id="text00004.html_ch17-300"></span> [13.9　小结](#text00017.html_hh2-300)
    - <span id="text00004.html_ch17-301"></span> [习题](#text00017.html_hh3-301)
- <span id="text00004.html_ch18"></span> [第14章　开发小型银行账户管理信息系统](#text00018.html_chapter)
  - <span id="text00004.html_ch18-302"></span> [14.1　主菜单模块](#text00018.html_hh2-302)
  - <span id="text00004.html_ch18-303"></span> [14.2　添加账户功能模块](#text00018.html_hh2-303)
  - <span id="text00004.html_ch18-304"></span> [14.3　删除账户功能模块](#text00018.html_hh2-304)
  - <span id="text00004.html_ch18-305"></span> [14.4　修改账户功能模块](#text00018.html_hh2-305)
  - <span id="text00004.html_ch18-306"></span> [14.5　查询账户功能模块](#text00018.html_hh2-306)
  - <span id="text00004.html_ch18-307"></span> [14.6　小结](#text00018.html_hh2-307)
    - <span id="text00004.html_ch18-308"></span> [习题](#text00018.html_hh3-308)

<span id="text00005.html"></span>

<a id="text00005.html_chapter"></a>

<div class="chapter">

# 第1章　认识COBOL的结构

COBOL是一门商业语言，发明于20世纪60年代。在学习一门语言之前，我们要学习它的编译环境，然后学习它的语法和结构。所以本章就将对COBOL的环境以及基本语法进行讲解。

<a id="text00005.html_hh2-1"></a>

## 1.1　COBOL学习环境配置

在实际工作环境中，通常使用一款叫作PCOM的软件连接到大型机上进行COBOL程序的开发和运行。本节通过一款模拟大型机系统（Demo系统）进行实践学习。

<a id="text00005.html_hh3-2"></a>

### 1.1.1　模拟大型机系统——Hercules

Hercules用于模拟真实的大型机系统，即所谓的Demo系统。下面重点讲解如何对该软件进行初始配置。

1．双击HercGui.exe可执行文件，打开Hercules软件，打开后的界面如图1.1所示。

<img src="images/Image00001.jpg" style="width:100.0%" alt="image" />

图1.1　Hercules软件开启界面

2．单击“Command”\|“Power On”命令，启动Demo系统。此时，该软件会弹出一个用于打开文件的对话框，选择对话框中的zos.txt文件。进行参数配置，如图1.2所示。确认配置后，会再次弹出一个对话框，在该对话框中选择“Yes”选项，便可开启Demo系统。

<img src="images/Image00002.jpg" style="width:80.0%" alt="image" />

图1.2　启动Demo系统时的相应配置

<span id="text00005.html_pg2"></span>

3．此时应该打开PCOM软件与该Demo系统建立连接。关于PCOM软件的配置，将在下一节中进行讲解。打开PCOM软件后，单击Hercules软件界面菜单栏中的“Command”\|“IPL”命令，进行系统初始化。单击“IPL”命令后，在弹出的对话框中按照如图1.3所示的参数进行配置。

<img src="images/Image00003.jpg" style="width:50.0%" alt="image" />

图1.3　Hercules中的IPL参数配置

4．配置完成后，等待Hercules进行IPL处理。IPL的处理过程大概会持续几分钟的时间。当整个IPL处理完成后，Hercules的界面将如图1.4所示。

<img src="images/Image00004.jpg" style="width:100.0%" alt="image" />

图1.4　IPL处理完成后的Hercules界面

此时，关于Hercules软件的操作便完成了。要关闭Hercules软件，需要在其界面下方的“Command”任务栏处输入“Exit”命令。

<a id="text00005.html_hh3-3"></a>

### 1.1.2　终端连接软件——PCOM

PCOM软件用于作为终端连接到Demo系统中。在PCOM软件中，有以下几个快捷键需要特<span id="text00005.html_pg3"></span> 别注意：

- 右Ctrl键对应回车键的功能。因此，在PCOM中输入的命令需要通过右Ctrl键进行确认。
- F7键用于对屏幕进行上翻操作，F8键用于对屏幕进行下翻操作。
- F3键用于退回到上一个菜单。

下面重点讲解如何配置该软件以及在该软件上的常用操作。

1．双击＊.ws（“\*”表示由用户自定义的文件名）可执行文件，打开PCOM软件。界面如图1.5所示。

<img src="images/Image00005.jpg" style="width:80.0%" alt="image" />

图1.5　PCOM主界面

2．初次使用PCOM时，需要进行通信参数的设置。单击菜单栏中的“Communication”\|“Configuration”命令，打开通信配置界面，如图1.6所示。

<img src="images/Image00006.jpg" style="width:50.0%" alt="image" />

图1.6　PCOM通信配置界面

3．在通信配置界面中单击“Link Parameters”按钮，打开连接参数配置界面。在该界面文本框中配置相应IP地址和端口信息，如图1.7所示。

<img src="images/Image00007.jpg" style="width:50.0%" alt="image" />

图1.7　PCOM连接参数的配置

4．在Hercules软件上进行IPL处理，如上一节所述。IPL处理完成后，在PCOM界面下方输入“r 00, monoplex”命令，启动控制台，如图1.8所示。

<span id="text00005.html_pg4"></span>

<img src="images/Image00008.jpg" style="width:80.0%" alt="image" />

图1.8　在PCOM界面上启动控制台

5．等待系统生成控制台，直至该界面上不再产生任何信息。生成控制台后，启动另一个PCOM会话。新会话初始界面将为Demo系统的操作主界面，如图1.9所示。

<img src="images/Image00009.jpg" style="width:80.0%" alt="image" />

图1.9　Demo系统主界面

此时，整个Demo系统便配置完成。进入图1.9所示的Demo系统主界面后，便可在该系统中编译、连接和运行COBOL程序。

<a id="text00005.html_hh2-4"></a>

## 1.2　创建第一个COBOL程序

下面是编写并运行Hello World程序的示例。编写及运行COBOL程序可由以下几个步骤组成：

1．在图1.9所示界面下方输入“L TSO”命令，登录到Demo系统的TSO环境。此时，需要输入登录账号，账号可为IBMUSER或者ADCD\*（＊表示从A到Z的26个英文字母）等等。下面不妨以ADCDZ的账号登录。选择该账号后，将会出现如图1.10所示的TSO用户登录界面。

<img src="images/Image00010.jpg" style="width:70.0%" alt="image" />

图1.10　TSO用户登录界面

2．在图1.10所示的TSO用户登录界面中，需要输入登录密码。其中ADCDZ的初始密码为“TEST”。初次登录时，系统会要求将其改为一个由用户设置的新密码，并进行确认。<span id="text00005.html_pg5"></span> 设置并确认新密码后，便可进入TSO环境了。该Demo系统下的TSO主界面如图1.11所示。

<img src="images/Image00011.jpg" style="width:70.0%" alt="image" />

图1.11　TSO主界面

3．在该界面中按下右Ctrl键，将会得到一个空白界面。在空白界面中输入“ISPF”命令，将进入ISPF面板。ISPF面板如图1.12所示。实际上，ISPF面板相当于一个菜单，绝大多数大型机上的软件产品都是通过ISPF面板进入的。

<img src="images/Image00012.jpg" style="width:70.0%" alt="image" />

图1.12　TSO环境下的ISPF面板

<span id="text00005.html_pg6"></span>

4．在图1.12所示的ISPF面板下的Option一栏中输入“3.2”选项，以创建相应数据集。在通过“3.2”进入的界面中输入所要创建的数据集名“ADCDZ.COBOL.SOURCE”。其中前缀名“ADCDZ”由系统根据账号自动生成。同时，在该界面的Option一栏中输入命令“A”（A表示Allocate，即分配的意思）。整个操作界面如图1.13所示。

<img src="images/Image00013.jpg" style="width:70.0%" alt="image" />

图1.13　创建ADCDZ.COBOL.SOURCE数据集

5．执行以上操作后，将会出现一个新的界面。在该界面上需要设置该数据集的相关参数，如图1.14所示。

<img src="images/Image00014.jpg" style="width:70.0%" alt="image" />

图1.14　设置ADCDZ.COBOL.SOURCE数据集的相关参数

6．依照以上方式，再分别创建两个数据集ADCDZ.COBOL.CNTL和ADCDZ.COBOL. LOAD。创建完以上3个数据集后，通过F3快捷键退回到ISPF主面板。在主面板Option栏里输入“3.4”选项，以查看并进入创建的数据集。进入“3.4”后的界面如图1.15所示。在该界面相应位置输入“ADCDZ”，以查看以其作为前缀的编目数据集。

<img src="images/Image00015.jpg" style="width:70.0%" alt="image" />

图1.15　选择所要查看的数据集

7．此时，将会得到如图1.16所示的数据集列表。其中前3个数据集为之前通过“3.2”所创建的，后2个数据集为系统自动生成的。

<span id="text00005.html_pg7"></span>

<img src="images/Image00016.jpg" style="width:70.0%" alt="image" />

图1.16　数据集列表

以上由用户所创建的3个数据集其用途分别如下：

- ADCDZ.COBOL.CNTL，用于存放编译连接以及调用该程序的两个JCL文件。
- ADCDZ.COBOL.LOAD，用于存放该程序编译连接后生成的可加载模块（Load Module）。
- ADCDZ.COBOL.SOURCE，用于存放COBOL程序源文件。

并且，这3个数据集均为分区数据集（PDS），类似于文件夹的概念。而这些数据集中所包含的成员，则类似于文件的概念。

8．在以上界面的ADCDZ.COBOL.SOURCE右边输入“(SAMPLE)”。同时，在其左边的Command列下输入命令“E”，来创建并编辑该分区数据集下的成员。其中成员名即“SAMPLE”，内容为COBOL中的Hello World程序源代码。在该成员内编写程序时，可通过在左边行号处输入命令“I”插入新的一行。编写完成后的源程序如图1.17所示。

<img src="images/Image00017.jpg" style="width:80.0%" alt="image" />

图1.17　COBOL中的Hello World程序源代码

9．退回到数据集列表，以类似方式在ADCDZ.COBOL.CNTL下创建成员COMPILE。在该成员内输入以下JCL代码，用于编译并连接Hello World源程序。编写完成JCL代码后，需要在界面下方的“Command”栏中输入“sub”命令，以向系统提交该JCL。编译并连接Hello World源程序的JCL代码如下：

```jcl
     //ADCDZ01  JOB (ACCOUNT-NUMBER,ACCOUNTING-INFORMATION,LESSTHEN-143CHR),
     // (PROGRAMMERS-NAME),CLASS=A,MSGCLASS=X,MSGLEVEL=(1,1),
     //            TIME=(12,10),
     //        COND=(12,LE),NOTIFY=&SYSUID
     //* ADDRSPC=VIRT/REAL
     //* BYTE=(100,(CANCEL/DUMP/WARNING))
     //* RESTART=STEPNAME
     //* GROUP=????
     //* PERFORM=????
     //* RD=????
     //* SECLABEL=????
     //IGYWCL PROC  SYSLBLK=3200,
     //             LIBPRFX='CEE',
     //             SRCLIB=ADCDZ.COBOL.SOURCE,     /*此处指定源程序所在数据集*/
     //             LOADLIB=ADCDZ.COBOL.LOAD,      /*此处指定可加载模块所在数据集*/
     //             MEMBER=SAMPLE,           /*此处存放源程序的成员名*/
     //             LOADMO=LOADMOD                      /*此处指定存放可加载模块的成员名*/
     //COBOL  EXEC PGM=IGYCRCTL,REGION=2048K
     //STEPLIB  DD  DSNAME=IGY330.SIGYCOMP,DISP=SHR
     //SYSPRINT DD  SYSOUT=*
     //SYSLIN   DD  DSNAME=&&LOADSET,UNIT=SYSDA,
     //             DISP=(MOD,PASS),SPACE=(TRK,(3,3)),
     //             DCB=(BLKSIZE=&SYSLBLK)
     //SYSIN    DD  DSN=&SRCLIB(&MEMBER),DISP=SHR
     //SYSUT1   DD  UNIT=SYSDA,SPACE=(CYL,(1,1))
     //SYSUT2   DD  UNIT=SYSDA,SPACE=(CYL,(1,1))
     //SYSUT3   DD  UNIT=SYSDA,SPACE=(CYL,(1,1))
     //SYSUT4   DD  UNIT=SYSDA,SPACE=(CYL,(1,1))
     //SYSUT5   DD  UNIT=SYSDA,SPACE=(CYL,(1,1))
     //SYSUT6   DD  UNIT=SYSDA,SPACE=(CYL,(1,1))
     //SYSUT7   DD  UNIT=SYSDA,SPACE=(CYL,(1,1))
     //*
     //LKED   EXEC PGM=HEWL,COND=(8,LT,COBOL),REGION=1024K
     //SYSLIB   DD  DSNAME=&LIBPRFX..SCEELKED,DISP=SHR
     //SYSPRINT DD  SYSOUT=*
     //SYSLIN   DD  DSNAME=&&LOADSET,DISP=(OLD,DELETE)
     //         DD  DDNAME=SYSIN
     //SYSLMOD  DD  DSNAME=&LOADLIB(&LOADMO),
     //             SPACE=(TRK,(10,10,1)),
     //             UNIT=SYSDA,DISP=(MOD,PASS)
     //SYSUT1   DD  UNIT=SYSDA,SPACE=(TRK,(10,10))
     //       PEND
     //*
     //        EXEC  IGYWCL
     //
```

<span id="text00005.html_pg8"></span>

当提交的JCL运行成功时，系统会返回一条包含“MAXCC=0”的提示信息。此时，在ADCDZ.COBOL.LOAD处将会产生一个名为“LOADMOD”的成员。该成员实际上就是Hello World程序编译连接后，所生成的可加载模块。

10．在ADCDZ.COBOL.CNTL中再创建一个成员，并将其命名为“RUN”。该成员用于存放调用可加载模块（即执行Hello World程序）的JCL代码。相应JCL代码如图1.18所示。编写完成后仍然需要通过“sub”命令将其提交。

<img src="images/Image00018.jpg" style="width:90.0%" alt="image" />

图1.18　执行Hello World程序的JCL

<span id="text00005.html_pg9"></span>

11．返回ISPF主面板，在Option栏里输入“m.5”选项，以进入SDSF查看程序运行结果。进入SDSF后，在其主界面下方的COMMAND INPUT栏中输入命令“ST”，以查看相应作业列表，如图1.19所示。

<img src="images/Image00019.jpg" style="width:90.0%" alt="image" />

图1.19　SDSF主界面

此时，将可查看到之前由JCL所提交的两个作业（Job ），如图1.20所示。

<img src="images/Image00020.jpg" style="width:90.0%" alt="image" />

图1.20　之前由JCL提交的作业信息列表

其中，第一个作业为编译连接Hello World程序的作业，第二个则为运行该程序的作业。

12．在图1.20所示的第二个作业左边的NP列下输入命令“？”，以查看该作业的详细信息。该作业的详细信息如图1.21所示。

<img src="images/Image00021.jpg" style="width:90.0%" alt="image" />

图1.21　运行Hello World程序的作业详细信息列表

以上列表最下一行的SYSOUT即包含Hello World程序运行后的输出结果。在该行的NP列下输入命令“S”，便可查看到如图1.22所示的程序运行结果了。

<img src="images/Image00022.jpg" style="width:90.0%" alt="image" />

图1.22　Hello World程序运行结果

全部操作完成之后，连续按F3键退回到ISPF主面板。在ISPF主面板中再次按F3键，将出现退出操作界面的提示。在该界面指定位置输入2后，再输入“Log off”命令，以退出PCOM中的TSO环境。

当然，在此之后编写并运行COBOL程序的步骤则不必这么麻烦。因为很多系统环境中的初始化参数不必再次进行设置，同时此处编写的JCL也可反复使用。

<a id="text00005.html_hh2-5"></a>

## 1.3　标志部——IDENTIFICATION DIVISION

标志部是COBOL程序中的第一个部。任何一个COBOL程序中都必须包含有标志部。标志部通过“IDENTIFICATION DIVISION”标识，主要用来描述与程序本身相关的信息。标志部中主<span id="text00005.html_pg10"></span> 要包含以下字段：

- PROGRAM-ID，程序名。
- AUTHOR，编程者。
- INSTALLATION，通常指设计该程序的公司或部门。
- DATE-WRITTEN，指明程序编写或修改的日期。
- DATE-COMPILED，指明程序编译的日期。
- SECURITY，通常用于列出具有访问该程序权限的用户。

其中，PROGRAM-ID用于指明程序名，是必须具备的字段。其他字段则都是可选的。通常情况下，COBOL程序在标志部中的格式如下：

```cobol
     IDENTIFICATION  DIVISION.
     PROGRAM-ID.  SAMPLE-PGM.
     AUTHOR.  XXX.
     …
```

以上代码指定了该程序的程序名为“SAMPLE-PGM”，开发该程序的程序员为“XXX”。需要注意的是，程序名通常应该选择一个比较有意义的名字，最好能反映出该程序的大体功能。

<a id="text00005.html_hh2-6"></a>

## 1.4　环境部——ENVIRONMENT DIVISION

环境部紧接在标志部之后，是程序中唯一与邮件设备有关的部分。环境部包含有两个节，其中一个为配置节，另一个为输入／输出节。

<a id="text00005.html_hh3-7"></a>

### 1.4.1 环境部的标识

环境部通过“ENVIRONMENT DIVISION”标识。同标志部不一样，如果该部没有任何内容，是可以省略不写的。环境部在程序中的格式如下：

```cobol
    IDENTIFICATION  DIVISION.
     PROGRAM-ID.  SAMPLE-PGM.
     AUTHOR.  XXX.
    *
     ENVIRONMENT  DIVISION.
     …
```

环境部中的配置节由“CONFIGURATION SECTION”标识。该节主要用于指定程序同外部环境之间的一些配置信息。该节也可以省略。该节所包含的字段简要介绍如下：

- SOURCE-COMPUTER，指示编译程序的计算机。
- OBJECT-COMPUTER，描述运行程序的计算机。
- SPECIAL-NAMES，指定货币符号，选择小数点，提供开关名和定义字母表。

<a id="text00005.html_hh3-8"></a>

### 1.4.2　输入／输出节

输入／输出节主要用于指定程序中所用到的文件同外部环境之间的对应关系。输入／输出节由“INPUT-OUTPUT SECTION”标识。在输入／输出节中，包含有两个字段，分别简要介绍如下：

<span id="text00005.html_pg11"></span>

- FILE-CONTROL，用于指定文件的对应关系，是该节中主要用到的字段。
- I-O-CONTROL，用于定义程序返回点、不同文件共享的内存区以及多文件卷中文件的位置。

下面重点讲解输入／输出节中的FILE-CONTROL字段。该字段在COBOL程序中基本的使用格式如下所示：

```cobol
    IDENTIFICATION  DIVISION.
     PROGRAM-ID.  SAMPLE-PGM.
     AUTHOR.  XXX.
    *
     ENVIRONMENT  DIVISION.
     INPUT-OUTPUT  SECTION.
     FILE-CONTROL.
         SELECT  CUSTOMER-FILE
               ASSIGN  TO  S-SYSIN.
         SELECT  PRINT-FILE
               ASSIGN  TO  S-SYSOUT.
     …
```

在以上代码中，通过SELECT语句指定了两条文件对应关系。其中第一条将CUSTOMER-FILE文件同S-SYSIN文件相对应。第二条将PRINT-FILE文件同S-SYSOUT文件相对应。以上4个文件所处位置分别如下：

- 在COBOL程序中的逻辑文件，CUSTOMER-FILE、PRINT-FILE。
- 在外部环境中的物理文件，S-SYSIN、S-SYSOUT。

**注意：** *对于S-SYSIN和S-SYSOUT文件，必须同相应JCL中指定的文件名一致。而对于CUSTOMER-FILE和PRINT-FILE文件，通常需要在接下来的数据部中对其进行相关定义。此处实际上主要是在程序里的逻辑名称和环境中的相应物理设备之间建立起了一定的联系。*

<a id="text00005.html_hh2-9"></a>

## 1.5　数据部——DATA DIVISION

数据部紧接在环境部之后，由“DATA DIVISION”标识。凡是在程序中涉及的数据（输入、输出及中间），都要在数据部进行说明。数据部中常用的有3个节，分别为文件节、工作存储节以及连接节。下面对数据部的几个节进行详细介绍。

<a id="text00005.html_hh3-10"></a>

### 1.5.1　文件节

文件节由“FILE-SECTION”标识，用来描述程序中用到的输入／输出文件。文件是记录的集合。在文件节中，主要通过FD语句实现对文件的定义。在FD语句下，则通过PIC语句来定义此文件中的记录的数据结构。任何在程序中所使用到的文件都需要在此处定义。以下代码反映了文件节在程序中的基本用法：

```cobol
    IDENTIFICATION  DIVISION.
     PROGRAM-ID.  SAMPLE-PGM.
     AUTHOR.  XXX.
    *
     ENVIRONMENT  DIVISION.
     INPUT-OUTPUT  SECTION.
     FILE-CONTROL.
         SELECT  CUSTOMER-FILE
               ASSIGN  TO  S-SYSIN.
         SELECT  PRINT-FILE
               ASSIGN  TO  S-SYSOUT.
    *
     DATA  DIVISION.
     FILE  SECTION.
     FD  CUSTOMER-FILE
          RECORDING MODE IS F.
     01  CUST-RECORD.
          05  ACCOUNT-NO     PIC   9(10).
          05  CLIENT-NAME     PIC   X(20).
          05  PRI-FINANCE.
              10  F-SALARY     PIC   9(5).
              10  F-STOCK      PIC   9(7).
              10  F-FUND       PIC   9(7).
              10  F-FOREX      PIC   9(7).
     FD  PRINT-FILE
          RECORDING MODE IS F
          LABEL RECORDS ARE OMITTED
          RECORD CONTAINS 132 CHARACTERS
          DATA RECORD IS PRINT-LINE.
     01   PRINT-LINE           PIC   X(132).
     …
```

<span id="text00005.html_pg12"></span>

以上代码在环境部中指定了两个文件S-SYSIN和S-SYSOUT，同时在数据部中也相应的有两条FD语句用于对其定义。关于在数据部文件节中的FD语句，有以下两点需要注意：

- FD语句主要用来描述与文件记录相关的物理信息，如记录实际的格式、长度等。
- FD语句通过句点表示结束。

此外，可以看到，以上代码中的FD语句实际上是通过各种从句描述文件记录信息的。关于这些从句分别介绍如下：

- RECORDING MODE IS F，该从句用于指明文件记录的格式，其中F表示定长记录，V表示变长记录。
- LABEL RECORDS ARE OMITTED，表明忽略文件记录的标号。当缺省时，OMITTED处为STANDARD。其中手工指定为OMITTED时，将对应于用作输出打印的文件。
- RECORD CONTAINS 132 CHARACTERS，表明文件记录长度是132个字符。标准情况下输出文件中的记录包含132个字符。同时，此处所指定的记录长度需要与后面由PIC语句指定的总字符个数一致。
- DATA RECORD IS PRINT-LINE，指明该文件所包含的记录名。

关于FD语句，其完整的语法格式如下：

```cobol
    FD  file-name
         BLOCK  CONTAINS  n  RECORDS
         RECORD  CONTAINS  n  CHARACTERS
         LABEL  RECORD  IS  OMITTED/STANDARD
           (or: LABEL  RECORDS  ARE  OMITTED/STANDARD)
         RECORDING  MODE  IS  F
         DATA  RECORD  IS  record-name.
```

<span id="text00005.html_pg13"></span>

BLOCK CONTAINS n RECORDS用于指明在一个数据块中包含有多少条数据记录。通常情况下，此处的数值n为0，表示在程序执行过程中动态地对数据记录组块。

对于所定义的数据，可以看到，实际上主要分为两大类型。其中一类为数据组，另一类则为单元数据项。数据组由多个单元数据项或数据分组组成。FD语句下所有的数据组和数据项组成了该文件的一条记录。

实际上，在文件节中各条FD语句下所定义的数据组和数据项是对相应文件记录逻辑上的一个划分。对于以上示例代码，CUSTOMER-FILE文件记录中各项数据的定义如下：

```cobol
     …
    DATA  DIVISION.
     FILE  SECTION.
     FD  CUSTOMER-FILE
          RECORDING MODE IS F.
     01  CUST-RECORD.
          05  ACCOUNT-NO     PIC   9(10).
          05  CLIENT-NAME     PIC   X(20).
          05  PRI-FINANCE.
              10  F-SALARY     PIC   9(5).
              10  F-STOCK      PIC   9(7).
              10  F-FUND       PIC   9(7).
              10  F-FOREX      PIC   9(7).
     …
```

首先关注数据定义中的层。在COBOL中，数据的结构是通过层来表示的。01层属于最高层，需要在程序中顶格写。文件记录以01层开始。各层层号必须由小到大书写，但不一定连续。在COBOL中，最多支持49层。除01层外，还存在几个比较特殊的层，分别介绍如下：

- 66层，为特殊描述符项目保留，在实际中用得较少。
- 77层，用于某个组的数据项，如程序中的临时变量。
- 88层，主要用于条件判断中，在后面相应章节有详细讲解。

接下来针对以上代码分析其中所定义的数据组和单元数据项。在该段代码中，所定义的数据组有以下两项：

- CUST-RECORD
- PRI-FINANCE（该数据组实际上为数据组CUST-RECORD下的一个分组。）

所定义的单元数据项及其所在的数据组则分别如下：

- ACCOUNT-NO，所在数据组为CUST-RECORD。
- CLIENT-NAME，所在数据组为CUST-RECORD。

<span id="text00005.html_pg14"></span>

- F-SALARY，所在数据组为PRI-FINANCE。
- F-STOCK，所在数据组为PRI-FINANCE。
- F-FUND，所在数据组为PRI-FINANCE。
- F-FOREX，所在数据组为PRI-FINANCE。

区分数据组和单元数据项最直接的方式是看该数据后是否有PIC语句。其中没有PIC语句的为数据组，有PIC语句的则为单元数据项。

PIC实际上是PICTURE的缩写。PIC语句用来定义数据的类型及长度。关于COBOL中所包含的各种数据类型将在后面章节中详细讲解。此处只需注意其中“X”和“9”的区别。“X”表示任意字符，“9”则表示只能为数字。二者后面括号中的数值则表示相应数据的长度。数据长度也可直接通过连续书写“X”或“9”表示。例如，以下分别为两对等效的表达方式：

```cobol
    01  TEST-DATA   PIC X(3).
    01  TEST-DATA   PIC XXX.
    …
    01  TEST-NUM   PIC 9(3).
    01  TEST-DATA  PIC 999.
```

<a id="text00005.html_hh3-11"></a>

### 1.5.2　工作存储节

工作存储节由“WORKING-STORAGE SECTION”所标识。工作存储节主要用于定义本程序中所需用到的中间变量和常量。

以下代码反映了工作存储节的通常用法：

```cobol
    IDENTIFICATION  DIVISION.
     PROGRAM-ID.  SAMPLE-PGM.
     AUTHOR.  XXX.
    *
     ENVIRONMENT  DIVISION.
     …
    *
     DATA  DIVISION.
     FILE  SECTION.
    …
    WORKING-STORAGE  SECTION.
    01  HEADING-LINE.
        05   FILLER     PIC  X(12)
                          VALUE   SPACES.
        05   FILLER     PIC  X(20)
                          VALUE   'CLIENT  NAME  LIST'.
        05   FILLER     PIC  X(100)
                          VALUE   SPACES.
    01  DETAIL-LINE.
        05   FILLER     PIC  X(10)
                          VALUE   SPACES.
        05   PRT-NAME  PIC  X(20).
        05   FILLER     PIC   X(102)
                          VALUE   SPACES.
    01  EOF-FLAG       PIC   X  VALUE  'N'.
    …
```

<span id="text00005.html_pg15"></span>

在以上代码中，各数据组及单元数据项分别介绍如下：

- HEADING-LINE，该数据组主要用于打印标题。
- DETAIL-LINE，该数据组可用于提取输入文件记录中的CLIENT-NAME信息，并复制到输出文件记录中。
- EOF-FLAG，该单元数据项用于定义文件是否处理结束，为一个标志常量。

需要注意的是，以上所说的主要是指这些数据的意义，而与数据的名称无关。实际上，此处的名称通常是可以任意指定的。例如，可用ERROR-CODE表示ERR-CODE，或用MSG01表示MSG等等。在实际的编程规范中，数据的名称必须与语义相关，便于阅读。

与其他用户自定义的数据名称不同，“FILLER”属于系统的一个关键字。使用FILLER描述的数据，主要是需要占用记录位置，但在程序中又不会用到。

例如，在以上代码中定义的HEADING-LINE，可将其复制到PRINT-LINE中以输出。由于在HEADING-LINE中使用FILLER定义了相应填充位置，因此输出后的结果如下：

```text
             CLIENT  NAME  LIST
```

如果没有使用FILLER定义填充位置，则HEADING-LINE中将仅包含实际数据的输出信息。此时，对于HEADING-LINE的定义如下：

```cobol
    01  HEADING-LINE.   PIC  X(20)
                          VALUE   'CLIENT  NAME  LIST'.
```

根据以上定义，HEADING-LINE输出后的结果将如下：

```text
    CLIENT  NAME  LIST
```

需要注意的是，在程序中是不能像引用其他数据一样对FILLER描述的数据进行引用的。例如，以下语句便是错误的：

```cobol
    MOVE  'ABC'  TO  FILLER.
    ADD  2  TO  3  GIVING  FILLER.
    STRING  FILLER  INPUT-DATA
         DELIMITED  BY  SIZE  INTO  RESULT-DATA.
    …
```

对于工作存储节中的数据，也是需要使用PIC语句定义其类型和长度的。此外，在使用PIC语句对数据定义的同时，也可使用VALUE从句对其赋初值。并且，对于FILLER描述的数据项，通常是必须要使用VALUE从语对其赋初值的。例如，以下代码便将字符“ABC”赋予给了TEST-CHAR；将数字123赋予给了TEST-NUM；将空格赋予给了FILLER所描述的数据项：

```cobol
    01  TEST-CHAR    PIC X(3)   VALUE  'ABC'.
    01  TEST-NUM     PIC 9(3)   VALUE  123.
    01  FILLER        PIC X(5)    VALUE  SPACES.
```

<span id="text00005.html_pg16"></span>

<a id="text00005.html_hh2-12"></a>

## 1.6　过程部

COBOL程序中的最后一个部为过程部。过程部由“PROCEDURE DIVISION”标识。COBOL程序的所有逻辑处理部分都是在过程部中编写的，此部分为程序最重要的部分，过程部中的程序代码是由COBOL语句所组成的。同时，可以将实现某一特定功能的多条语句定义为一个语句段。语句段在COBOL中类似于函数的概念，可以直接通过语句段名对其进行调用。语句段名需要在程序中顶格写。

此外，关于过程部中的语句，有一点需要特别注意，就是语句之后的句点“．”。句点“．”为结束符。通常情况下，语句之后有无句点并无太大影响，但对于以下两种情况需要特别注意：

- 语句段名之后必须有句点。
- 句点能够起到界定同一条件下处理范围的作用。这一点同后面要讲到的END-IF或者END-PERFORM等标识符功能类似，并可用句点将其替换。一般来说，除了分支语句，每个段落必须要有句点。

另外需要注意的是，COBOL中的语句是可以换行书写的。但换行书写时，语句中所包含的单个选项或者变量名在每行内需要书写完整，不能将其拆分成两行。

下面综合前面所讲解的COBOL中的各个部，给出一段完整的COBOL示例程序。该程序包含了各个部的内容，代码如下：

```cobol
    IDENTIFICATION  DIVISION.      /*以下为标志部内容*/
     PROGRAM-ID.  SAMPLE-PGM.
     AUTHOR.  XXX.
    *
     ENVIRONMENT  DIVISION.        /*以下为环境部内容*/
    INPUT-OUTPUT  SECTION.
     FILE-CONTROL.
         SELECT  CUSTOMER-FILE
               ASSIGN  TO  S-SYSIN.
         SELECT  PRINT-FILE
               ASSIGN  TO  S-SYSOUT.
    *
     DATA  DIVISION.           /*以下为数据部内容*/
     FILE  SECTION.
    FD  CUSTOMER-FILE
          RECORDING MODE IS F.
     01  CUST-RECORD.                 /*以下为文件记录定义*/
          05  ACCOUNT-NO     PIC   9(10).
          05  CLIENT-NAME     PIC   X(20).
          05  PRI-FINANCE.
              10  F-SALARY     PIC   9(5).
              10  F-STOCK      PIC   9(7).
              10  F-FUND       PIC   9(7).
              10  F-FOREX      PIC   9(7).
     FD  PRINT-FILE
          RECORDING MODE IS F
          LABEL RECORDS ARE OMITTED
          RECORD CONTAINS 132 CHARACTERS
          DATA RECORD IS PRINT-LINE.
     01   PRINT-LINE           PIC   X(132).
    WORKING-STORAGE  SECTION.
    01  HEADING-LINE.
        05   FILLER     PIC  X(10)
                          VALUE   SPACES.
        05   FILLER     PIC  X(20)
                          VALUE   'CLIENT  NAME  LIST'.
        05   FILLER     PIC  X(102)
                          VALUE   SPACES.
    01  DETAIL-LINE.
        05   FILLER     PIC  X(12)
                          VALUE   SPACES.
        05   PRT-NAME  PIC  X(20).
        05   FILLER     PIC   X(100)
                          VALUE   SPACES.
    01  EOF-FLAG       PIC   X  VALUE  'N'.
    *
     PROCEDURE  DIVISION.        /*以下为过程部内容*/
     000-PREPARE-CUSTOMER-REPORT.
           OPEN   INPUT     CUSTOMER-FILE
                  OUTPUT   PRINT-FILE.
     100-WRITE-HEADING-LINE.
           MOVE  HEADING-LINE  TO  PRINT-LINE.
           WRITE  PRINT-LINE.
     200-PROCESS-RECORDS.
           PERFORM  UNTIL  EOF-FLAG = 'Y'
             READ  CUSTOMER-FILE
                 AT  END  MOVE  'Y'  TO  EOF-FLAG
             END-READ
             MOVE  CLIENT-NAME  TO  PRT-NAME
             MOVE  DETAIL-LINE  TO  PRINT-LINE
             WRITE  PRINT-LINE
           END-PERFORM.
           CLOSE   CUSTOMER-FILE
                     PRINT-FILE.
            STOP  RUN.
```

<span id="text00005.html_pg17"></span>

以上程序执行后，将在输出文件中产生如下形式的报表信息：

```cobol
              CLIENT  NAME  LIST
                LING  CHEN
                YU  ZHOU
                LI  GUO  QIANG
                ZHOU  XIN
                CAI  JUN  PU
                …
```

<span id="text00005.html_pg18"></span>

<a id="text00005.html_hh2-13"></a>

## 1.7　小结

本章主要从整体介绍COBOL程序的一些基本知识。知道如何搭建COBOL开发环境，如何创建程序，如何编译程序。其次了解了COBOL程序的基本结构，每个结构之间的作用。

<a id="text00005.html_hh3-14"></a>

### 习题

1．如何创建一个COBOL程序以及如何编译？

2\. COBOL程序一般分为哪几个部，每个部有什么作用？

</div>

<span id="text00006.html"></span>

<a id="text00006.html_chapter"></a>

<div class="chapter">

# 第2章　语言的基本类型

本章主要讲解COBOL中的各种数据类型，其中有字符类型、整型数类型、浮点数类型等。此外，还包括COBOL所特有的Signed Numbers符号类型和Numeric Edited Fields格式输出类型。本章重点需要掌握Numeric Edited Fields格式输出类型。

<a id="text00006.html_hh2-15"></a>

## 2.1　基本数据类别

在学习数据类型之前，有必要对COBOL中的基本数据类别进行一个大致的了解。COBOL中的数据类别主要可分为以下几类：变量、常量、文字和结构。以下分别对这4个类别进行讲解。

<a id="text00006.html_hh3-16"></a>

### 2.1.1　变量

变量可以在程序中被赋予不同的数据。变量在数据部进行定义，通常包含两项内容，即变量名称和变量属性。变量的定义格式通常如下：

```cobol
    01   variable           PIC X ( n ).
            ↑                 ↑
        变量的名称          变量的属性
```

下面给出一个具体例子来进行说明。例如，某家公司要改变其公司的名称，这时便可以定义两个变量。其中一个变量保存公司名称，另一个变量保存该公司新名称的讨论结果。当新名称确定后，需要将讨论结果中的内容复制到公司名称变量中。代码如下：

```cobol
    IDENTIFICATION   DIVISION.
    PROGRAM-ID      COMP-NAME-PROG.
    AUTHER           XXX.
    *
    ENVIRONMENT   DIVISION.
    *
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01     COMPANY-NAME            PIC  X(20).          /*定义公司名称变量*/
    01     DISCUSSED-NAME         PIC  X(20).         /*定义讨论结果变量*/
    *
    PROCEDURE   DIVISION.
         …                                                /*此处省略讨论过程的代码*/
    DISPLAY-NEW-NAME.
           MOVE  DISCUSSED-NAME  TO  COMPANY-NAME.
           DISPLAY  COMPANY-NAME.
           STOP  RUN.
```

<span id="text00006.html_pg20"></span>

以上代码定义的两个变量都为字符型变量。根据前面学习的知识我们知道，字符型变量中既可有字母也可有数字。同样，还可以定义数字型变量。定义方式如下：

```cobol
    01   numeric-var    PIC 9(n).
```

<a id="text00006.html_hh3-17"></a>

### 2.1.2　常量

常量通常可分为普通常量和象征常量两种。不同于变量，常量的内容不可被更改。普通常量的内容是在定义的同时通过VALUE语句给出的。

#### 1．普通常量

例如，COBOL程序常用来打印报表，此时报表的名称就应该被定义为一个常量。设某一公司财务报表，在输出打印时首先应包含表头，即该报表的名称。此外，还应包含该报表由谁完成，即提交该报表的职员姓名。因此，这里需要定义两个常量，分别为报表名和职员姓名。定义方式为：

```cobol
     DATA DIVISION.
     …
     01   REPORT-HEAD                 PIC X (20)  VALUE  ' FINANCE REPORT '.
     …
     01   REPORTER-NAME              PIC X (20)  VALUE  ' ROBERT '.
```

以上这段代码完成了对报表名称和报表完成者姓名这两个常量的定义。通过VALUE语句在定义的同时对其赋值。其中报表名称常量被赋值为“FINANCE REPORT”，表示该报表为公司财务报表。报表完成者姓名常量被赋值为“ROBERT”，表示该报表是由ROBERT完成的。以上这两个常量通常只用于打印输出，在程序中不可被更改。

以上定义的是两个字符型常量，同样也可定义数字型常量。此种情况下常常涉及对一个固定数值的反复运算，如对于税率或者存款利息率的计算等。在数学运算中，常常将圆周率定义为一个常量。下面的例子说明了这一点。

假设圆的半径为3，圆周率为3.14。现要求用COBOL编写程序，计算该圆的周长和面积。这里不妨将圆周率设为一个常量RATE。完成以上功能的代码如下：

```cobol
    IDENTIFICATION   DIVISION.
    PROGRAM-ID      COMPUTE-CIRCLE.
    AUTHER           XXX.
    *
    ENVIRONMENT   DIVISION.
    *
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01     RADIUS                 PIC  9       VALUE  3.
    01     RATE                   PIC  9V99    VALUE  3.14.    /*此处定义圆周率常量*/
    01     LENGTH                 PIC  99V99.
     01     AREA                  PIC  99V99.
     01     EDITED-LENGTH         PIC  99.99.
     01     EDITED-AREA           PIC  99.99.
    *
    PROCEDURE   DIVISION.
    *
     COMPUTE-STATEMENT.
         COMPUTE  LENGTH = RADIUS * RATE *2.
           COMPUTE  AREA = RATE * RADIUS * RADIUS.
    *
     RESULT-STAEMENT.
           MOVE   LENGTH TO EDITED-LENGTH.
           MOVE   AREA  TO EDITED-AREA.
           DISPLAY   "LENGTH = ", EDITED-LENGTH.
           DISPLAY   "AREA = ", EDITED-AREA.
    STOP  RUN.
```

<span id="text00006.html_pg21"></span>

该代码执行后，应该得到以下结果：

```text
    LENGTH = 18.84
    AREA = 28.26
```

上例中将圆周率定义为了一个常量，该常量名称为RATE。这样做主要有以下两点好处：

- 在程序中不用每次都写出具体数值，而使用常量名称取代之。特别是对于数值较长的情况下，使用一个长度较短的常量名取代是很方便的。
- 当该固定数值根据实际情况需要更改时，只需要更改VALUE后面的内容即可。如若需将圆周率精确为3.1415926，则直接将下面第1条语句改为第2条语句就行了：

```cobol
    01     RATE                      PIC  9V99   VALUE  3.14.            /*第1条语句*/
    01     RATE                      PIC  9V99   VALUE  3.1415926.      /*第2条语句*/
```

此外，程序中还涉及变量EDITED-LENGTH和EDITED-AREA。这两个变量属于Numeric Edited Fields格式输出类型，将在本章后面小节中进行详细讲解。

#### 2．象征常量

COBOL中还存在一类特殊的常量，称为象征常量。象征常量是通过COBOL中的关键字引用的，不需要在数据部中进行定义。COBOL中象征常量名称及其对应的象征内容如表2.1所示。

**表2.1　象征常量及其对应关系**

|  |  |
|----|----|
| ** 象征常量 ** | ** 该象征常量的内容 ** |
| ZERO（ZEROS，ZEROES） | 数字0或者字符“0” |
| SPACE（SPACES） | 空格 |
| HIGH-VALUE（HIGH-VALUES） | 将对应的二进制码全部置为1 |
| LOW-VALUE（LOW-VALUES） | 将对应的二进制码全部置为0 |
| QUOTE (QUOTES) | 引号 |
| ALL | 相应字符连接而成的字符串 |

表2.1括号中的名称表示其复数用法。对于表2.1中常用的象征常量，以下分别举例进行说明。首先，不妨假设有一数据（即一个变量）的定义如下：

```cobol
      01   TEST-DATA       PIC X(10).
```

<span id="text00006.html_pg22"></span>

对应以上定义的数据，下面这条语句使用了象征常量SPACES。该语句的功能是将TEST-DATA全部置为空格。由于TEST-DATA长度为10个字符，因此该语句执行后，TEST-DATA将含有10个连续的空格。语句如下：

```cobol
      MOVE  SPACES TO TEST-DATA.
```

下面这条语句则使用了象征常量ALL。该语句执行后，TEST-DATA中的内容应该为“ABCABCABCA”。语句如下：

```cobol
      MOVE  ALL  'ABC'  TO TEST-DATA.
```

下面这条语句使用了象征常量LOW-VALUES。该语句将TEST-DATA中当前内容所对应的二进制码全部置为0。这条语句常用在处理TEST-DATA数据前，将里面的内容清空。语句如下：

```cobol
      MOVE  LOW-VALUES TO TEST-DATA.
```

<a id="text00006.html_hh3-18"></a>

### 2.1.3　直接数

直接数相当于一组字符串，并且该字符串的内容就是其本身。直接数在程序中直接给出，而不需要在数据部中进行定义。直接数可分为数字型直接数和字符型直接数两大类。其中数字型直接数在程序中直接给出具体数字。字符型直接数则是在程序中通过引号来表示。

#### 1．数字型直接数

数字型直接数只能包含数字、正负号和小数点，并且最多只能包含18个数字。当数字前面没有出现符号时，系统默认为正号。此外，小数点不能为数字型直接数的最后一个字符，否则将会和语句结束符相混淆。数字型直接数的值为其代数值。以下是几个合法的数字型直接数：

```cobol
    5
    1024
    0
    +33
    -70
    80.23
    -30.27
```

以下为非法的数字型直接数：

```text
    89A                         //数字型直接数不能包含字母“A”
    82.                         //小数点不能为最后一个字符
    123456789987654321000    //数字型直接数不能超过18个数字
    '123'                       //这里通过引号括起来，因此为字符型直接数，而不是数字型直接数
```

数字型直接数通常用于算术运算，有时也可作为编号信息，如账号等。下面几条语句说明了程序中哪些为数字型直接数，以及数字型直接数的用法：

```cobol
      MOVE 2  TO  NUM1.                       /*此处2为数字型直接数*/
      MOVE 3  TO  NUM2.                       /*此处3为数字型直接数*/
      ADD  5  TO  NUM1.                       /*此处5为数字型直接数*/
      COMPUTE NUM3 = ( NUM1 + NUM2 ) * 100 / 2.   /*此处100和2均为数字型直接数*/
      IF ACCOUNT-CODE  ( NUM3 ) = 013745            /*此处013745为数字型直接数*/
              THEN  DISPLAY ' ACCOUNT CODE FOUND! '
      END-IF.
```

<span id="text00006.html_pg23"></span>

#### 2．字符型直接数

字符型直接数是通过引号表示的。引号既可以为单引号，也可以为双引号。字符型直接数最多包含160个字符。字符型直接数既可包含数字，也可包含字母。此外，字符型直接数还可包含其他一些字符，如空格、标点符号等。几乎所有的字符都可包含在字符型直接数中。不过，当其需要在里面包含引号字符时，该引号必须重复出现两次。以下为几个合法的字符型直接数：

```text
    'ABC'
    'Hello World!'
    "DOUBLE QUOTE"
    'I  love  ""COBOL""  !'
```

字符型直接数通常用在条件判断中对某一变量的比较，以及输出信息等。下面几条语句说明了程序中哪些为字符型直接数，以及字符型直接数的用法：

```cobol
     IF ACCOUNT-NAME  (NUM3) = 'TOM'     /*此处“TOM”为字符型直接数*/
       DISPLAY  ' FOUNDED! '               /*此处“FOUNDED!”为字符型直接数*/
```

最后需要特别注意的是，以下两个数据是不等价的：

```text
    3.14          //此为数字型直接数，表示一个具体数值。
    '3.14'        //此为字符型直接数，表示一个字符串。
```

<a id="text00006.html_hh3-19"></a>

### 2.1.4　结构体

数据从组成关系上来说可以分成两种：

- 单元结构体。都是孤立的数据，彼此之间没有内在的联系。也就是基本项目。
- 组结构体。是组合的数据项，数据之间存在互相关联。也就是集团项目。

例如，下面这段代码对银行账户进行操作。不妨假设这里的账户号前4位为统一编号，后10位才为对应每位储户的特定编号。这里首先读入账户文件信息，然后再分别将账户姓名和账户的特定编号保存到程序所定义的变量中。代码如下：

```cobol
    IDENTIFICATION   DIVISION.
    PROGRAM-ID       ACCOUNT-PROG.
    AUTHER            XXXX.
    *
    ENVIRONMENT   DIVISION.
    INPUT-OUTPUT SECTION.
    FILE-CONTROL.
        SELECT    ACCOUNT-FILE
                ASSIGN  TO  ACC-SYSIN.
        SELECT    PRINT-FILE
                 ASSIGN  TO  ACC-SYSOUT.
    *
    DATA  DIVISION.
    FILE  SECTION.
    FD    ACCOUNT-FILE                            /*此处定义输入文件*/
           RECORDING  MODE  IS  F
           RECORD  CONTAINS  40  CHARACTERS.
    01     ACCOUNT-RECORD.
           05   ACCOUNT-NAME.                     /*此处定义账户姓名结构体*/
                10   FIRST-NAME     PIC X (10).
                10   FILLER          PIC X.
                10   LAST-NAME      PIC X(14).
            05  ACCOUNT-NUMBER.                  /*此处定义账户号结构体*/
                10   GENENAL-NUM   PIC 9(5).
                10   SPECIAL-NUM    PIC 9(10).
    FD    PRINT-FILE                                 /*此处定义输出文件*/
           RECORDING  MODE  IS  F
           LABEL    RECORDS  ARE  OMITTED
           RECORD   CONTAINS   132   CHARACTERS
           DATA     RECORD  IS  PRINT-LINE.
    01     PRINT-LINE     PIC  X(132).
    WORKING-STORAGE  SECTION.
    01     OUTPUT-LINE.                            /*此处定义输出的格式*/
            05  FILLER   PIC X(10)
                          VALUE SPACES.
            05  PRINT-NAME   PIC X(25).
            05  FILLER   PIC X(5)
                          VALUE SPACES.
            05  PRINT-NUM    PIC 9(10).
            05  FILLER   PIC X(82)
                          VALUE SPACES.
     01      EOF-FLAG    PIC X(1)
                           VALUE 'N'.                  /*定义文件结束标志，并置初值'N'*/
    *
     PROCEDURE DIVISION.
     000-PREPARE-REPORT.
            OPEN   INPUT   ACCOUNT-FILE
                    OUTPUT  PRINT-FILE.
            READ   ACCOUNT-FILE
                    AT  END  MOVE 'Y' TO EOF-FLAG
            END-READ.                       /*依次读取账户文件的每条记录，直到读完全部记录*/
            PERFORM 100-PROCESS-RECORDS
              UNTIL  EOF-FLAG = 'Y'.
           CLOSE   ACCOUNT-FILE
                    PRINT-FILE.
              STOP RUN.
    100-PROCESS-RECORDS.
           MOVE ACCOUNT-NAME  TO  PRINT-NAME. /*将组结构体 ACCOUNT-NAME 进行复制操作*/
           MOVE SPECIAL-NUM  TO  PRINT-NUM.   /*将单元结构体 SPECIAL-NUM 进行复制操作*/
           WRITE  PRINT-LINE
    FROM  OUTPUT-LINE.
```

该段代码重点在于对组结构体ACCOUNT-NAME和单元结构体SPECIAL-NUM进行操作。具体实现的流程如下：

1．顺次读取账户文件ACCOUNT-FILE的每条记录，直到读完全部记录。

2．每读取一条记录，将组结构体ACCOUNT-NAME复制到输出变量PRINT-NAME中。由<span id="text00006.html_pg25"></span> 于组结构体ACCOUNT-NAME的定义如下：

```cobol
           05   ACCOUNT-NAME.
                    10   FIRST-NAME     PIC X (10).
                    10   FILLER          PIC X.
                    10   LAST-NAME      PIC X(14).
```

而输出变量PRINT-NAME的定义如下：

```cobol
        05  PRINT-NAME   PIC X(25).
```

因此，这里实际上相当于将文件中保存的账户姓名FIRST-NAME和LAST-NAME进行了合并。合并后的完整姓名被存储到PRINT-NAME变量中。

3．每读取一条记录的同时，还将单元结构体SPECIAL-NUM中的内容复制到输出变量PRINT-NUM中。

4．将输出信息通过WRITE语句写入输出文件中进行输出。

通过该段代码，需要掌握的关于结构体的概念主要有以下两点：

- 组结构体包含了单元结构体，单元结构体包含在组结构体中。

例如，对于组结构体ACCOUNT-NAME而言，其包含了以下三个单元结构体：

```cobol
                10   FIRST-NAME     PIC X (10).
                10   FILLER          PIC X.
                10   LAST-NAME      PIC X(14).
```

而单元结构体SPECIAL-NUM的定义代码如下：

```cobol
    05  ACCOUNT-NUMBER.
                10   GENENAL-NUM   PIC 9(5).
                10   SPECIAL-NUM    PIC 9(10).
```

由以上代码，可知其包含在组结构体ACCOUNT-NUMBER中。该组结构体同时还包含另一个单元结构体GENENAL-NUM．

- 对组结构体进行操作时，实际上是对其包含的所有单元结构体进行统一操作，即对组结构体的操作是将其所包含的各单元结构体作为一个整体来操作的。

例如，对于以上代码中的语句：

```cobol
    MOVE ACCOUNT-NAME  TO  PRINT-NAME.
```

实际上是将ACCOUNT-NAME所包含的3个单元结构体FIRST-NAME、FILLER和LAST-NAME中数值都复制到变量PRINT-NAME中。

同样，若假设存在以下这个变量：

```cobol
     01    TEST-DATA      PIC X (40).
```

则下面这条语句将整个账户信息（包括账户姓名和账户号）一起复制到该TEST-DATA变量中。语句如下：

```cobol
      MOVE  ACCOUNT-RECORD  TO  TEST-DATA.
```

<span id="text00006.html_pg26"></span>

<a id="text00006.html_hh2-20"></a>

## 2.2　字符类型

字符类型是COBOL中最常用的数据类型。在定义字符类型的数据时，使用PIC X语句进行定义。X表示该数据位置为一任意字符。以下代码表明了字符类型数据的用法：

```cobol
    IDENTIFICATION   DIVISION.
    PROGRAM-ID      PICX-PROG.
    AUTHER           XXX.
    *
    ENVIRONMENT   DIVISION.
    *
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01     CHAR-1       PIC  X .
    01     CHAR-2       PIC  XXX.
    01     CHAR-3       PIC  X(8).
    *
    PROCEDURE   DIVISION.
           MOVE  '！'  TO  CHAR-1.
           MOVE  'P2P'  TO  CHAR-2.
           MOVE  'ABCDABCD'  TO  CHAR-3.
            STOP  RUN.
```

该段代码执行后，程序中所定义的3个字符类型的变量及其所保存的结果分别如下：

```text
    CHAR-1： ！
    CHAR-2： P2P
    CHAR-3： ABCDABCD
```

由此可见，字符类型数据几乎可以包含任何字符组成的数据。并且，当该数据由多个字符组成时，有两种方式可以对其进行定义。其中一种是使用连续出现的X进行定义，X出现的次数和字符的个数一致。另一种是在X后面加上一个括号，括号中填写的数值即该数据所含字符的个数。

实际上，由多个连续字符组成的数据也可称作字符串数据。字符串数据在COBOL中属于一种比较特殊的数据类型。关于字符串数据类型的特点以及基于字符串的操作将在“字符串及其操作”一章中进行详细讲解。

<a id="text00006.html_hh2-21"></a>

## 2.3　整型数类型

上节所讲到的字符类型数据是不能用于算术运算的。COBOL中能进行算术运算的数据通常有两类：一类为整型数，另一类为浮点数。

本节只讲解整型数数据类型。整型数是通过PIC 9语句进行定义的。这里的“9”同定义字符类型数据所用到的“X”是类似的。以下语句说明了整型数的定义和用法：

```cobol
    IDENTIFICATION   DIVISION.
    PROGRAM-ID      PIC9-PROG.
    AUTHER           XXX.
    *
    ENVIRONMENT   DIVISION.
    *
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01     INT-1       PIC  9 .
    01     INT-2       PIC  999.
    01     INT-3       PIC  9(3).
    *
    PROCEDURE   DIVISION.
        MOVE  5  TO  INT-1.
        MOVE  100  TO  INT-2.
        COMPUTE  INT-3 = INT-1 * INT-2.
        DISPLAY  'INT-1:' ,INT-1.
        DISPLAY  'INT-2:',INT-2.
        DISPLAY  'INT-3:',INT-3.
          STOP  RUN.
```

以上代码执行后，输出结果将如下：

```text
    INT-1：5
    INT-2：100
    INT-3：500
```

通过以上代码可以看出，当整型数由多个位数组成时，依然有两种定义方式。一种为定义连续出现的9，9出现的次数和该整型数位数相同。另一种为在9后面加上一个括号，括号里填写的数值大小为该整型数的位数个数。并且，整型数可以用于算术运算，这一点是最重要的。

<a id="text00006.html_hh2-22"></a>

## 2.4　浮点数类型

浮点数也就是通常所说的小数。浮点数也是可以用于算术运算的。在定义浮点数时，通过定义符号V表示小数点的位置。关于浮点数的定义和用法可通过以下代码说明：

```cobol
    IDENTIFICATION   DIVISION.
    PROGRAM-ID      PICV1-PROG.
    AUTHER           XXX.
    *
    ENVIRONMENT   DIVISION.
    *
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01     FLOAT-1       PIC  99V99 .
    01     FLOAT-2       PIC  9V9(7).
    01     FLOAT-3       PIC  9V99.
    *
    PROCEDURE   DIVISION.
           MOVE  10.05  TO  FLOAT-1.
           MOVE  3.1415926  TO  FLOAT-2.
           COMPUTE  FLOAT-3 = ( 5 + 6 ) / 4
             STOP  RUN.
```

<span id="text00006.html_pg28"></span>

该段代码执行后，程序中所定义的3个浮点数中的内容分别为：

```text
    FLOAT-1：10.05
    FLOAT-2：3.1415926
    FLOAT-3：2.75
```

此外还需特别注意的是，定义浮点数的小数点所使用的符号“V”并不占用实际存储空间。因此，对浮点数直接进行输出时，是看不到小数点的。下面这段代码说明了这一问题：

```cobol
    IDENTIFICATION   DIVISION.
    PROGRAM-ID      PICV2-PROG.
    AUTHER          XXX.
    *
    ENVIRONMENT   DIVISION.
    *
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01     FLOAT      PIC  99V99 .
    *
    PROCEDURE   DIVISION.
           MOVE  10.05  TO  FLOAT.
           DISPLAY FLOAT.
             STOP  RUN.
```

该段代码运行后，屏幕上将输出“1005”，而不是我们所期望的“10.05”。因为，定义小数点所使用的符号“V”只用来记录小数点的位置，而不能用来存放小数点符号。此处的“V”只是相当于一个虚拟的小数点。至于如何输出小数点，将在本章的2.6节中进行详细讲解。

<a id="text00006.html_hh2-23"></a>

## 2.5　Signed Numbers符号类型

Signed Numbers符号类型是针对正负数而言的。其中既可以包含正数，也可以包含负数。该数据类型的定义方式如下：

```cobol
     01  S-NUM    PIC  S99V99   VALUE  -12.72.
```

定义Signed Numbers符号类型时，就是在通常的PIC 9x语句中的9前面加上一个“S”，即“Signed”，表示该数据是有符号的。

<a id="text00006.html_hh3-24"></a>

### 2.5.1　Signed Numbers符号类型的作用

Signed Numbers符号类型主要用于保存有符号的正负数。若某一数字型变量没有被定义为Signed Numbers符号类型，则该变量只能保存正数。任何赋值给该变量的数，即使本身为负数，最终也将被转换为正数存入其中。

以下两段代码将Signed Numbers符号类型和普通数字型变量进行了对比。通过对比，显示了Signed Numbers符号类型的作用：

```cobol
    IDENTIFICATION   DIVISION.
    PROGRAM-ID      SNUM-PROG.
    AUTHER          XXX.
    *
    ENVIRONMENT   DIVISION.
    *
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01     S-NUM                    PIC  S99.         /*定义 Signed Numbers 符号类型*/
    *
    PROCEDURE   DIVISION.
           MOVE  -10  TO  S-NUM.
           ADD    10  TO  S-NUM.
           DISPLAY  'S-NUM: ' , S-NUM.
            STOP  RUN.
```

该段代码执行后，屏幕上将显示以下信息：

```text
    S-NUM: 0
```

如果不将S-COST定义为一个Signed Numbers符号类型，而是定义为一个普通的数字型变量，那么，将得到以下不同的结果。代码如下：

```cobol
    IDENTIFICATION   DIVISION.
    PROGRAM-ID      NUM-PROG.
    AUTHER          XXX.
    *
    ENVIRONMENT     DIVISION.
    *
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01     NUM                    PIC   99.         /*定义为普通数字型变量*/
    *
    PROCEDURE   DIVISION.
           MOVE  -10  TO  NUM.
           ADD    10   TO  NUM.
           DISPLAY  'NUM: ' , NUM.
            STOP  RUN.
```

该段代码执行后，屏幕上将显示以下信息：

```text
    NUM: 20
```

<a id="text00006.html_hh3-25"></a>

### 2.5.2　Signed Numbers符号类型的输出

此处需要说明的是，定义Signed Numbers符号类型时，PIC语句后的“S”是不占用存储空间的。“S”只用来表示此处可以有“＋”“–”号。这点和之前学过的表示小数点的“V”比较类似。二者都是不占用实际存储空间的。

因此，Signed Numbers符号类型虽然保存了正负号，但并不能对正负号进行输出。程序相当于只是将该符号记录了下来，并不显示，但是在实际的运算过程中是带符号的运算。下面这段代码表明了这个概念：

```cobol
    IDENTIFICATION   DIVISION.
    PROGRAM-ID      NUM-PROG.
    AUTHER          XXX.
    *
    ENVIRONMENT   DIVISION.
    *
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01     NUM                    PIC   S99.         /*定义 Signed Numbers 符号类型*/
    *
    PROCEDURE   DIVISION.
           MOVE  10  TO  NUM.
           DISPLAY  '+10 DISPLAYED BY: ',NUM.
           MOVE  -10  TO  NUM.
           DISPLAY  '-10 DISPLAYED BY: ' , NUM.
            STOP  RUN.
```

该段代码执行后，将输出以下信息：

```text
    +10  DISPLAYED BY 10
    -10  DISLAYED BY 10
```

那么，如何使程序能够输出正负号呢？关于这一点，将在接下来的一节进行详细的讲解。

<a id="text00006.html_hh2-26"></a>

## 2.6　Numeric Edited Fields格式输出类型

Numeric Edited Fields格式输出类型主要用于进行特定格式的输出。该类型是COBOL实际开发中最常用到的数据类型。因此本节内容十分重要。

<a id="text00006.html_hh3-27"></a>

### 2.6.1　货币

Numeric Edited Fields格式输出类型中的货币格式常用于生成报表、工资单、账单等。货币格式通常是以Signed Numbers符号类型为原型进行的输出格式转换。货币格式的数据需要在具体数字前加上货币符号“＄”。

#### 1．单一“＄”号的货币格式

生成货币格式的基本方式是首先定义一个带有“＄”符号的Numeric Edited Fields格式输出类型。其后，再将一个存有具体数值的数字型变量MOVE到该项目中。

下面这段代码说明了货币格式的常见用法：

```cobol
    IDENTIFICATION   DIVISION.
    PROGRAM-ID      EDIT-NUM.
    AUTHER          XXX.
    *
    ENVIRONMENT   DIVISION.
    *
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01     PRICE                    PIC   99.
     01     EDITED-PRICE            PIC  $99.         /* 此处定义货币格式*/
    *
    PROCEDURE   DIVISION.
           MOVE  48  TO  PRICE.
           MOVE  PRICE  TO  EDITED-PRICE.
           DISPLAY  'SOURCE  PRICE:' , PRICE.
           DISPLAY  'REAL  PRICE: ' ,  EDITED-PRICE.
            STOP  RUN.
```

该程序运行后，在屏幕上输出的结果如下所示：

```text
    SOURCE  PRICE: 48
    REAL  PRICE: $48
```

通过以上代码可以看出，货币格式实际上由两部分组成：一部分为前面的货币符号“＄”；另一部分为该货币的实际币值大小，是一个具体数字。

#### 2．多个“\$”号的货币格式

还可在前面定义多个连续的“＄”货币符号来表示货币格式。在此种情况下，当货币格式的总长度超过实际长度时，前面多余的“＄”将被空格取代。同时长度范围内的“＄”被实际数值取代。当长度不足时，保留第一个“＄”符号，同时实际数值被截取，以满足长度匹配。以下代码反映了这种用法：

```cobol
    …
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01     SOURCE-NUM            PIC    9999.
     01     EDITED-NUM1           PIC  $$$$99.
     01     EDITED-NUM2           PIC    $$99.
    *
    PROCEDURE   DIVISION.
           MOVE  1234  TO  SOURCE-NUM.
           MOVE  SOURCE-NUM  TO  EDITED-NUM1.
           MOVE  SOURCE-NUM  TO  EDITED-NUM2.
           DISPLAY  'SOURCE-NUM:', SOURCE-NUM.
           DISPLAY  'EDITED-NUM1:' , EDITED-NUM1.
           DISPLAY  'EDITED-NUM2: ' ,  EDITED-NUM2.
            STOP  RUN.
```

此处省略号省略了标志部和环境部的代码。为节省篇幅，以后也经常会省略一些重复性质的代码，只保留针对所讨论问题的部分关键代码。后面将不再对此另加说明。

该程序执行后，屏幕上应该显示如下：

```text
    SOURCE-NUM: 1234
    EDITED-NUM1:  $1234
    EDITED-NUM2: $234
```

在以上代码中，货币的币值数据保存在SOURCE-NUM变量中，被定义为PIC 9999，数据位数为4。并且，该数据通过MOVE语句被初始化为数值1234。当将该数值数据转变为货币型数据时，由于在前面还要加上“＄”，因此实际长度为5。

<span id="text00006.html_pg32"></span>

货币型数据EDITED-NUM1被定义为PIC \$\$\$\$99，数据位数为6。该货币型数据的总长度超过了实际长度5，因此前面多余的“＄”将被空格所取代。所以EDITED-NUM1中的数据应该为“\$1234”，而不是“\$\$1234”。

与之相应，货币型数据EDITED-NUM2被定义为PIC \$\$99，数据位数为4。该货币型数据的总长度小于实际长度5，因此实际数值要被截取。故EDITED-NUM1中的数据应该为“\$234”，而不是“\$1234”。实际上，也可以通过如下简便方式来判断前缀为多个连续“＄”号的货币型数据。

- 将实际数值从右至左依次填入Numeric Edited Fields对应的定义字符中。该定义字符为9或者＄。
- 在最终生成的数据中，至少保留并且仅保留一个“＄”号。多余的＄号用空格取代，＄号不足时截取数值数据。

<a id="text00006.html_hh3-28"></a>

### 2.6.2　算术符号

算术符号格式主要是针对前面学习的Signed Numbers符号类型而言的。算术符号格式的原始数据通常为Signed Numbers数据。并且，算术符号格式的具体输出格式也是根据其原始数据的正负号而确定的。算术符号格式可分为两种类型的定义方式，其中一种通过CR和DB进行定义，另一种通过正负号进行定义。下面分别进行讲解。

#### 1．通过CR和DB定义算术符号格式

通过CR和DB定义算术符号格式数据通常应用在银行软件开发项目上。CR表示Credit，即信贷的意思。DB表示Debit，即借贷的意思。由于此处涉及财务方面的内容，因此CR和DB通常配合货币符号“＄”一起使用。CR和DB定义在数据的末尾。并且，CR和DB都只在原始数值为负值的时候才显示输出。关于CR和DB的应用示例如下：

```cobol
     …
     DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01     CREDIT-DATA-POS             PIC    S9999.
    01     CREDIT-DATA-NEG             PIC    S9999.
    01     DEBIT-DATA-POS              PIC    S9999.
    01     DEBIT-DATA-NAG              PIC    S9999.
    01     EDITED-CREDIT               PIC    $9999CR.
    01     EDITED-DEBIT                PIC    $9999DB.
    *
    PROCEDURE   DIVISION.
    INITIAL-PROCESS.
           MOVE  1024  TO   CREDIT-DATA-POS.
           MOVE  -1024  TO   CREDIT-DATA-NAG.
           MOVE  3270  TO   DEBIT-DATA-POS.
           MOVE  -3270  TO   DEBIT-DATA-NEG.
     SHOW-POSITIVE.
           MOVE  CREDIT-DATA-POS  TO  EDITED-CREDIT.
           MOVE  DEBIT-DATA-POS    TO  EDITED-DEBIT.
           DISPLAY   'POS', CREDIT-DATA-POS, 'CONVERTED TO ', EDITED-CREDIT.
           DISPLAY   'POS', DEBIT-DATA-POS, 'CONVERTED TO ', EDITED-DEBIT.
     SHOW-NEGATIVE.
    MOVE  CREDIT-DATA-NEG  TO  EDITED-CREDIT.
           MOVE  DEBIT-DATA-NAG    TO  EDITED-DEBIT.
           DISPLAY   'NEG', CREDIT-DATA-NEG, 'CONVERTED TO ', EDITED-CREDIT.
           DISPLAY   'NEG', DEBIT-DATA-NEG, 'CONVERTED TO ', EDITED-DEBIT.
            STOP  RUN.
```

以上代码执行后，程序的输出结果如下：

```text
    POS 1024 CONVERTED TO $1024_ _
    POS 3270 CONVERTED TO $3270_ _
    NEG 1024 CONVERTED TO $1024CR
    NEG 3270 CONVERTED TO $3270DB
```

此处的下画线“\_”表示一个空格。通过以上代码可以归纳出使用CR和DB定义数据时输出格式的特点。

- 当原始数据为正数时，CR和DB被空格取代。
- 当原始数据为负数时，CR和DB方显示出来。

2．通过“＋”和“－”定义算术符号格式

通过Numeric Edited Fields输出格式数据类型来实现输出带有符号的正负数。具体做法是使用“＋”和“－”定义算术符号格式的Numeric Edited Fields输出格式数据。其中“＋”和“－”在定义中既可以出现在数据的前面，也可以出现在数据的末尾。关于通过“＋”和“－”定义算术符号格式的应用示例如下：

```cobol
    …
     DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01     DATA-POS                   PIC    S99.
    01     DATA-NEG                   PIC    S99.
    01     EDITED-PLUS-HEAD           PIC    +99.
    01     EDITED-PLUS-TAIL           PIC    99+.
    01     EDITED-MINUS-HEAD          PIC    -99.
    01     EDITED-MINUS-TAIL          PIC     99-.
    *
    PROCEDURE   DIVISION.
          MOVE  50  TO  DATA-POS.
          MOVE  -50  TO  DATA-NEG.
    SHOW-POS.
          MOVE  DATA-POS TO EDITED-PLUS-HEAD.
          MOVE  DATA-POS TO EDITED-PLUS-TAIL.
          MOVE DATA-POS TO EDITED-MINUS-HEAD.
          MOVE DATA-POS TO EDITED-MINUS-TAIL.
          DISPLAY   'POS', DATA-POS, 'CONVERTED TO ', EDITED-PLUS-HEAD,'UNDER PLUS HEAD'.
          DISPLAY   'POS', DATA-POS, 'CONVERTED TO ', EDITED-PLUS-TAIL,'UNDER PLUS TAIL'.
          DISPLAY   'POS', DATA-POS, 'CONVERTED TO ', EDITED-MINUS-HEAD,'UNDER MINUS HEAD'.
          DISPLAY   'POS', DATA-POS, 'CONVERTED TO ', EDITED-MINUS-TAIL,'UNDER MINUS TAIL'.
    SHOW-NEG.
          MOVE  DATA-NEG TO EDITED-PLUS-HEAD.
          MOVE  DATA-NEG TO EDITED-PLUS-TAIL.
          MOVE DATA-NEG TO EDITED-MINUS-HEAD.
          MOVE DATA-NEG TO EDITED-MINUS-TAIL.
          DISPLAY   'NEG', DATA-NEG, 'CONVERTED TO ', EDITED-PLUS-HEAD,'UNDER PLUS HEAD'.
          DISPLAY   'NEG', DATA-NEG, 'CONVERTED TO ', EDITED-PLUS-TAIL,'UNDER PLUS TAIL'.
          DISPLAY   'NEG', DATA-NEG, 'CONVERTED TO ', EDITED-MINUS-HEAD,'UNDER MINUS HEAD'.
          DISPLAY   'NEG', DATA-NEG, 'CONVERTED TO ', EDITED-MINUS-TAIL,'UNDER
    MINUS TAIL'.
            STOP  RUN.
```

该段代码执行后，输出结果如下：

```text
    POS 50  CONVERTED TO  +50  UNDER PLUS HEAD
    POS 50  CONVERTED TO  50+  UNDER PLUS TAIL
    POS 50  CONVERTED TO  _50  UNDER MINUS HEAD
    POS 50  CONVERTED TO  50_  UNDER MINUS TAIL
    NEG 50  CONVERTED TO  -50  UNDER PLUS HEAD
    NEG 50  CONVERTED TO  50-  UNDER PLUS TAIL
    NEG 50  CONVERTED TO  -50  UNDER MINUS HEAD
    NEG 50  CONVERTED TO  50-  UNDER MINUS TAIL
```

同样，以上结果信息中的下画线“\_”代表一个空格。由此可见，当使用“＋”定义时，不论原始数据为正数还是负数，都将显示其符号。而若使用“－”定义时，只在原始数据为负数时显示符号。故此，可将Signed Numbers型数据正负号的输出格式简单归纳为以下两条。

- 当原始数据为正数时，使用“＋”定义将输出正号，使用“－”定义输出空格。
- 当原始数据为负数时，使用“＋”定义将输出负号，使用“－”定义同样输出负号。

此外，“＋”和“－”同之前定义货币格式数据时使用的“＄”一样，也可重复连续出现。例如，对于以下定义的这组变量：

```cobol
     05   TEST-DATA       PIC S999  VALUE 390.
     05   EDITED-PLUS    PIC  +++9.
     05   EDITED-MINUS   PIC  ---9.
```

此时，将TEST-DATA的内容MOVE到其下面的两个变量EDITED-PLUS和EDITED-MINUS中，则该两变量的内容将分别如下所示。

- EDITED-PLUS : +390
- EDITED-MINUS : 390

<a id="text00006.html_hh3-29"></a>

### 2.6.3　算术数

这里所说的算术数包括两种类型的数：一种为小数；另一种为位数较多的数。格式输出中的算术数格式主要用于输出小数以及通过逗号分隔后的位数较多的数。

对于位数较多的数，通常使用逗号对其进行分隔以方便观察，每3位为一个分隔单位。若要输出分隔号，即“，”号，同样要使用格式输出中的算术数格式。关于以上两种类型算术数的综合应用如下：

```cobol
    …
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
     01     DECIMAL-NUM1            PIC    99V99.
     01     LONG-NUM1                PIC    99999.
     01     MIX-NUM1                PIC    99999V99.
     01     EDITED-DECIMAL1          PIC    99.99.
     01     EDITED-LONG1              PIC    99,999.
     01     EDITED-MIX1               PIC   99,999.99.
    *
    PROCEDURE   DIVISION.
           MOVE   12.34  TO  DECIMAL-NUM1.
           MOVE   12345  TO  LONG-NUM1.
           MOVE   12345.67  TO  MIX-NUM1.
           MOVE   DECIMAL-NUM1 TO EDITED-DECIMAL1.
           MOVE   LONG-NUM1 TO EDITED-LONG1.
           MOVE   MIX-NUM1  TO EDITED-MIX1.
           DISPLAY  DECIMAL-NUM1 , 'CONVERTED TO' , EDITED-DECIMAL1.
           DISPLAY  LONG-NUM1 , 'CONVERTED TO' , EDITED-LONG1.
           DISPLAY  MIX-NUM1 , 'CONVERTED TO' , EDITED-MIX1.
            STOP  RUN.
```

该段代码执行后，将输出以下信息：

```text
    1234 CONVERTED TO 12.34
    12345 CONVERTED TO 12,345
    1234567 CONVERTED TO 12,345.67
```

可以看出，无论是小数点“．”还是分隔号“，”，其具体位置都是直接在定义中给出的。此外还需注意的是，小数点总是被输出的，而分隔号只在超过三位数字时才输出。例如，下面的代码就显示了此类情况：

```cobol
    …
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01     DECIMAL-DATA2              PIC    99V99.
     01     LONG-NUM2                 PIC    99999.
     01     MIX-NUM2                  PIC    99999V99.
     01     EDITED-DECIMAL2           PIC     $$.99.
     01     EDITED-LONG2              PIC    $$$,$$$.
     01     EDITED-MIX2               PIC    $$$,$$.99.
    *
    PROCEDURE   DIVISION.
           MOVE   0  TO  DECIMAL-NUM2.
           MOVE   10000  TO  LONG-NUM2.
           MOVE   100.00  TO  MIX-NUM2.
           MOVE   DECIMAL-NUM2  TO  EDITED-DECIMAL2.
           MOVE   LONG-NUM2  TO  EDITED-LONG2.
           MOVE   MIX-NUM2    TO  EDITED-MIX2.
           DISPLAY  DECIMAL-NUM2 , 'CONVERTED TO' , EDITED-DECIMAL2.
           DISPLAY  LONG-NUM2 , 'CONVERTED TO' , EDITED-LONG2.
           DISPLAY  MIX-NUM , 'CONVERTED TO' , EDITED-MIX2.
             STOP  RUN.
```

<span id="text00006.html_pg36"></span>

该段代码执行后，将输出以下信息：

```text
    0  CONVERTED TO  $.00               //此处输出小数点
    0  CONVERTED TO  $10,000              //此处输出分隔号
    0  CONVERTED TO  $100.00              //此处输出小数点，但不输出分隔号
```

注意，该段代码综合使用了货币格式和算术数格式。关于各种Numeric Edited Fields格式输出类型的综合应用将在本节最后进行详细讲解。

<a id="text00006.html_hh3-30"></a>

### 2.6.4　日期

日期格式用于对年月日表示的数据进行格式输出。日期格式通常使用反斜杠“／”将年、月、日三个数据进行分隔。日期格式的使用方式如下：

```cobol
    …
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01     DATE                   PIC    9(8).
    01     EDITED-DATE            PIC    9999/99/99.
    *
    PROCEDURE   DIVISION.
           MOVE  20080101 TO DATE.
           MOVE  DATE TO EDITED-DATE.
           DISPLAY 'TODAY IS : 'EDITED-DATE.
            STOP  RUN.
```

该段代码执行后，将输出以下信息：

```text
    TODAY IS 2008/01/01
```

定义日期格式时使用的“／”号和前面所学的“＄”号、CR和DB、“+”和“－”都是不同的。“／”并不能被数值数据所填充，也不能根据原始数据的正负性选择输出还是不输出。“／”相当于一个插入符号，直接插入到原始数据中进行输出。

<a id="text00006.html_hh3-31"></a>

### 2.6.5　其他

最后，还有一些特殊的编辑格式。以下将根据其他格式类型定义中使用的不同符号分别进行讲解。

#### 1．通过“\*”和“Z”定义的其他格式

使用“＊”定义其他格式的输出格式时，“＊”通常是连续出现的。以下代码说明了使用“＊”进行定义时输出格式的转换方式：

```cobol
    …
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01     CODE1                   PIC    9999V99.
    01     EDITED-CODE1            PIC    ****.99.
    *
    PROCEDURE   DIVISION.
           MOVE  0.05 TO CODE1.
           MOVE  CODE1 TO EDITED-CODE1.
           DISPLAY  EDITED-CODE1.
           MOVE  5000    TO CODE1.
           MOVE  CODE1 TO EDITED-CODE1.
           DISPLAY  EDITED-CODE1.
             STOP  RUN.
```

以上代码执行后，输出结果如下：

```text
    ****.05
    5000.00
```

由此可见，“＊”在此起到的作用实际上是抑制数据前面无效的0，并将其转换为“＊”。当“＊”对应的位置为有效数字或者小数点等情况时，“＊”将被该字符填充。

使用“Z”进行定义同使用“＊”类似。二者所不同的只是“Z”是将数据前面无效的0用空格进行替换。关于“Z”对输出格式的具体转换方式可通过以下代码说明：

```cobol
    …
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01     CODE2                   PIC    9999V99.
    01     EDITED-CODE2            PIC    ZZZZ.99.
    *
    PROCEDURE   DIVISION.
           MOVE  0.05 TO CODE2.
           MOVE  CODE2 TO EDITED-CODE2.
           DISPLAY  EDITED-CODE2.
           MOVE  5000 TO CODE2.
           MOVE  CODE2 TO EDITED-CODE2.
           DISPLAY  EDITED-CODE2.
             STOP  RUN.
```

以上代码执行后，输出结果如下，其中下画线“\_”表示空格：

```text
    _ _ _ _.05
    5000.00
```

#### 2．通过“0”和“B”定义的其他格式

“0”和“B”的使用方式同定义日期格式中使用的反斜杠“／”是类似的。即直接在原始数据相应位置进行插入输出，而不涉及字符转换的问题。其中“0”表示插入字符0；“B”代表“Blank”，即插入空格。使用“0”和“B”定义其他格式时输出格式的转换方式如下：

```cobol
    …
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01     DATE                      PIC    9(8).
     01     EDITED-DATE1             PIC    9999099099.
     01     EDITED-DATE2             PIC    9999B99B99.
    *
    PROCEDURE   DIVISION.
           MOVE  20081111 TO DATE.
           MOVE  DATE TO EDITED-DATE1.
           MOVE  DATE TO EDITED-DATE2.
           DISPLAY  EDITED-CODE1.
           DISPLAY  EDITED-CODE1.
             STOP  RUN.
```

该段代码执行后，输出结果如下，其中下画线“\_”表示空格：

```text
    2008011011
    2008_11_11
```

<a id="text00006.html_hh3-32"></a>

### 2.6.6　综合应用实例

在对各种格式进行综合应用前，首先对已学过的各种格式做一个简单的回顾。前面学过的各种格式所依赖的特殊定义符号及其作用，如表2.2所示。

**表2.2　Numeric Edited Fields格式输出类型回顾**

<table style="width:100%">
<tbody>
<tr>
<td class="linet lineb liner" style="width: 20%">** 子类型名称 **</td>
<td class="linet lineb liner" style="width: 30%">** 所使用的特殊定义符号 **</td>
<td class="linet lineb" style="width: 50%">** 该定义符号的作用 **</td>
</tr>
<tr>
<td class="lineb liner">货币格式</td>
<td class="lineb liner">$</td>
<td class="lineb">在数据前方插入货币符号＄。当＄连续出现时，保留且仅保留一个＄符号</td>
</tr>
<tr>
<td rowspan="4" class="lineb liner">算术符号格式</td>
<td class="lineb liner">CR</td>
<td class="lineb">在数据末尾出现。当数据为正数时插入两个空格，为负数时插入CR</td>
</tr>
<tr>
<td class="lineb liner">DB</td>
<td class="lineb">在数据末尾出现。当数据为正数时插入两个空格，为负数时插入DB</td>
</tr>
<tr>
<td class="lineb liner">+</td>
<td class="lineb">可在数据的两头分别出现。当数据为正数时插入＋，为负数时插入－</td>
</tr>
<tr>
<td class="lineb liner">－</td>
<td class="lineb">可在数据的两头分别出现。当数据为正数时插入空格，为负数时插入－</td>
</tr>
<tr>
<td rowspan="2" class="lineb liner">算术数格式</td>
<td class="lineb liner">．</td>
<td class="lineb">插入小数点“．”</td>
</tr>
<tr>
<td class="lineb liner">，</td>
<td class="lineb">插入数据位数分割号“，”，并且仅当数据位数超过3时有效</td>
</tr>
<tr>
<td class="lineb liner">日期格式</td>
<td class="lineb liner">/</td>
<td class="lineb">插入年、月、日分割号“／”</td>
</tr>
<tr>
<td rowspan="4" class="lineb liner">其他格式</td>
<td class="lineb liner">*</td>
<td class="lineb">抑制数据前面的无效0，将其转换为“*”</td>
</tr>
<tr>
<td class="lineb liner">Z</td>
<td class="lineb">抑制数据前面的无效0，将其转换为空格</td>
</tr>
<tr>
<td class="lineb liner">0</td>
<td class="lineb">插入0</td>
</tr>
<tr>
<td class="lineb liner">B</td>
<td class="lineb">插入空格</td>
</tr>
</tbody>
</table>

下面是一段各种格式综合应用的实例：

```cobol
    IDENTIFICATION   DIVISION.
    PROGRAM-ID       EDITED-SUMMARY.
    AUTHER           XXX.
    *
    ENVIRONMENT   DIVISION.
    *
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01     SOURCE-INPUT-DATA.                   /*定义公司名称变量*/
            05   INPUT-1    PIC  9(5)V99    VALUE  123.45.
            05   INPUT-2    PIC  9(7)       VALUE  8002.
            05   INPUT-3    PIC  S9(4)V99   VALUE  -9801.23.
            05   INPUT-4    PIC  S9(4)V99   VALUE  45.67.
            05   INPUT-5    PIC  S9(4)V99   VALUE  890.12.
            05   INPUT-6    PIC  9(6)       VALUE  31508.
            05   INPUT-7    PIC  S9(3)V99   VALUE  -3.45.
            05   INPUT-8    PIC  S9(3)V99   VALUE  678.00.
            05   INPUT-9    PIC  9(6)V99     VALUE  901.23.
            05   INPUT-10   PIC  X(6)        VALUE  'ABCDEF'.
    02      EDITED-OUTPUT-DATA.
            05   OUTPUT-1  PIC  $$$,$$9.99.
            05   OUTPUT-2  PIC  $ZZ,ZZZ,99.
            05   OUTPUT-3  PIC  ++,++9.99.
            05   OUTPUT-4  PIC  ++,++9.99.
            05   OUTPUT-5  PIC  --,--9.99.
            05   OUTPUT-6  PIC  99/99/99.
            05   OUTPUT-7  PIC  $$$9.99CR.
            05   OUTPUT-8  PIC  $$$9.99DB.
            05   OUTPUT-9  PIC  $***,***.99.
            05   OUTPUT-10 PIC   XXBBXX/XX.
    *
    PROCEDURE   DIVISION.
           MOVE SOURCE-INPUT-DATA TO EDITED-OUTPUT-DATA.
           STOP  RUN.
```

该段代码执行后，程序中所定义的所有数据及其显示内容，如表2.3所示。

**表2.3　各项数据及其显示内容**

|  |  |  |  |
|----|----|----|----|
| **数据名** | **数据内容** | **数据名** | **数据内容** |
| INPUT-1 | 0012345 | OUTPUT-1 | \$123.45 |
| INPUT-2 | 0008004 | OUTPUT-2 | \$\_8,002.00 |
| INPUT-3 | 980123 | OUTPUT-3 | –9,801.23 |
| INPUT-4 | 004567 | OUTPUT-4 | +45.67 |
| INPUT-5 | 089012 | OUTPUT-5 | 890.12 |
| INPUT-6 | 031508 | OUTPUT-6 | 03/15/08 |
| INPUT-7 | 00345 | OUTPUT-7 | \$3.45CR |
| INPUT-8 | 67800 | OUTPUT-8 | \$678.00\_\_ |
| INPUT-9 | 00090123 | OUTPUT-9 | \$\*\*\*\*901.23 |
| INPUT-10 | ABCDEF | OUTPUT-10 | AB\_\_CD/EF |

以上代码实现了对Numeric Edited Fields格式输出类型的综合应用。通过该段代码，读者应该能够掌握COBOL程序中常用数据输出格式的定义及转换方式。

最后需要补充的一点是，Numeric Edited Fields格式输出类型只能用于定义输出特定的格式。该类型数据不能用于算术运算。例如，下面这段代码就是错误的：

```cobol
    …
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01     TEST-DATA                      PIC    999V99.
    01     EDITED-TEST-DATA1             PIC     $$$$.99.
    01     EDITED-TEST-DATA2             PIC     ++++.99.
    *
    PROCEDURE   DIVISION.
           MOVE  123.45  TO  TEST-DATA.
           MOVE  TEST-DATA TO EDITED-TEST-DATA1.
           MOVE  TEST-DATA TO EDITED-TEST-DATA2.
           ADD EDITED-TEST-DATA1 TO EDITED-TEST-DATA2.   ←此处错误，不能将这两个数据
    用于算术运算
           COMPUTE  EDITED-TEST-DATA1 = ( 100 + 200 ) /2.    ←此处错误，不能将该数据
    用于算术运算
             STOP  RUN.
```

<a id="text00006.html_hh2-33"></a>

## 2.7　小结

本章主要讲解了COBOL程序中涉及的各种基本数据类型，重点在于Numeric Edited Fields类型。在讲解基本数据类型之前，首先对COBOL中的基本数据类别进行了相应的介绍。了解了为什么要学习基本数据类型。COBOL中的基本数据类别大致上可分为变量、常量、直接数和结构体。数据类型分别为：字符类型、整型数类型、浮点数类型、Signed Numbers符号类型及Numeric Edited Fields格式输出类型。其中，字符类型包含了由任意字符组成的数据，通过符号X进行定义。字符类型数据通常用于比较和输出，不能用于算术运算。

整型数类型通过符号9进行定义，表示具体的数值。浮点数类型在整型数类型的基础上通过符号V定义虚拟的小数点。Signed Numbers符号类型在整型数和浮点数的基础上通过符号S定义虚拟的正负号。以上3种类型都是可以用于算术运算的。

Numeric Edited Fields格式输出类型主要用于定义各种不同形式的输出格式。用于该类型的定义符号较多，在该节中的最后一节里对其进行了归纳和总结。

通过学习本章内容，大家可以对COBOL程序中的不同数据类型有个比较清晰的了解，从而在后面的课程中能够正确地定义各种数据。

<a id="text00006.html_hh3-34"></a>

### 习题

1．数据型变量与字符型变量有什么区别？

2．为什么我们要定义999V99类型的变量？

</div>

<span id="text00007.html"></span>

<a id="text00007.html_chapter"></a>

<div class="chapter">

# 第3章　表达式语句

我们学习过很多其他的编程语言，大家都知道程序是由很多具有功能的语句组成的，COBOL语言也不例外。本章将介绍一些常用的表达式语句，这些基本的语句会出现在我们所有的程序当中。

<a id="text00007.html_hh2-35"></a>

## 3.1　MOVE语句

整个COBOL程序中最常用的语句就是MOVE语句。通过MOVE语句，可以实现变量赋值、参数传递等多项类似的功能。同时，MOVE语句既可对单个数据项进行传送，也可对一组数据进行传送。本章将分别予以讲解。

<a id="text00007.html_hh3-36"></a>

### 3.1.1　传送单个数据项

传送单个数据项是MOVE语句最基本的操作。基本语法结构为MOVE数据项TO数据项，例如，假设某程序中所定义的各项数据如下：

```cobol
    01  IN-STATUS       PIC X(5).
    01  IN-GRP.
        05  IN-DATA1     PIC X(4).
        05  IN-DATA2     PIC 9(3).
    01  OUT-STATUS     PIC X(5).
    01  OUT-GRP.
        05  OUT-DATA1  PIC X(4).
        05  OUT-DATA2  PIC 9(3).
```

将以上数据作为示例数据，下面为通过MOVE语句对其中部分数据进行赋值的代码：

```cobol
    MOVE  'READY'  TO  IN-STATUS.
    MOVE  'TEST'  TO  IN-DATA1.
    MOVE  0  TO  IN-DATA2.
    MOVE  SPACES  TO  OUT-STATUS
                           OUT-DATA1.
    MOVE  ZERO  TO  OUT-DATA2.
```

以下代码则通过MOVE语句实现了各变量之间的数据传送操作：

```cobol
    MOVE  IN-STATUS  TO  OUT-STATUS.
    MOVE  IN-DATA1  TO  OUT-DATA1.
    MOVE  IN-DATA2  TO  OUT-DATA2.
```

<span id="text00007.html_pg42"></span>

此外需要注意的是，当进行传送操作的两个数据项名称相同时，需要指定各数据项所在的数据组名。数据组名即各数据项所在的01级数据名。例如，假设在某程序中定义有以下数据：

```cobol
    01  SRC-GRP.
         05  TEST-DATA1   PIC XX.
         05  TEST-DATA2   PIC 9.
    01  DES-GRP.
         05  TEST-DATA1  PIC XX.
         05  TEST-DATA2  PIC 9.
```

此处需要将SRC-GRP所包含的两个数据项中的内容分别传送到DES-GRP下的两个数据项中。注意，这两组数据项的名称分别对应相同的数据项名，因此完成此项操作需要通过如下代码进行：

```cobol
    MOVE  TEST-DATA1  IN  SRC-GRP
           TO  TEST-DATA1  IN  DES-GRP.
    MOVE  TEST-DATA2  IN  SRC-GRP
           TO  TEST-DATA2  IN  DES-GRP.
```

<a id="text00007.html_hh3-37"></a>

### 3.1.2　传送不同类型和长度的单个数据项

当传送单个数据项时，源数据项和目标数据项的类型和长度也可不同。其中关于数据项的类型，在通常情况下，有以下两条规律：

- 任何类型的数据都可传送到字符型数据变量中。
- 数值型数据可传送到任何类型的数据变量中。

关于MOVE语句的用法，以下代码反映了通过MOVE语句传送不同类型数据项的情况：

```cobol
    IDENTIFICATION  DIVISION.
    PROGRAM-ID.  DIFFER-TYPE.
    AUTHER.  XXX.
    *
    ENVIRONMENT  DIVISION.
    *
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01  CHAR-DATA    PIC  X(5).
    01  INT-DATA      PIC  9(5).
    01  EDIT-DATA     PIC  $$$999.
    *
    PROCEDURE   DIVISION.
           ……
           MOVE  INT-DATA   TO  CHAR-DATA..
           MOVE  EDIT-DATA  TO  CHAR-DATA.
           MOVE  INT-DATA   TO  EDIT-DATA.
             STOP  RUN.
```

关于数据项的长度，对于不同的数据类型而言情况是不同的。当所传送的对象为字符型数据时，将按照从左至右的顺序依次对每个字符进行传送。此时，当源数据项和目标数据项的长度不一致时，将分以下两种情况进行处理。此处我们要清楚数值型与字符型的区别：

<span id="text00007.html_pg43"></span>

- 如果目标数据项的长度大于源数据项内容的长度，则在目标数据项的右边以空格填充。
- 如果目标数据项的长度小于源数据项内容的长度，则对右边超出的部分进行截断。

以下代码反映了通过MOVE语句传送不同长度字符型数据项的情况：

```cobol
    IDENTIFICATION  DIVISION.
    PROGRAM-ID.  DIFFER-LEN1.
    AUTHER.  XXX.
    *
    ENVIRONMENT  DIVISION.
    *
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01  SOURCE-CHAR     PIC  X(5).
    01  SHORT-CHAR       PIC  X(3).
    01  LONG-CHAR        PIC  X(7).
    *
    PROCEDURE   DIVISION.
           …
           MOVE  'ABCDE'   TO  SOURCE-CHAR.
           MOVE  SOURCE-CHAR  TO  SHORT-CHAR.
           MOVE  SOURCE-CHAR  TO  LONG-DATA.
             STOP  RUN.
```

则以上代码执行后，其中的各项数据内容将如下所示：

```text
    SOURCE-CHAR: 'ABCDE'
    SHORT-CHAR: 'ABC'
    LONG-CHAR: 'ABCDE_ _'            /*此处下画线代表空格*/
```

当所传送的对象为数值型数据时，将根据其实际所代表的数值进行传送。此时，当源数据项和目标数据项的长度不一致时，将分以下几种情况进行处理：

- 如果目标数据项的长度大于源数据项内容的长度，则在目标数据项的高位以0填充。
- 如果目标数据项的长度小于源数据项内容的长度，则对高位超出的部分进行截断。
- 如果数值含有小数部分，则需要将其作为浮点数进行相应处理。

以下代码反映了通过MOVE语句传送不同长度数值型数据项的情况：

```cobol
    IDENTIFICATION  DIVISION.
    PROGRAM-ID.  DIFFER-LEN2.
    AUTHER.  XXX.
    *
    ENVIRONMENT  DIVISION.
    *
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01  SOURCE-NUM      PIC   9(5).
    01  SHORT-NUM       PIC   9(3).
    01  LONG-NUM        PIC   9(7).
    01  FLOAT-NUM       PIC   9(3)V99.
```

<span id="text00007.html_pg44"></span>  

```cobol


    01  FLOAT-NUM01     PIC   9(5)V9(3).
    01  FLOAT-NUM02     PIC   99V9.
    *
    PROCEDURE   DIVISION.
           …
    MOVE  12345   TO  SOURCE-NUM.
           MOVE  SOURCE-NUM  TO  SHORT-NUM.
           MOVE  SOURCE-NUM  TO  LONG-NUM.
           MOVE  SOURCE-NUM  TO  FLOAT-NUM.
           MOVE  123.45   TO  FLOAT-NUM01.
           MOVE  123.45   TO  FLOAT-NUM02.
             STOP  RUN.
```

则以上代码执行后，其中的各项数据内容将如下所示：

```text
    SOURCE-NUM: 12345
    SHORT-NUM: 345
    LONG-NUM: 0012345
    FLOAT-NUM: 345^00    /*此处“^”符号表示虚拟小数点位置，实际在内存中不占位置*/
    FLOAT-NUM01: 00123^450
    FLOAT-NUM02: 23.4
```

<a id="text00007.html_hh3-38"></a>

### 3.1.3　传送一组数据

通过MOVE语句也可对一组数据进行传送。当对一组数据进行传送时，MOVE语句中的两个变量分别为数据组的名称，即01层数据项的名称。这两个01层数据项下所有同名的组内数据项将实现传送。对于一组数据的传送，主要有以下几点需要注意：

- 所传送的组内数据项必须同名，不同名的数据项将不被传送。
- 如果数据项在分组中，则分组名称也必须相同。
- 数据项在组内的顺序可以任意。
- 以FILLER命名的数据项将不被传送。

例如，以下为在COBOL数据部中定义的两组数据。为针对所讨论的问题，此处只给出数据层级和名称，而暂不考虑通过PIC语句定义的数据类型和长度。这两组数据分别如下：

```cobol
    01  IN-RECORD.        /*以下为定义的第一组数据*/
      05  COURSE-INFO.
          10  COR-NO.
          10  COR-NAME.
          10  COR-FEE.
      05  COURSE-LIST.
          10  C-COBOL.
          10  C-JCL.
          10  C-DB2.
          10  C-CICS.
    …
    01  DETAIL-LINE.       /*以下为定义的第二组数据*/
      05   COURSE-LIST.
           10  C-COBOL.
```

<span id="text00007.html_pg45"></span>  

```cobol


           10  C-JCL.
           10  C-IMS.
      05   C-CICS.
      05   COR-INFO.
           10  COR-NO.
           10  COR-NAME.
           10  COR-FEE.
```

对于以上定义的两组数据，可以使用如下MOVE语句进行传送：

```cobol
    MOVE  IN-RECORD  TO  DETAIL-LINE.
```

**注意：** *根据前面讲解的组数据传送的基本原则，并非组内所有的数据都会被传送。在IN-RECORD组中，有以下几个数据项将不被传送。*

- *COURSE-INFO下的3个数据项都不会被传送。因为IN-RECORD组中的COURSE-INFO与DETAIL-LINE组中的COR-INFO名字并不相同。当上层分组名称不同时，即使分组内数据项名称相同，该数据项也不被传送。*
- *C-DB2将不被传送。因为DETAIL-LINE组中的相应位置为C-IMS，同C-DB2名称并不相同，因此不能进行传送。C-CICS将不被传送，因为C-CICS在IN-RECORD组中属于分组COURSE-LIST下的数据项。而在DETAIL-LINE组中，该数据项为一个独立的数据项，不属于任何分组。同名传送要注意哪些地方，请大家考虑。*

<a id="text00007.html_hh2-39"></a>

## 3.2　PERFORM语句

PERFORM语句用于执行在COBOL中所编写的相应处理过程。这些处理过程通常在程序最后进行编写，且每一处理过程都有一个唯一的处理过程名。处理过程相当于COBOL中的函数，而PERFORM语句则用于调用这些函数。

例如，假设以下程序在过程部中存在两段相同的使用MOVE语句进行传送操作的代码。在程序中并未使用PERFORM语句，相应代码如下：

```cobol
    IDENTIFICATION  DIVISION.
    PROGRAM-ID.  NO-PERFORM.
    AUTHER.  XXX.
    *
    ENVIRONMENT  DIVISION.
    *
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01  IN-AREA.
        05   IN-DATA1   PIC X.
        05   IN-DATA2   PIC XX.
    01  R-NUM          PIC 9.
    01  SAVE-AREA.
        05   SAVE-REC1   PIC X.
        05   SAVE-REC2   PIC XX.
```

<span id="text00007.html_pg46"></span>  

```cobol


    01  S-NUM          PIC 9.
    *
    PROCEDURE   DIVISION.
           …
           MOVE  IN-DATA1  TO  SAVE-REC1.
           MOVE  IN-DATA2  TO  SAVE-REC2.
           MOVE  R-NUM  TO  S-NUM.
           …
           MOVE  IN-DATA1  TO  SAVE-REC1.
           MOVE  IN-DATA2  TO  SAVE-REC2.
           MOVE  R-NUM  TO  S-NUM.
           …
             STOP  RUN.
```

如果在该程序中将这部分传送代码编写为一个处理过程，放在程序最后。这样，在程序中便可通过PERFORM语句多次调用该处理过程，以简化编码，并使程序结构清晰。应用PERFORM语句的相应代码如下：

```cobol
    IDENTIFICATION  DIVISION.
    PROGRAM-ID.  WITH-PERFORM.
    AUTHER.  XXX.
    *
    ENVIRONMENT  DIVISION.
    *
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01  IN-AREA.
        05   IN-DATA1   PIC X.
        05   IN-DATA2   PIC XX.
    01  R-NUM          PIC 9.
    01  SAVE-AREA.
        05   SAVE-REC1   PIC X.
        05   SAVE-REC2   PIC XX.
    01  S-NUM          PIC 9.
    *
    PROCEDURE   DIVISION.
         …
         PERFORM  100-COPY-PROCESS.
         …
         PERFORM  100-COPY-PROCESS.
           …
             STOP  RUN.
    100-COPY-PROCESS.
           MOVE  IN-DATA1  TO  SAVE-REC1.
           MOVE  IN-DATA2  TO  SAVE-REC2.
           MOVE  R-NUM  TO  S-NUM.
```

第二段程序与第一段程序实现的功能相同。但第二段程序通过运用PERFORM语句，显然要比第一段程序结构清晰，且代码编写量也较少。在实际开发中，我们会将重复使用的代码用段落<span id="text00007.html_pg47"></span> 将其封装，然后进行调用。此外，在PERFORM语句中还可通过THRU选项同时对多个处理过程进行执行。不过通常情况下，为规范编码，此方式下最多同时执行两个处理过程。并且第二个处理过程只含有一条EXIT语句。相应代码如下：

```cobol
    …
    PERFORM  100-TEST-PROC
        THRU  100-END-TEST-PROC.
    …
    100-TEST-PROC.
        do something.
    100-END-TEST-PROC.
       EXIT.
```

最后，结合PERFORM语句中不同的选项及格式，还可组合成其他几种相关语句。这些语句包括PERFORM UNTIL语句、线上PERFORM语句以及PERFORM VARYING语句。其中前两种语句将在第6章“流程控制”的循环结构中讲解。

<a id="text00007.html_hh2-40"></a>

## 3.3　ACCEPT和DISPLAY语句

ACCEPT语句和DISPLAY语句也是在COBOL中常用的两条语句。尤其是当对程序进行调试时，这两条语句的灵活性将在很大程度上方便调试的过程。

<a id="text00007.html_hh3-41"></a>

### 3.3.1　使用ACCEPT语句接受数据

ACCEPT语句主要用于从程序外部接受数据。该语句既可接受由用户从终端输入的数据，也可接受由系统产生的相应数据。所接受的数据将存放在COBOL数据部中所定义的相应变量中。例如，以下程序定义了一组变量，并通过ACCEPT语句接受用户输入的数据，存入相应变量中。相关代码如下：

```cobol
    IDENTIFICATION  DIVISION.
    PROGRAM-ID.  ACCEPT-ONE.
    AUTHER.  XXX.
    *
    ENVIRONMENT  DIVISION.
    *
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01  INPUT-AREA.
        05   IN-FIELD1   PIC X.
        05   IN-FIELD2   PIC XX.
        05   IN-FIELD3   PIC 9.
    …
    *
    PROCEDURE   DIVISION.
           …
           ACCEPT  IN-FIELD1.
           …
```

<span id="text00007.html_pg48"></span>  

```cobol


           ACCEPT  IN-FIELD2.
           …
           ACCEPT  IN-FIELD3.
             STOP  RUN.
```

当用户从终端（键盘）上输入数据时，这些数据将直接通过ACCEPT语句保存到相应变量中。由于实际输入数据通常是以文件形式存放的，因此这种方式通常只用于输入少量的数据。

当使用ACCEPT语句接受系统数据时，主要是接受系统相应的日期或时间数据。这些数据主要包括如下几种：

- **DATE。** 对应按月份计算的日期，数据格式为yymmdd。其中yy代表年，mm代表月，dd代表该月中具体的哪一天。
- **DAY。** 对应按一年中绝对天数计算的日期，数据格式为yyddd。其中yy代表年，ddd代表该年中的绝对天数。例如，对于平年而言，12月31日在此便通过365表示。
- **DAY-OF-WEEK。** 对应一周之内的星期数。接受数据的格式应定义为PIC 9，数值范围为1～7。
- **TIME。** 对应具体的时间，格式为hhmmsshh。其中前两个hh代表小时数，mm代表分钟数，ss代表秒数。最后两个hh则表示hundredths from midnight。

例如，下面这段程序便首先定义了一组变量，用于保存按月份计算的日期数据。其后再通过ACCEPT语句接受相应数据并将数据保存到该组变量中。代码如下：

```cobol
    IDENTIFICATION  DIVISION.
    PROGRAM-ID.  ACCEPT-TWO.
    AUTHER.  XXX.
    *
    ENVIRONMENT  DIVISION.
    *
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01  TEST-DATE.
        05   TEST-YEAR     PIC 99.
        05   TEST-MONTH   PIC 99.
        05   TEST-DAY      PIC 99.
     …
    *
    PROCEDURE   DIVISION.
           …
           ACCEPT  TEST-DATE  FROM  DATE.
           …
             STOP  RUN.
```

<a id="text00007.html_hh3-42"></a>

### 3.3.2　使用DISPLAY语句输出数据

DISPLAY语句用于对数据实现输出操作。在第1章中给出的Hello World程序便使用了DISPLAY语句。在该程序中，DISPLAY语句用于直接输出“Hello World”字符数据。同时，DISPLAY语句还可对变量进行输出，此时将输出变量中所包含的数据。例如，以下程序将分别输出程序中<span id="text00007.html_pg49"></span> 所设置的变量以及从用户处接受数据的变量的值。这里DISPLAY的用法与C当中的PRINT的用法类似：

```cobol
    IDENTIFICATION  DIVISION.
    PROGRAM-ID.  DISPLAY-ONE.
    AUTHER.  XXX.
    *
    ENVIRONMENT  DIVISION.
    *
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01  TEST-AREA.
         05   TEST-DATA1   PIC X(5).
         05   TEST-DATA2   PIC X(5).
    *
    PROCEDURE   DIVISION.
            MOVE  'SYS'  TO  TEST-DATA1.
            ACCEPT  TEST-DATA2.
            DISPLAY  TEST-DATA1.
            DISPLAY  TEST-DATA2.
              STOP  RUN.
```

如果用户所输入的数据为“USER”，则以上代码执行后，将有如下输出结果：

```text
    SYS
    USER
```

使用DISPLAY语句还可同时对多项数据进行输出。这些数据既可为由引号引起来的字符（直接数），也可为包含有数据的变量。各数据之间可以用空格或逗号隔开。例如，以下程序将通过DISPLAY语句分别对多个数据同时进行输出。但是现行的代码，基本上不会对多个数据进行输出，这点大家注意。

```cobol
    IDENTIFICATION  DIVISION.
    PROGRAM-ID.  DISPLAY-TWO.
    AUTHER.  XXX.
    *
    ENVIRONMENT  DIVISION.
    *
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01  TEST-AREA.
         05   T-LANG        PIC X(10).
         05   T-PLATFORM   PIC X(10).
    *
    PROCEDURE   DIVISION.
           MOVE  'COBOL'  TO  T-LANG.
           MOVE  'MAINFRAME'  TO  T-PLATFORM.
           DISPLAY  'THIS  IS  ABOUT :' ,T-LANG.
           DISPLAY  T-LANG  'IS  RUNNED  ON'  T-PLATFORM.
             STOP  RUN.
```

<span id="text00007.html_pg50"></span>

以上代码执行后，将有如下输出结果：

```text
    THIS  IS  ABOUT  COBOL
    COBOL  IS  RUNNED  ON  MAINFRAME
```

<a id="text00007.html_hh2-43"></a>

## 3.4　REDEFINES语句

REDEFINES语句用于对同一块内存区域进行重定义，就是将同一个内存区域定义为不同的结构。例如，以下程序便通过REDEFINES语句定义了3个指向同一内存区域的变量，代码如下：

```cobol
    IDENTIFICATION  DIVISION.
    PROGRAM-ID.  RE-DEF.
    AUTHER.  XXX.
    *
    ENVIRONMENT  DIVISION.
    *
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01  TEST-AREA.
         05   TEST-A         PIC X(4).
         05   TEST-B  REDEFINES  TEST-A.
         05   TEST-C  REDEFINES  TEST-A.
    *
    PROCEDURE   DIVISION.
           MOVE  'TEST'  TO  TEST-A.
           DISPLAY  TEST-A.
           DISPLAY  TEST-B.
           DISPLAY  TEST-C.
             STOP  RUN.
```

以上代码执行后，将有如下输出结果：

```text
    TEST
    TEST
    TEST
```

**注意：** *REDEFINES语句不能用于对66层和88层数据进行重定义．同时，该语句也不能对文件节中的01层数据重定义。不过，其对于工作存储节中的01层数据则是可以重定义的。*

<a id="text00007.html_hh2-44"></a>

## 3.5　文件相关语句

COBOL程序中实际用到的数据通常来源于文件。此处所说的文件主要是指常规文件，和文件相关的语句最基本的是打开、关闭文件语句，以及对于文件的读写语句。下面分别予以讲解。

<a id="text00007.html_hh3-45"></a>

### 3.5.1　OPEN和CLOSE语句

OPEN语句用来实现对文件的打开操作。在对文件进行任何处理之前，必须通过OPEN语句<span id="text00007.html_pg51"></span> 将其打开。同时，OPEN语句还可指定该文件在打开后是用于输入操作还是输出操作。例如，以下程序通过该语句实现了文件的打开操作：

```cobol
    IDENTIFICATION  DIVISION.
    PROGRAM-ID.  FILE-OPEN.
    AUTHER.  XXX.
    *
    ENVIRONMENT  DIVISION.
    INPUT-OUTPUT  SECTION.
    FILE-CONTROL.
       SELECT  CUSTOMER-FILE
            ASSIGN  TO  S-SYSIN.
       SELECT  PRINT-FILE
            ASSIGN  TO  S-SYSOUT.
    *
    DATA  DIVISION.
    FD  CUSTOMER-FILE.
    …
    FD  PRINT-FILE.
    …
    *
    PROCEDURE   DIVISION.
         OPEN  INPUT     CUSTOMER-FILE
                OUTPUT   PRINT-FILE.
         …
             STOP  RUN.
```

此外，OPEN语句也可用于同时打开多个用于同一操作的文件。各文件之间可通过空格隔开。例如，以下OPEN语句将同时打开两个用于输入操作的文件：

```cobol
    OPEN  INPUT  IN-FILE1   IN-FILE2.
```

最后，对于使用OPEN语句打开文件，主要有以下几点需要注意：

- 文件名需要同环境部输入／输出节中由SELECT语句所指定的文件名一致。
- OPEN语句可以出现在程序任何位置，但通常写于程序开头或第一条读写文件的语句之前。
- 如果在读写文件之前没有打开文件，则程序将会非正常终止（ABEND）。

与OPEN语句相对应，CLOSE语句用于关闭已打开的文件。CLOSE语句同样也可出现在程序的任何位置。不过该语句通常写于程序结尾或最后一条读写文件的语句之后。例如，以下代码反映了在程序中对文件操作前后的大致结构：

```cobol
    IDENTIFICATION  DIVISION.
    PROGRAM-ID.  FILE-PERIOD.
    AUTHER.  XXX.
    *
    ENVIRONMENT  DIVISION.
    INPUT-OUTPUT  SECTION.
    FILE-CONTROL.
```

<span id="text00007.html_pg52"></span>  

```cobol


       …
    *
    DATA  DIVISION.
    …
    *
    PROCEDURE   DIVISION.
           OPEN  INPUT     CUSTOMER-FILE
                  OUTPUT   PRINT-FILE.
    …
           CLOSE   CUSTOMER-FILE  PRINT-FILE.
             STOP  RUN.
```

<a id="text00007.html_hh3-46"></a>

### 3.5.2　READ语句

READ语句用于从文件中读取数据。使用READ语句读文件时，实际上是将文件中的数据读到由FD语句所定义的结构体之中。在读取一条记录之后，便可通过这些变量访问到文件中的数据信息。以下代码反映了READ语句的常见用法：

```cobol
    IDENTIFICATION  DIVISION.
    PROGRAM-ID.  FILE-READ.
    AUTHER.  XXX.
    *
    ENVIRONMENT  DIVISION.
    INPUT-OUTPUT  SECTION.
    FILE-CONTROL.
      SELECT  CUSTOMER-FILE
            ASSIGN  TO  S-SYSIN.
       …
    *
    DATA  DIVISION.
    FILE  SECTION.
    FD  CUSTOMER-FILE
         RECORDING MODE IS F.
    01  CUSTOMER-RECORD.
        05  CUST-NO        PIC 9(5).
        05  CUST-NAME     PIC X(10).
    WORKING-STORAGE  SECTION.
    01  EOF-FLAG           PIC X   VALUE  'N'.
    …
    *
    PROCEDURE   DIVISION.
           OPEN  INPUT     CUSTOMER-FILE.
           READ  CUSTOMER-FILE
                  AT  END MOVE 'Y' TO  EOF-FLAG
           END-READ.
           PERFORM  100-READ-NEXT
                 UNTIL  EOF-FLAG = 'Y'.
           CLOSE   CUSTOMER-FILE.
             STOP  RUN.
```

<span id="text00007.html_pg53"></span>  

```cobol


     100-READ-NEXT.
           process the file record
           READ  CUSTOMER-FILE
                  AT  END MOVE 'Y' TO  EOF-FLAG
           END-READ.
```

以上READ语句中包含AT END选项。该选项表示的意思是当读到文件末尾时将采取何种操作。此处所做的操作是将EOF-FLAG变量置为“Y”。

同时，由于文件中通常包含多条逻辑记录，但使用READ语句每次只能读取一条，因此，通常是将READ语句置于一个循环结构体中，以顺次读取到文件中的每一条记录。图3.1为读取文件的处理过程。

<img src="images/Image00023.jpg" style="width:70.0%" alt="image" />

图3.1　读取文件在程序中通常的处理过程

此外，通过结合不同的选项，READ语句还有一些其他用法格式。例如，以下语句将把文件数据读取到指定区域中（并非由FD语句定义的变量）。并且在读取结束和非结束时都采取相应操作，语句如下。这里就是用其他的控制方式来读取的：

```cobol
    READ  CUSTOMER-FILE  INTO   OTHER-AREA
      AT  END  MOVE  'Y'  TO  EOF-FLAG
      NOT  AT  END  PERFORM  100-PROCESS-RECORD
    END-READ.
```

<span id="text00007.html_pg54"></span>

<a id="text00007.html_hh3-47"></a>

### 3.5.3　WRITE语句

WRITE语句与READ语句相对应，主要用于对文件进行写入。以下为几种WRITE语句的常见使用方式：

```cobol
    WRITE  CUSTOMER-RECORD.        /*以系统默认格式写入/输出记录*/
    WRITE  PRINT-LINE          /*在第1行数据之后写入/输出记录*/
          AFTER  ADVANCING 1 LINE.
    WRITE  PRINT-LINE            /*在下一页写入/输出 PAGE-HEADER 里的内容*/
          FROM  PAGE-HEADER
          AFTER  ADVANCING  PAGE.
```

**注意：** *READ语句后面为文件名，而WRITE语句后面则为我们所定义的结构体名。也就是说读取文件时需要指定文件名，而写入文件则需要指定所写入的记录名。*

最后，以下这段程序将顺次读取客户文件CUSTOMER-FILE中的所有数据记录，并将客户编号大于100的相关记录进行输出打印。程序如下：

```cobol
    IDENTIFICATION  DIVISION.
    PROGRAM-ID.  FILE-PROCESS.
    AUTHER.  XXX.
    *
    ENVIRONMENT  DIVISION.
    INPUT-OUTPUT  SECTION.
    FILE-CONTROL.
      SELECT  CUSTOMER-FILE
            ASSIGN  TO  S-SYSIN.
      SELECT  PRINT-FILE
            ASSIGN  TO  S-SYSOUT.
    *
    DATA  DIVISION.
    FILE  SECTION.
    FD  CUSTOMER-FILE
         RECORDING MODE IS F.
    01  CUSTOMER-RECORD.
        05  CUST-NO        PIC 9(5).
        05  CUST-NAME     PIC X(10).
    FD  PRINT-FILE.
        RECORDING MODE IS F
        LABEL RECORDS ARE OMITTED
        RECORD CONTAINS 132 CHARACTERS
        DATA RECORD IS PRINT-LINE.
    01  PRINT-LINE         PIC X(132).
    WORKING-STORAGE  SECTION.
    01  EOF-FLAG           PIC X   VALUE  'N'.
    01  HEADING-LINE.
        05  FILLER         PIC  X(5)
```

<span id="text00007.html_pg55"></span>  

```cobol


                            VALUE  SPACES.
        05  FILLER         PIC  X(15)
                            VALUE  'CUSTOMER  NO'.
        05  FILLER         PIC X(7)
                            VALUE  SPACES.
        05  FILLER         PIC X(15)
                            VALUE  'CUSTOMER  NAME'.
        05  FILLER         PIC X(90).
    01  OUTPUT-LINE.
        05  FILLER         PIC  X(10)
                            VALUE  SPACES.
        05  PRT-NO        PIC  X(5).
        05  FILLER         PIC X(15)
                            VALUE  SPACES.
        05  PRT-NAME      PIC X(10).
        05  FILLER         PIC X(92).
    *
    PROCEDURE   DIVISION.
           OPEN  INPUT     CUSTOMER-FILE
                   OUTPUT  PRINT-FILE.
           READ  CUSTOMER-FILE
                  AT  END MOVE 'Y' TO  EOF-FLAG
           END-READ.
           PERFORM  100-WRITE-HEADING.
           PERFORM  200-PROCESS-RECORDS
                 UNTIL  EOF-FLAG = 'Y'.
           CLOSE   CUSTOMER-FILE
                    PRINT-FILE.
             STOP  RUN.
     100-WRITE-HEADING.
           MOVE  HEADING-LINE  TO  PRINT-LINE.
           WRITE  PRINT-LINE.
     200-PROCESS-RECORDS.
           IF  CUST-NO > 100
               MOVE  CUST-NO  TO  PRT-NO.
               MOVE  CUST-NAME  TO  PRT-NAME.
               WRITE  PRINT-LINE  FROM  OUTPUT-LINE
           END-IF.
           READ  CUSTOMER-FILE
                  AT  END MOVE 'Y' TO  EOF-FLAG
           END-READ.
```

<a id="text00007.html_hh2-48"></a>

## 3.6　小结

本章主要讲解了COBOL语言中的各种常用语句。这些语句在今后各章节中会经常用到，因此需要熟练掌握。

<span id="text00007.html_pg56"></span>

首先，讲解了传送语句MOVE与执行语句PERFORM。其中，MOVE语句主要用于数据的传送操作。PERFORM语句则主要用于执行COBOL中的处理过程。在COBOL中通常会将一些逻辑处理用段落来封装。这两条语句十分重要，将贯穿于COBOL语言的始终，需要牢固掌握。

然后，分别介绍了ACCEPT语句、DISPLAY语句以及REDEFINES语句。ACCEPT语句用于接受数据，DISPLAY语句用于输出数据，该语句在进行程序调试的时候非常重要。这两条语句是一个相对的概念。REDEFINES语句则用于对同一内存区域进行重定义。学习这部分内容，需要熟练掌握这3种基本语句的格式及功能。

最后，讲解文件相关的基本语句。主要包括用于打开文件的OPEN语句；用于关闭文件的CLOSE语句；用于读取文件的READ语句；以及用于写入文件的WRITE语句。学习这部分内容，关键需要掌握在COBOL中关于文件处理的大致流程。

<a id="text00007.html_hh3-49"></a>

### 习题

1．我们在进行同名传送值的时候应该注意哪些地方？

2．使用DISPLAY语句的时候应该注意什么？

3．用OPEN语句打开文件与用WRITE语句写入文件的时候有什么区别？

</div>

<span id="text00008.html"></span>

<a id="text00008.html_chapter"></a>

<div class="chapter">

# 第4章　字符串及其操作

本章主要对COBOL程序中最主要的字符串进行介绍。首先讲解字符串的基本概念，其后，讲解与字符串有关的一些基本操作，包括字符串的合并、拆分、替换以及转换。最后，讲解与字符串相关的一些库函数的用法。

<a id="text00008.html_hh2-50"></a>

## 4.1　字符串的基本概念

COBOL中的字符串实际上就是由一组连续字符所形成的数据。关于这一点，在前面学习基本数据类型中的字符类型数据定义时曾提到过。字符类型数据的定义方式如下：

```cobol
      01  STR-ONE     PIC  XXXXX.
      01  STR-TWO     PIC  X(10).
```

以上两种定义方式都是正确的。其中第一种方式是通过5个连续出现的定义符号X进行定义的。该语句定义了一个拥有5个字符长度的字符型变量。第二种定义方式是在定义符号X后面加上一个括号，括号中所填数值即为该字符型变量的长度。这条语句定义了一个拥有10个字符长度的字符型变量。

在完成字符变量的定义后，通常还应该对所定义的变量赋上一个初始值。其中既可通过直接数对变量赋值，也可通过VALUE语句对变量赋值。并且，当某一变量中已含有数据时，也可使用MOVE语句对另一字符型变量赋值。以下代码示例了这3种赋值方式：

```cobol
    …
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01     STR-1            PIC    X(5)  VALUE 'ABCED'.
    01     STR-2            PIC    X(5).
    01     STR-3            PIC    X(5).
    *
    PROCEDURE   DIVISION.
         MOVE  'ABCDE'  TO  STR-2.
         MOVE  STR-1  TO   STR-3.
         DISPLAY  'STR-1:', STR-1.
         DISPLAY  'STR-2:' , STR-2.
         DISPLAY  'STR-3:' , STR-3.
         DISPLAY  'COMPLETED !'.
            STOP  RUN.
```

<span id="text00008.html_pg58"></span>

该段代码执行后，将会有以下输出结果：

```text
    STR-1: ABCDE
    STR-2: ABCDE
    STR-3: ABCDE
    COMPLETED !
```

以上代码一共定义了3个字符数据类型，分别为STR-1、STR-2和STR-3。其中字符串STR-1是VALUE语句在对其定义的同时赋的初值。字符串STR-2是将直接数“ABCDE”赋给它作为初值。字符串STR-3是通过MOVE语句将已存有数据的另一字符型变量STR-1中的内容传送到其下而完成的赋值。同时还需注意的是，程序中出现的两个直接数“ABCDE”和“COMPLETED !”实际上也属于字符串。只是该字符串属于直接数类别，没有进行定义，因而没有对应的变量名称。

**注意：** *COBOL中的字符串和通常使用C语言编写的程序中的字符串是有区别的。在C语言中，字符串在机内存储时系统要在其末尾添加一个空字符'\0'作为其结束标志。而COBOL中是不需要对字符串添加任何结束标志的．COBOL中字符串型变量的存储长度是其显现出来的实际长度。*

<a id="text00008.html_hh2-51"></a>

## 4.2　使用STRING语句合并字符串

前面一节简单介绍了COBOL中字符串的基本概念。下面，将重点介绍对字符串的实际操作。字符串三大最基本的操作分别为合并、拆分及转换。本节主要介绍如何对字符串进行合并操作。

<a id="text00008.html_hh3-52"></a>

### 4.2.1　STRING语句的基本用法

当需要将2个以上的字符串合并为一个字符串时，通常使用STRING语句完成。下面这段代码表明了使用STRING语句合并字符串的基本操作：

```cobol
    …
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01     FIRST-NAME            PIC    X(10).
    01     LAST-NAME             PIC    X(10).
    01     FULL-NAME             PIC    X(20).
    *
    PROCEDURE   DIVISION.
         MOVE  'ADAM'  TO  FIRST-NAME.
         MOVE  'SMITH'  TO  LAST-NAME.
         STRING
           FIRST-NAME   DELIMITED  BY  SPACE
           ' '  DELIMITED BY SIZE
           LAST-NAME   DELIMITED   BY  SPACE
           INTO  FULL-NAME.
         DISPLAY  'FIRST NAME:',FIRST-NAME.
         DISPLAY  'LAST NAME:',LAST-NAME.
         DISPLAY  'FULL NAME:',FULL-NAME.
            STOP  RUN.
```

<span id="text00008.html_pg59"></span>

该段代码执行后，将有以下输出结果：

```text
    FIRST NAME: ADAM
    LAST NAME: SMITH
    FULL NAME: ADAM SMITH
```

以上程序实现的功能实际上是将分开存储放置的某人姓与名字符串合并为一个完整的姓名字符串。FIRST-NAME字符串存放该人的名，LAST-NAME字符串存放该人的姓。FULL-NAME字符串存放该人完整的姓名，由以上两字符串合并而成。该程序实现字符串合并操作的重点语句为：

```cobol
    STRING
       FIRST-NAME   DELIMITED  BY  SPACE
       ' '  DELIMITED BY SIZE
       LAST-NAME   DELIMITED   BY  SPACE
       INTO  FULL-NAME.
```

以上即为STRING语句的基本格式。其中每项用于合并的字符串后面都要加上DELIMITED BY子句。DELIMITED BY子句后面有两个选项，分别为SPACE和SIZE。这两个选项的作用分别如下：

- **SPACE。** 以SPACE为分隔符，将SPACE之前的值进行合并，SPACE之后的值不进行合并操作。
- **SIZE。** 将前面对应的字符型变量按照全部长度内容进行合并。

对应前面的代码，可以看到参与合并的字符串共有3项。这3项字符串依次为FIRST-NAME、由一个空格所形成的直接数字符串以及LAST-NAME。其中，FIRST-NAME和LAST-NAME中的实际内容分别为：

```text
    FIRST-NAME：ADAM_ _ _ _ _ _
    LAST-NAME：SMITH_ _ _ _ _
```

此处使用下画线表示空格。由于这两项字符串数据的定义语句如下，因此其存储长度都为10个字符：

```cobol
    01     FIRST-NAME            PIC    X(10).
    01     LAST-NAME             PIC    X(10).
```

同时，由于对这两个字符串的赋值语句如下，赋值的长度小于定义的长度。因此，需要在这两个字符串数据后加上相应的空格以填充其定义的长度：

```cobol
      MOVE  'ADAM'  TO  FIRST-NAME.
         MOVE  'SMITH'  TO  LAST-NAME.
```

然而，在进行合并时，我们并不希望将这些多余的空格也合并到新的字符串中。因此，这里使用了DELIMITED BY子句中的SPACE选项将多余的空格进行了截取。截取之后，两者实际参与合并的内容如下：

```text
    FIRST-NAME：ADAM
    LAST-NAME：SMITH
```

然而，如果仅仅是对以上这两项内容进行合并，则最终输出结果会将二者连接在一起，这样不利区分。也就是说，若使用下面这条STRING语句进行合并，则输出结果形式将不太理想：

```cobol
    STRING
```

<span id="text00008.html_pg60"></span>  

```cobol
       FIRST-NAME   DELIMITED  BY  SPACE
       LAST-NAME   DELIMITED   BY  SPACE
       INTO  FULL-NAME.
```

将原程序中的STRING语句替换为这条STRING语句后，输出结果如下所示：

```text
    FIRST NAME: ADAM
    LAST NAME: SMITH
    FULL NAME: ADAMSMITH
```

可以看到，这时输出的完整姓名FULL NAME，将组成姓和名的字母连接到了一起，无法区分开来。为了保证视觉的美观，因此，这时还需要在合并后的字符串中插入一个空格，以区分哪几个字母是姓，哪几个字母是名。插入空格时，就不能再用DELIMITED BY SAPCE子句了，否则将插入不进任何东西。插入空格以及插入带空格的字符串时，必须使用DELIMITED BY SIZE子句，将整个进行插入。原程序中插入空格的语句如下：

```text
    ' '  DELIMITED BY SIZE
```

这样，原程序依次将FIRST-NAME、一个空格（作为姓和名的分隔符）及LAST-NAME进行了合并。并且，对于FIRST-NAME和LAST-NAME这两个字符串，仅将其有效部分进行合并。最终，合并后的3个字符串便组成了另一个新的字符串。该字符串显示完整的姓名信息，并且在姓和名之间留有一个空格以进行区分。

#### DELIMITED BY子句

（分割）短语，除了使用保留字SIZE SPACE，表示整个发送项参加连接操作外，还可以在BY的后面使用字符值常量或字符型数据项。BY后面的字符值常量或数据项内容称作分割符。在执行STRING语句时，发送项的内容以分割符为界，定界符左边的内容参加合并操作，分割符本身及其右边的内容舍去不用。如果发送项中没有与分割符相匹配的内容，则整个发送项全参加合并操作。分割符可以是单字符，也可以是多字符的字符串：

```cobol
    77  A  PIC  X（5）  VALUE  "ABCDE"。
    77  B  PIC  X（5）  VALUE  "EFGHI"。
    77  C  PIC  X（10）  VALUE  ALL"＊"。
    STRING  A  DELIMITED  BY  "C"，B  DELIMITED  BY  "F"
              INTO  C。
    DISPLAY  'C:' C.
```

运行代码的结果如下：

```text
    ABE＊＊＊＊＊＊＊。
```

<a id="text00008.html_hh3-53"></a>

### 4.2.2　STRING语句的综合应用

上一小节简单介绍了STRING语句的基本用法。根据其基本用法，该语句在实际开发中常常用于将文件中各条分开放置的记录组成一条完整的输出信息。以下结合一个具体实例，说明STRING语句在实际开发中的综合应用。假设某一公司员工各项财务收入信息文件INCOME-SYSIN包含有如下信息：

- 员工的工号
- 员工姓名
- 员工住址

<span id="text00008.html_pg61"></span>

- 工资
- 奖金
- 出差报销费用
- 本次工资及奖金发放的具体时间
- 本次出差报销的具体时间

该文件包含有多条记录，分别对应每一位员工的相关信息。为方便说明问题，这里不妨假设其中第一条记录的具体信息如下：

```cobol
    10742
    WANG_WEI _ _ _ _ _ _ _
    WU_HAN_SHI_JIANG_HAN_QU_YOU_YI_LU
    3500
    1000
    802.75
    08/01/31
    08/01/25
```

现要求只输出员工及其出差报销信息，并且出差报销费用只取其整数部分。此外，每条输出记录要有相应编号，编号从00001开始顺次往下排。最后，每条输出信息要求统一从第5列开始输出。则实现该功能完整的程序代码如下：

<span id="text00008.html_pg62"></span>

```cobol
    IDENTIFICATION   DIVISION.
    PROGRAM-ID      INCOME-PROG.
    AUTHER           XXX.
    *
    ENVIRONMENT   DIVISION.
    INPUT-OUTPUT SECTION.
    FILE-CONTROL.
       SELECT  INCOME-FILE
            ASSIGN  TO  INCOME-SYSIN.
    *
    DATA  DIVISION.
    FILE SECTION.
    FD  INCOME-FILE
    RECORDING MODE IS F.
    01  RECORD.
         05   EMPLOEE-INFO.
               10   EMP-NUMBER   PIC 9(5).
               10   EMP-NAME      PIC X(15).
               10   EMP-ADDRESS  PIC X(35).
         05   INCOME-INFO.
               10   SALARY         PIC 9(4).
               10   BONUS          PIC 9(4).
               10   REIMBURSE     PIC 999.99.
               10   SAL-DATE       PIC X(8).
               10   REIM-DATE      PIC X(8).
    WORKING-STORAGE  SECTION.
     77   PRT-LINE    PIC  X(100).
     77   LINE-POS    PIC  S9(4).
     77   LINE-NO     PIC  9(5).
     77   DEC-POINT  PIC X VALUE '.'.
     77   EOF-FLAG   PIC X VALUE 'N'.
    *
    PROCEDURE   DIVISION.
        OPEN  INPUT  INCOME-FILE.
          READ   INCOME-FILE
               AT  END  MOVE 'Y' TO EOF-FLAG
          END-READ.
        PERFORM 100-PROCESS-RECORDS
        VARYING LINE-NO FROM 1 BY 1
        UNTIL  EOF-FLAG = 'Y'.
        CLOSE   TEST-FILE.
            STOP  RUN.
    100-PROCESS-RECORDS.
        MOVE 5 TO LINE-POS.
        STRING
           LINE-NO SAPCE EMPLOEE-INFO  SPACE
            DELIMITED BY SIZE
        REIMBURSE
            DELIMITED BY DEC-POINT
      SPACE REIMDATE
            DELIMITED BY SIZE
        INTO RPT-LINE
        WITH  POINTER LINE-POS.
        DISPLAY  PRT-LINE.
        READ   INCOME-FILE
             AT  END  MOVE 'Y' TO EOF-FLAG
        END-READ.
```

<img src="images/Image00024.jpg" style="width:50.0%" alt="image" />

<img src="images/Image00025.jpg" style="width:50.0%" alt="image" />

<img src="images/Image00026.jpg" style="width:50.0%" alt="image" />

该段程序执行后，将有如下输出信息（下画线表示空格）：

```cobol
      第5列
        ↓
    00001_WANG_WEI_ _ _ _ _ _ _ _802_08/01/25
    00002_…
    …
```

其中省略号省略了其他记录对应的输出信息。该段程序实际上完成了以下3个任务：

- 选择相关的字符串信息进行合并。
- 指定每条信息在输出字符串中所在的具体位置。
- 对报销费用字符串进行了截取。

对应于STRING的基本用法，该程序中所扩展的两条STRING子句如下：

- DELIMITED BY DEC-POINT。这是对DELIMITED BY子句的延伸。在上一小节STRING的基本用法里只讲了在BY的后面接上SIZE或SPACE选项。而此处BY后面接的是一个<span id="text00008.html_pg63"></span> 变量名称，该变量的内容为一个小数点。因此这里是将REIMBURSE变量中小数点以前的部分进行截取并用于合并。实际上，BY后可接任何一个变量，并将该变量中保存的字符作为原字符串的截取符。截取符的用法与SPACE选项类似。
- WITH POINTER。该语句指定合并生成字符串的起始位置，类似于一个指针。原程序中其后为LINE-POS变量，且该变量保存有数值5。因此合并后字符串的起始位置在新字符串PRT-LINE的第5位。

<a id="text00008.html_hh2-54"></a>

## 4.3　使用UNSTRING语句拆分字符串

我们知道合并字符串使用STRING语句，同样拆分字符串使用UNSTRING语句。本节首先介绍UNSTRING的基本语法，然后在此基础上，讲解UNSTRING语句在实际的程序当中的用法。

<a id="text00008.html_hh3-55"></a>

### 4.3.1　UNSTRING语句的基本用法

当需要将字符串进行拆分时，通常就要用到UNSTRING语句。UNSTRING语句相当于是STRING语句的逆运算。

下面，仍然结合前面利用STRING语句合并姓名的例子介绍UNSTRING语句的基本用法。这次假设此人的姓名“ADAM SMITH”已保存在一个变量之中。此程序所需完成的功能是将该条完整的姓名拆分为姓和名两个字符串，并分别存放到不同的变量之中。程序代码如下：

```cobol
    …
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01     FULL-NAME       PIC   X(20)
                                   VALUE  'ADAM SMITH'.
    01     LAST-NAME       PIC   X(10).
    01     FIRST-NAME      PIC   X(10).
    *
    PROCEDURE   DIVISION.
         UNSTRING  FULL-NAME
                      DELIMITED BY ' '
                      INTO   FIRST-NAME
                             LAST-NAME.
         DISPLAY 'FULL NAME:', FULL-NAME.
         DISPLAY 'FIRST NAME:', FIRST-NAME.
         DISPLAY 'LAST NAME:', LAST-NAME.
           STOP RUN.
```

以上代码运行后，将有如下输出信息。

```text
    FULL NAME: ADAM SMITH
    FIRST NAME: ADAM
    LAST NAME: SMITH
```

由此可见，存放有完整姓名信息的FULL NAME字符串变量被拆分为了两个新的字符串。其中一个字符串名称为FIRST-NAME，保存FULL NAME中的前一部分内容“ADAM”。另一个字符串名称为LAST-NAME，保存FULL NAME中的后一部分内容“SMITH”。FULL NAME中的这两部<span id="text00008.html_pg64"></span> 分是通过空格分隔开来的。因此，在拆分该字符串时使用了以下这条子句用以划分拆分的内容：

```text
      DELIMITED BY ' '
```

分隔符的用法，请参照STRING语句当中的说明。例如，下面这段程序就使用日期分隔符'/'替代了上面代码中的空格''。该程序实现的功能是将一个完整的日期分成年、月、日三个部分，依次存放在不同变量中。代码如下：

```cobol
    …
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01     DATE             PIC   X(10)
    01     YEAR             PIC   X(4).
    01     MONTH            PIC   X(2).
    01     DAY              PIC   X(2).
    *
    PROCEDURE   DIVISION.
        MOVE '2008/01/15'  TO DATE.
        UNSTRING  DATE
                       DELIMITED BY '/ '
                       INTO   YEAR
                               MONTH
                               DAY.
        DISPLAY 'DATE:', DATE.
        DISPLAY 'YEAR:', YEAR.
        DISPLAY 'MONTH:', MONTH.
        DISPLAY 'DAY:', DAY.
        STOP RUN.
```

以上代码运行后，将有如下输出信息：

```text
    DATE: 2008/01/15
    YEAR: 2008
    MONTH: 01
    DAY: 15
```

<a id="text00008.html_hh3-56"></a>

### 4.3.2　UNSTRING语句的综合应用

与STRING语句一样，UNSTRING语句在实际应用中还有一些其他需要注意的地方。下面结合一个实例进行讲解，以加深对UNSTRING语句的理解，同时提高实际应用能力。

假设一家公司对其运营的项目进行管理，需要将某一项目不同类别的信息分开保存到不同的变量中。其中完整的项目信息从文件中的记录获得。保存项目不同类别信息的变量在数据部的工作存储节中定义。完整的代码如下：

```cobol
    IDENTIFICATION   DIVISION.
    PROGRAM-ID        DIVIDE-PROG.
    AUTHER             XXX.
    *
    ENVIRONMENT   DIVISION.
     INPUT-OUTPUT SECTION.
```

<span id="text00008.html_pg66"></span>  

```cobol


     FILE-CONTROL.
        SELECT  PROJECT-FILE
                 ASSIGN  TO  P-SYSIN.
    *
    DATA  DIVISION.
    FILE SECTION.
    FD  PROJECT-FILE
        RECORDING MODE IS F.
    01   PRO-RCD.
         05   LINE-NO         PIC  9(5).
         05   FILLER          PIX  X.
         05   PRO-CODE       PIC  X(10).
         05   FILLER          PIC  X.
         05   PRO-NAME       PIC  X(21).
         05   FILLER          PIC  X.
         05   LEADER-NO      PIC  9(5).
         05   FILLER          PIC  X.
         05   BUDGET        PIC  9(7).99.
    WORKING-STORAGE  SECTION.
    01   DISPLAY-INFO.
          05   P-NAME               PIC  X(21).
          05   FILLER               PIC  X  VALUE  SPACE.
          05   P-UNIT               PIC  XXX.
          05   FILLER               PIC  X  VALUE  SPACE.
          05   P-BUDGET            PIC  9(7).
    01   OTHER-INFO.
          05   PJT-NO              PIC 9(6).
          05   PJT-LEADER-NO      PIC 9(5).
    77    LEN-1         PIC 99.
    77    LEN-2         PIC 99.
    77    DLMBY         PIC X.
    77    STDLM-1      PIC X.
    77    STDLM-2      PIC X.
    77    STR-POS      PIC 9.
    77    FIELD-NUM    PIC 9.
    77    EOF-FLAG     PIC X  VALUE 'N'.
    *
    PROCEDURE   DIVISION.
         OPEN  INPUT   PROJECT-FILE.
           READ  PROJECT-FILE
                  AT  END  MOVE 'Y' TO  EOF-FLAG
           END-READ.
           MOVE  '.'  TO  DLMBY.
           MOVE  7  TO  POS-START.
           PERFORM  100-PROCESS-RECORDS
                  UNTIL   EOF-FLAG = 'Y'.
           CLOSE  PROJECT-FILE.
            STOP RUN.
     100-PROCESS-RECORDS.
           UNSTRING  PRO-RCD.
              DELIMITED  BY  ALL  SPACES OR '/' OR DLMBY
              INTO    PJT-NO  DELIMITER  IN  STDLM-1
                       P-UNIT
                       P-NAME  COUNT  IN  LEN-1
                       PJT-LEADER-NO  DELIMITER IN STDLM-2  COUNT IN  LEN-2
                       P-BUDGET
              WITH  POINTER  STR-POS
              TALLYING  IN  FIELD-NUM
              ON  OVERFLOW  GO  UNSTRING-FINISHED.
     UNSTRING-FINISHED.
           DISPLAY  DISPLAY-INFO.
           READ  PROJECT-FILE
               AT  END  MOVE 'Y' TO EOF-FLAG
           END-READ.
```

以上程序的运行步骤如下：

1．打开文件PROJECT-FILE，读入文件第1条记录。如果遇到文件结束（即该文件为空），则将文件结束标志EOF-FLAG置为'Y'。其中F-FLAG默认值为'N'。对应代码为：

```cobol
        OPEN  INPUT   PROJECT-FILE.
             READ  PROJECT-FILE
                    AT  END  MOVE 'Y' TO  EOF-FLAG
             END-READ.
```

2．将拆分文件时自定义的分隔符小数点'.'存入变量DLMBY中。将拆分字符的起始位置7存入变量STR-POS中。循环执行100-PROCESS-RECORDS处理过程，直至读取文件结束。当读取文件结束时，关闭文件，程序结束。对应代码如下：

```cobol
        MOVE  '.'  TO  DLMBY.
        MOVE  7  TO  STR-POS.
        PERFORM  100-PROCESS-RECORDS
                    UNTIL   EOF-FLAG = 'Y'.
        CLOSE  PROJECT-FILE.
        STOP RUN.
```

3．执行100-PROCESS-RECORDS处理过程，对文件中整条记录的字符串进行拆分。拆分时，从该字符串的第7个位置开始拆分。7由变量STR-POS指定。拆分完成后，将拆分的条目数量保存到变量FIELD-NUM中。当字符串末尾还有未被拆分数据（该程序省略掉项目运算金额的小数部分，因此都不会被完全拆分）时，转到处理过程UNSTRING-FINISHED。对应代码为：

```cobol
        UNSTRING  PRO-RCD.
                DELIMITED  BY  ALL  SPACES OR '/' OR DLMBY
                INTO     PJT-NO  DELIMITER  IN  STDLM.
                         P-UNIT
                         P-NAME  COUNT  IN  LEN
                         PJT-LEADER-NO
                         P-BUDGET  DELIMITER IN STDLM-2  COUNT IN  LEN-2
                WITH  POINTER  STR-POS
                TALLYING  IN  FIELD-NUM
                ON  OVERFLOW  GO  UNSTRING-FINISHED.
```

该段代码中重点有以下几条UNSTRING语句的子句需要掌握：

- DELIMITER IN子句。该子句将此处拆分的分隔符保存到变量中。原程序第一条DELIMITER子句将此处字符串'307428/ITD'中的分隔符'/'保存到了变量STDLM中。第二条项目预算金额中的小数点'.'保存到了变量STDLM-2中。
- COUNT IN子句。该子句记录该拆分部分的字符串长度。原程序中第一条COUNT IN子句记录拆分后的项目名称P-NAME的长度，并将其保存到变量LEN-1中。第二条将输出项目运算金额的长度并保存到变量LEN-2中。
- WITH POINTER子句。该子句后面所跟的变量相当于拆分字符串的指针。原程序对应变量为STR-POS。该变量中的数字7表明从第7个字符处开始拆分。拆分完成后，该变量应指向项目预算金额小数点后的位置，为45。
- TALLYING IN子句。保存拆分的条目数量，即拆分后生成的字符串数量。原程序将字符串拆分成了5个短的字符串，因此将5存入变量FIELD-NUM中。
- ON OVERFLOW子句。表明原字符未拆分完全时需采取的行动。原程序由于项目预算金额最后两位小数未参与拆分，因此执行该子句。执行后跳转到UNSTRING-FINISHED处理过程处。

4．执行UNSTRING-FINISHED处理过程。显示输出信息，并继续读文件的下一条记录。如果文件结束，则将结束标志EOF-FLAG置为'Y'并跳出整个程序的循环。对应语句如下：

```cobol
        UNSTRING-FINISHED.
             DISPLAY  DISPLAY-INFO.
             READ  PROJECT-FILE
                 AT  END  MOVE 'Y' TO EOF-FLAG
             END-READ.
```

现假设该文件中第一条记录信息如下：

```text
        00001_307428/ITD_ONLINE-PAYMENT-SYSTEM_B7831_1085080.50
```

该记录中各自对应的不同类别信息及在字符串中的位置如下：

```text
        LINE-NO      ：00001                 //输入行号，在字符串中的位置为1～5
        FILLER       ：_                     //间隔符，在字符串中的位置为6
        PRO-CODE     ：307428/ITD            //项目代码，在字符串中的位置为7
        FILLER       ：_                     //间隔符，在字符串中的位置为8
        PRO-NAME     ：ONLINE-PAYMENT-SYSTEM //项目名称，在字符串中的位置为9～29
        FILLER       ：_                     //分隔符，在字符串中的位置为30
        LEADER-NO    ：B7831                 //项目组长编号，在字符串中的位置为31～35
        FILLER       ：_                     //分隔符，在字符串中的位置为36
        BUDGET       ：1085080.50            //项目预算金额，在字符串中的位置为37～46
```

则对应这条记录，输出结果如下：

```text
        ONLINE-PAYMENT-SYSTEM_ ITD_1085080
```

该输出结果所对应的变量内容为：

<span id="text00008.html_pg68"></span>

```text
        P-NAME            :   ONLINE-PAYMENT-SYSTEM
        FILLER            :   _
        P-UNIT            :   ITD
        FILLER            :   _
        P-BUDGET          :   1085080
```

程序中定义的其他相关变量中的值分别如下：

```text
        PJT-NO           :   307428
        PJT-LEADER-NO    :   B7831
        LEN-1            :   21
        LEN-2            :   7
        STDLM-1          :    /
        STDLM-2          :    .
        STR-POS          :   45
        FIELD-NUM        :    5
```

<a id="text00008.html_hh2-57"></a>

## 4.4　利用INSPECT语句替换字符串

INSPECT语句主要用于对字符串中的指定部分进行替换，替换之后为全新的字符串。本节主要讲解字符串替换。

<a id="text00008.html_hh3-58"></a>

### 4.4.1　对全体字符进行替换

使用INSPECT语句可以对字符串中出现的全部相同字符进行整体替换。该功能是通过关键字INSPECT加上ALL来实现的。下面这段代码将原字符串中所有的字符“A”替换为“B”，并且将所有的0替换为中画线。该段代码如下：

```cobol
    …
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01     TEST-STRING       PIC   X(10).
    *
    PROCEDURE   DIVISION.
           MOVE 'ADCD0A0A8B' TO TEST-STRING.
           DISPLAY  'BEFORE INSPECT:', TEST-STRING.
           INSPECT  SOURCE-STRING
               REPLACING  ALL  'A'  BY 'B'.
           INSPECT  SOURCE-STRING
               REPLACING  ALL  0  BY '-'.
           DISPLAY  'AFTER INSPECT: ', TEST-STRING.
             STOP RUN.
```

该段代码执行后，将有如下输出信息：

```text
    BEFORE INSPECT: ADCD0A0A8B
    AFTER INSPECT:  BCDC-B-B8B
```

由此可见，原字符串TEST-STRING中的所有字符'B'被替换为了字符'A'。并且，原字符串中的所有数字0也被替换成了中画线'-'。这次替换就是全体替换并且将之前的字符串给覆盖。

<span id="text00008.html_pg69"></span>

<a id="text00008.html_hh3-59"></a>

### 4.4.2　对前缀字符进行替换

这种替换方式是对字符串前面连续出现的一段字符进行替换。该项功能是通过在INSPECT关键字后加上LEADING选项实现的。

下面代码对一段表示数字的字符串进行了替换。替换方式为将原字符串中的前缀0替换成前缀星号'\*'，以进行适当的输出。代码如下：

```cobol
    …
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01     TEST-STRING       PIC   X(10).
    *
    PROCEDURE   DIVISION.
         MOVE '0000567.90'  TO  TEST-STRING.
         DISPLAY  'BEFORE INSPECT:', TEST-STRING.
         INSPECT   TEST-STRING
             REPLACING  LEADING  0  BY  '*'.
         DISPLAY  'AFTER INSPECT: ', TEST-STRING.
           STOP RUN.
```

该段代码执行后，将有如下输出信息：

```text
    BEFORE INSPECT: 0000567.90
    AFTER INSPECT:  ****567.90
```

通过以上代码可以发现，使用LEADING选项只是对前缀字符进行了替换。这里所说的前缀字符替换，只是对首先出现的字符进行替换，而对后面的字符并不会进行替换。

此外，INSPECT语句还可统计并保存前缀字符出现的次数。该项功能是通过结合TALLYING…FOR LEADING…实现的。其中前面一个省略号表示用以保存前缀字符出现次数的变量名。后一个省略号表示该前缀字符。以下代码统计并输出了字符串中前缀字符出现的次数。将上段代码进行修改之后为：

```cobol
    …
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01     TEST-STRING       PIC   X(10).
    01     COUNT            PIC   9   VALUE ZERO.
    *
    PROCEDURE   DIVISION.
         MOVE '0000567.90'  TO  TEST-STRING.
         DISPLAY  'SOURCE STRING:', TEST-STRING.
         INSPECT   TEST-STRING
             TALLYING  COUNT  FOR  LEADING '0'.
         DISPLAY  'HOW MANY LEADING 0: ', COUNT.
           STOP RUN.
```

该段代码执行后，将有如下输出信息：

```text
    SOURCE STRING: 0000567.90
    HOW MANY LEADING 0: 4
```

<span id="text00008.html_pg70"></span>

<a id="text00008.html_hh3-60"></a>

### 4.4.3　对首字符进行替换

对首字符进行替换功能是通过在INSPECT语句中加上FIRST选项实现的。下面代码结合上一小节中的例子，将前缀为星号的字符串首字符替换为了美元符号'\$'。该段代码如下：

```cobol
    …
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01     TEST-STRING       PIC   X(10).
    *
    PROCEDURE   DIVISION.
         MOVE '0000567.90'  TO  TEST-STRING.
         DISPLAY  'SOURCE  DATA:', TEST-STRING.
         INSPECT   TEST-STRING
             REPLACING  LEADING  0  BY  '*'.
         DISPLAY  'CONVERTED  DATA-1: ', TEST-STRING.
         INSPECT   TEST-STRING
             REPLACING  FIRST '*' BY '$'.
         DISPLAY  'CONVERTED  DATA-2:', TEST-STRING.
           STOP RUN.
```

该段代码执行后，将有如下输出信息：

```text
    SOURCE DATA: 0000567.90
    CONVERTED  DATA-1: ****567.90
    CONVERTED  DATA-2: $***567.90
```

以上程序首先将前缀字符进行转换，然后在此基础上再对首字符进行转换。通过两次转换，最终将原始数据0000567.90转换成了标准输出格式\$\*\*\*567.90。

<a id="text00008.html_hh3-61"></a>

### 4.4.4　字符串替换的综合应用

除了上面3种替换方式外，实际应用中还有其他的小技巧。下面这个例子说明了字符串替换的综合应用：

```cobol
    …
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01     TEST-STRING       PIC   X(12).
    *
    PROCEDURE   DIVISION.
         MOVE 'B2.C-AB3H/DE'  TO  INPUT-STRING.
         DISPLAY  'SOURCE  DATA:', TEST-STRING.
         INSPECT   TEST-STRING
             REPLACING  FIRST  'B'  BY  'C'  AFTER  INITIAL  'A'.
         DISPLAY  'CONVERTED-1: ', TEST-STRING.
         INSPECT   TEST-STRING
             REPLACING  CHARACTERS  BY  '0'  BEFORE  INITIAL  '.'.
         DISPLAY  'CONVERTED-2 :', TEST-STRING.
         INSPECT   TEST-STRING
              CONVERTING
                 'ABCDEFGHI'   TO
                 '123456789'
                  AFTER  INITIAL '-'
                  BEFORE INITIAL '/'.
         DISPLAY  'CONVERTED-3 :', TEST-STRING.
           STOP RUN.
```

该段代码执行后，将有如下输出信息：

```text
    SOURCE DATA: B2.C-AB3H/DE
    CONVERTED-1: B2.C-AC3H/DE
    CONVERTED-1: 00.C-AC3H/DE
    CONVERTED-1: 00.C-1338/DE
```

以上程序实际上共对原字符串进行了3次替换操作。这3次替换操作分别如下。

1．第1次替换操作对应的代码如下：

```cobol
        INSPECT   TEST-STRING
              REPLACING  FIRST  'B'  BY  'C'  AFTER  INITIAL  'A'.
```

此次操作将原字符串中第一个字符'A'后出现的首个字符'B'替换成了字符'C'。本次替换前和替换后的字符串分别为：

```text
        B2.C-AB3H/DE            //替换前的字符串
        B2.C-AC3H/DE            //替换后的字符串
```

2．第2次替换操作对应的代码如下：

```cobol
        INSPECT   TEST-STRING
              REPLACING  CHARACTERS  BY  '0'  BEFORE  INITIAL  '.'.
```

此次操作将原字符串中小数点前面的所有字符替换为字符'0'。其中此处的原字符为第一次替换后所生成的新字符串。本次替换前和替换后的字符串分别如下所示：

```text
        B2.C-AC3H/DE            //替换前的字符串
        00.C-AC3H/DE            //替换后的字符串
```

3．第3次替换操作对应的代码如下：

```cobol
        INSPECT   TEST-STRING
               CONVERTING
                  'ABCDEFGHI'   TO
                  '123456789'
                   AFTER  INITIAL '-'
                   BEFORE INITIAL '/'.
```

此次操作将原字符串里中画线和反斜杠之间的所有字母字符替换成了相应的数字字符。其中此处的原字符串为第二次替换后所生成的新字符串。本次替换前和替换后的字符串分别如下所示：

```text
        00.C-AC3H/DE            //替换前的字符串
        00.C-1338/DE            //替换后的字符串
```

该段代码显示了字符串替换的综合应用。同前面讲过的3种常用的字符串替换方式相比，此处共有以下3点扩展内容：

- BEFORE INITIAL和AFTER INITIAL。这两个选项用以指定字符串所替换的范围。BEFORE INITIAL后面的字符对应原字符串中用以替换部分的首字符。AFTER INITIAL<span id="text00008.html_pg72"></span> 后面的字符对应原字符串中用以替换部分的末尾字符。
- CHARACTERS。泛指全体字符，而非特定的某一个字符。此种表示方式通常结合BEFORE INITIAL或AFTER INITIAL使用。
- CONVERTING。用于同时指定多个字符的替换内容。该选项相当于多个REPLACING BY语句的综合。

<a id="text00008.html_hh2-62"></a>

## 4.5　字符串转换

讲完字符的替换，我们现在开始讲解不变换字符的内容只是进行格式的转换方法。本节将主要介绍两种常用的转换方式。其中一种是对于由字母组成的字符串中字母大小写的转换方式。另一种则是将由数字组成的字符串转换为具体数值。

<a id="text00008.html_hh3-63"></a>

### 4.5.1　字符串中字母大小写的转换

对于由字母组成的字符串，通常需要对该字符串里面的字母进行大小写转换。字符串中字母大小写的转换主要是通过库函数FUNCTIONG语句实现的。其关键之处是在该语句后加上LOWER-CASE或者UPPER-CASE选项。下面这段代码使用LOWER-CASE选项，将字符串中的字母全部转换为小写格式，代码如下：

```cobol
    …
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01     SOURCE-STR           PIC    X(5).
    01     NEW-STR               PIC   X(5).
    *
    PROCEDURE   DIVISION.
           MOVE  'AB-CDE'  TO  SOURCE-STR.
           DISPLAY  SOURCE-STR.
           DISPLAY  FUNCTION  LOWER-CASE(SOURCE-STR).
           MOVE  'Ab-Cde'  TO   SOURCE-STR.
           DISPLAY  SOURCE-STR.
           DISPLAY  FUNCTION  LOWER-CASE(SOURCE-STR).
           MOVE  FUNCTION  LOWER-CASE(SOURCE-STR) TO NEW-STR.
           DISPLAY  NEW-STR.
           DISPLAY  SOURCE-STR.
             STOP RUN.
```

该段代码执行后，将有以下输出信息：

```text
    AB-CDE
    ab-cde
    Ab-Cde
    ab-cde
    ab-cde
    Ab-Cde
```

通过该段代码，说明了如何使用LOWER-CASE将字符串中的字母转换为小写形式。同时，<span id="text00008.html_pg73"></span> 对应原程序的输出结果，关于LOWER-CASE的使用还有以下几点需要注意：

- LOWER-CASE只将字符串当中的大写字母变为小写，其他不变。
- LOWER-CASE只是临时转换，不做存储，如果要存储，必须要用MOVE语句进行传送保存。

与LOWER-CASE对应，UPPER-CASE是将字符串中的字母转换为对应的大写形式。下面这段代码综合应用了LOWER-CASE和UPPER-CASE进行字符串转换：

```cobol
    …
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01     SOURCE-STR           PIC    X(10).
    01     NEW-STR               PIC   X(5).
    *
    PROCEDURE   DIVISION.
         MOVE  'String  Convert!'  TO  SOURCE-STR.
         DISPLAY  SOURCE-STR.
         DISPLAY  FUNCTION  LOWER-CASE (SOURCE-STR).
         DISPLAY  SOURCE-STR.
         DISPLAY  FUNCTION  UPPER-CASE (SOURCE-STR).
         MOVE  FUNCTION  LOWER-CASE (SOURCE-STR) TO NEW-STR.
         DISPLAY  NEW-STR.
         DISPLAY  SOURCE-STR.
           STOP RUN.
```

该段代码执行后，将有以下输出信息：

```cobol
    String Convert!
    string convert!
    String Convert!
    STRING CONVERT!
    string convert!
    String Convert!
```

<a id="text00008.html_hh3-64"></a>

### 4.5.2　将字符串转换为具体数值

将字符串转为数值是一个很重要的转换方式，转换之后就能同其他的普通数值一样，参与实际的计算。实际当中我们经常会用到这种转换。转换的方式同样也是用库函数，此处是通过在FUNCTION语句后面加上NUMVAL或者NUMVAL-C实现的。下面先介绍NUMVAL的用法，代码如下：

```cobol
    …
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01     SOURCE-STR-1          PIC    X(10).
    01     SOURCE-STR-2          PIC    X(10).
    01     RESULT                PIC    S99V99.
    01     RESULT-DPL            PIC    $$$.99.
    *
```

<span id="text00008.html_pg74"></span>  

```cobol


    PROCEDURE   DIVISION.
         MOVE  '-10.50'  TO  SOURCE-STR-1.
         MOVE  '12.80'  TO  SOURCE-STR-2.
         COMPUTE  RESULT =
                        FUNCTION NUMVAL (SOURCE-STR-1)
                     +  FUNCTION NUMVAL (SOURCE-STR-2).
         MOVE  RESULT TO RESULT-DPL.
         DISPLAY 'RESULT:',RESULT-DPL.
           STOP RUN.
```

该段代码执行后，将有如下输出信息：

```text
    RESULT:  $2.30
```

对于该段程序，有以下几点需要注意：

- SOURCE-STR-1变量中所对应的内容'-10.50'是一个字符串，而非具体数值。该字符串若不转换为具体数值，是不能参与算术运算的。
- SOURCE-STR-2变量中所对应的内容'12.80'同样也是一个字符串，而非具体数值。
- FUNCTION NUMVAL语句将以上两个变量中的字符串转换为具体数值，并将这两个具体数值相加后将结果存入RESULT变量中。RESULT变量被定义为一个Signed Numbers符号类型数据，保存的是具体数值。
- 程序最后将RESULT变量中的具体数值MOVE到RESULT-DPL变量中以用于输出。RESULT-DPL变量被定义为一个Numeric Edited Fields格式输出类型。因此，这里相当于又将具体数值转换回成了字符串。

对应于NUMVAL选项，下面代码使用NUMVAL-C进行字符串转换：

```cobol
    …
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01     SOURCE-STR-1          PIC    X(10).
    01     SOURCE-STR-2          PIC    X(10).
    01     RESULT                PIC    S9(5)V99.
    01     RESULT-DPL            PIC    $$$,$$$.99.
    *
    PROCEDURE   DIVISION.
         MOVE  '12,000.50'  TO  SOURCE-STR-1.
         MOVE  '$100.50DB'  TO  SOURCE-STR-2.
         COMPUTE  RESULT =
                        FUNCTION NUMVAL-C (SOURCE-STR-1)
                     +  FUNCTION NUMVAL-C (SOURCE-STR-2).
         MOVE  RESULT TO RESULT-DPL.
         DISPLAY 'RESULT:',RESULT-DPL.
           STOP RUN.
```

该段代码执行后，将有如下输出信息：

```text
    RESULT:  $11,900.00
```

实际上，NUMVAL-C相当于是NUMVAL的扩展。当原始字符串出现以下情况时，必须使用<span id="text00008.html_pg75"></span> NUMVAL-C选项：

- 原始字符串中有货币流通符号＄。
- 原始字符串中有分隔符逗号。

**注意：** *无论哪种数字转换函数，都可以出现正负号，转换之后也不变。但是根据规定，转换之后的数据长度不能超过18位。*

以上说明了如何将字符串转换为实际数值并参与算术运算。下面再简单介绍一下当需要从键盘输入具体数值时，如何使输入方式更加方便。假设输入数值被保存的变量为INPUT-DATA，该变量定义如下：

```cobol
    01  INPUT-DATA       PIC  S999V99.
```

令该变量中的数值通过键盘输入的语句如下：

```cobol
    ACCEPT  INPUT-DATA  FROM CONSOLE
```

此时，用户需要在键盘上输入的数据必须严格按照INPUT-DATA定义的格式来进行。例如，当用户需要输入2.50和-100.00这两个数值时，输入方式必须分别为：

```text
     +002.50
     -100.00
```

当使用将字符串转换为具体数值的方式时，代码可做如下更改：

```cobol
    01  INPUT-STR         PIC  X(10).
    01  INPUT-DATA        PIC  S999V99.
    …
        ACCEPT  INPUT-STR  FROM  CONSOLE.
        COMPUTE  INPUT-DATA = FUNCTION NUMVAL (INPUT-STR).
```

则对应如上代码，当用户需要输入数值2.50和-100.00时，只用按照如下方式输入便可：

```cobol
      2.50
     -100
```

这里实际上是先定义一个INPUT-STR变量，并将输入的数据作为字符串保存到该变量中。然后，通过NUMVAL将其转换为具体数值。并且，该数值的组织方式与INPUT-DATA定义方式一致。最后，将其存入到INPUT-DATA变量中。

总之，将字符串转换为具体数值的最大用处是可以使字符串中的数字参与算术运算。其次，用户不必关心字符串转换成具体数值后的格式。系统将自动根据保存数值的变量所定义的格式进行相应的转换，以此方便用户操作。

<a id="text00008.html_hh2-65"></a>

## 4.6　子字符串的概念及应用

子字符串相当于原字符串的一个子集，也就是原字符串中的一部分内容。定义子字符串时，通常需要指定两个参数：一个为原字符串的位置；另一个为长度。以下代码从组成日期的一段字符串中提取年、月、日3个子字符串并进行输出。该例子在前面使用UNSTRING语句拆分字符串中曾讲到过，但不同的是此处是通过提取子字符串的方式实现的，而不是字符串拆分。代码如下：

<span id="text00008.html_pg76"></span>

```cobol
    …
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01     DATE            PIC    X(10).
    01     YEAR            PIC    X(4).
    01     MONTH           PIC    XX.
    01     DAY             PIC    XX.
    *
    PROCEDURE   DIVISION.
         MOVE  '2008/08/15'  TO  DATE.
         MOVE   DATE  (1:4) TO YEAR.
         MOVE   DATE  (6:2) TO MONTH.
         MOVE   DATE  (9:2) TO DAY.
         DISPLAY  'DATE:', DATE.
         DISPLAY  'YEAR:', YEAR.
         DISPLAY  'MONTH:', MONTH.
         DISPLAY  'DAY:', DAY.
           STOP RUN.
```

以上代码的运行结果为：

```text
     DATE: 2008/08/15
     YEAR:2008
     MONTH:08
     DAY:15
```

本例中原字符串为'2008/08/15'，并且该字符串保存在变量DATE中。基于此原字符串，程序中共用到了3个相应的子字符串，分别介绍如下：

- DATE (1:4）子字符串。该子字符串括号中的第一个参数1指定了这条子字符串在原字符串中的起始位置，第二个参数4指定了该子字符串的长度。根据以上定义，这条子字符串为'2008'。该子字符串最后通过MOVE语句保存到了变量YEAR中。
- DATE (6:2）子字符串。该子字符串括号中的第一个参数6指定了这条子字符串在原字符串中的起始位置，第二个参数2指定了该子字符串的长度。根据以上定义，这条子字符串为'08'。该子字符串最后通过MOVE语句保存到了变量MONTH中。
- DATE (9:2）子字符串。该子字符串括号中的第一个参数9指定了这条子字符串在原字符串中的起始位置，第二个参数2指定了该子字符串的长度。根据以上定义，这条子字符串为'15'。该子字符串最后通过MOVE语句保存到了变量DAY中。

当不对子字符串的长度进行指定时，该子字符串将为从起始位置直到原字符串末尾的一串字符。以下代码说明了这一点。（注意，在COBOL中起始位置是从第一位开始的。）

```cobol
    …
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01     SOURCE-STR-1      PIC    X(10).
    01     SOURCE-STR-2      PIC    X(14).
    01     SUB-STR-1          PIC    X(4).
    01     SUB-STR-2          PIC    X(8).
```

<span id="text00008.html_pg77"></span>  

```cobol


    *
    PROCEDURE   DIVISION.
         MOVE  '123456ABCD'  TO  SOURCE-STR-1.
         MOVE  '123456ABCDEFGH'  TO  SOURCE-STR-2.
         MOVE   SOURCE-STR-1  (7:) TO SUB-STR-1.
         MOVE   SOURCE-STR-2  (7:) TO SUB-STR-2.
         DISPLAY  'SOURCE STR-1:', SOURCE-STR-1.
         DISPLAY  'SUB STR-1:', SUB-STR-1.
         DISPLAY  'SOURCE STR-2:', SOURCE-STR-2.
         DISPLAY  'SUB STR-2:', SUB-STR-2.
           STOP RUN.
```

以上代码的运行结果如下：

```text
    SOURCE STR-1: 123456ABCD
    SUN STR-1: ABCD
    SOURCE STR-2: 123456ABCDEFGH
    SUN STR-2: ABCDEFGH
```

本例中子字符串是通过SOURCE-STR (7:）指定的。此处括号中缺省了第二个参数，即没有指定该子字符串的具体长度。因此，子字符串是从原字符串中的第7个字符开始的，直到原字符串末尾的一串字符。对于不同的原字符串，通过此种方式形成的子字符串将有着不同的长度。

最后，以上用于指定起始位置与长度的参数，我们同样也能用变量来代替。下面这段代码结合前面学习过的INSPECT语句统计出前缀字符的长度，并保存到变量I中。然后再通过变量I分别指定子字符串的两个参数形成两个新的字符串。最终通过字符串合并将前缀字符变成了后缀字符。代码如下：

```cobol
    …
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
     01   SOURCE-STR    PIC  X(10).
     01   SUB-STR-1       PIC  X(10).
     01   SUB-STR-2       PIC  X(10).
     01   I                 PIC  9.
     01   NEW-STR        PIC  X(10).
    *
    PROCEDURE   DIVISION.
          MOVE  '0000AB1234'  TO  SOURCE-STR.
          MOVE  ZERO  TO I.
          INSPECT  SOURCE-STR
               TALLYING  I  FOR  LEADING '0'.
          MOVE  SOURCE ( I+1:) TO SUB-STR-1.
          MOVE  SOURCE ( 1:I)  TO SUB-STR-2.
          STRING
                SUB-STR-1  DELIMITED  BY SPACE
                SUB-STR-2  DELIMITED  BY SPACE
                INTO  NEW-STR.
          DISPLAY 'SOURCE:', SOURCE-STR.
          DISPLAY 'NEW:    ',NEW-STR.
          STOP RUN.
```

<span id="text00008.html_pg78"></span>

程序执行后，将有以下输出结果：

```text
    SOURCE: 0000AB1234
    NEW:     AB12340000
```

<a id="text00008.html_hh2-66"></a>

## 4.7　通过MAX和MIN得到最大和最小字符串

字符的大小是根据其在机器内部的编号顺序决定的。在通常的计算机中，采用的是ASCII编码。在大型机中，则采用的是EBCDIC编码。通常字符在这两种编码中的顺序大小是相似的。

比较字符串的大小通常是使用库函数FUNCTION语句，并结合MAX和MIN选项实现的。下面代码通过MAX和MIN对两个字符串进行了比较：

```cobol
    …
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01       STR-1     PIC    X(5).
     01      STR-2     PIC    X(5).
    01       MAX-STR    PIC    X(5).
     01      MIN-STR    PIC    X(5).
    *
    PROCEDURE   DIVISION.
          MOVE  'JASON'  TO  STR-1.
          MOVE  'SIMON'  TO  STR-2.
          MOVE   FUNCTION  MAX ( STR-1  STR-2)  TO MAX-STR.
          MOVE   FUNCTION  MIN ( STR-1  STR-2)   TO MIN-STR.
          DISPLAY  'MAX STR:', MAX-STR.
          DISPLAY  'MIN STR:', MIN-STR.
            STOP RUN.
```

该段代码的运行结果如下：

```text
    MAX STR: JASON
    MIN STR: SIMON
```

以上是对两个字符串进行比较，其中一个字符串为'JASON' ，另一个为'SIMON'。当将这两个字符串进行比较时，遵循的顺序是从左至右依次对组成字符串的单个字符进行比较。对于这两个字符串而言，也就是最先将'JASON'中的'J'与'SIMON'中的'S'进行比较。由于按照字母表顺序，'J'是排在'S'前面的，因此'J'大于'S'。到此，比较就结束了。最后得出字符串'JASON'是大于字符串'SIMON'的。

同样，利用MAX和MIN还可以对多个字符串进行比较。下面代码对3个字符串进行了比较，并求取其中的最值：

```cobol
    …
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01     STR-1      PIC    X(10).
     01     STR-2     PIC    X(10).
    01      STR-3     PIC    X(10).
    01      MAX-STR    PIC    X(10).
     01     MIN-STR    PIC    X(10).
    *
    PROCEDURE   DIVISION.
          MOVE  'ROBIN'    TO  STR-1.
          MOVE  'ROBERT'  TO  STR-2.
          MOVE  'ROB'  TO  STR-3.
          MOVE   FUNCTION  MAX ( STR-1  STR-2   STR-3)  TO MAX-STR.
          MOVE   FUNCTION  MIN ( STR-1   STR-2   STR-3)  TO MIN-STR.
          DISPLAY  'MAX STR:', MAX-STR.
          DISPLAY  'MIN STR:', MIN-STR.
            STOP RUN.
```

该段代码的运行结果如下所示：

```text
    MAX STR: ROBIN
    MIN STR: ROB
```

需要注意的是，在程序中当对字符串'ROBIN'和'ROBERT'比较时，一共比较了4个字符。由于这两个字符串的前3个字符都为'ROB' ，因此需要继续往后面比较才能比出大小。当比较到两个字符串的第4个字符时，由于'I'是大于'E'的，因此'ROBIN'较大。此外，根据字符编码顺序，字母字符是大于空格字符的。因此，'ROBERT'是大于'ROB'的。最后，得出以上3个字符串中'ROBIN'最大，'ROB'最小。

最后需要补充的一点是，这里的函数不只能计算字符的最值，同时也能计算数值的最值。即通过MAX和MIN还可统计出数值数据中的最值。以下代码对3个数值数据进行比较，并输出其中的最大和最小值：

```cobol
    …
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01     NUM-1     PIC    9(3).
    01     NUM-2     PIC    9(3).
    01     NUM-3     PIC    9(3).
    01     MAX-NUM      PIC    9(3).
    01     MIN-NUM      PIC    9(3).
    *
    PROCEDURE   DIVISION.
          MOVE  123    TO  NUM-1.
          MOVE    4  TO    NUM-2.
          MOVE  567  TO  NUM-3.
          MOVE   FUNCTION  MAX ( NUM-1  NUM-2   NUM-3)  TO MAX-NUM.
          MOVE   FUNCTION  MIN ( NUM-1   NUM-2   NUM-3)  TO MIN-NUM.
          DISPLAY  'MAX NUM:', MAX-NUM.
          DISPLAY  'MIN NUM:', MIN-NUM.
            STOP RUN.
```

该段代码的运行结果如下：

<span id="text00008.html_pg80"></span>

```text
    MAX NUM: 567
    MIN NUM: 4
```

<a id="text00008.html_hh2-67"></a>

## 4.8　求取字符串的长度

使用FUNCTION LENGTH或者LENGTH OF语句可得到字符串的长度。这两种方式得到的结果是相同的。但FUNCTION LENGTH语句仅当相应的算术表达式允许的情况下方能使用。而LENGTH OF则要灵活得多。LENGTH OF不仅可用在一些内部功能的整型参数变量中，也可用在CALL语句的参数中。

此外，以上两种方式不仅可以得到字符串的长度，也可得到数值数据的位数长度。实际上，这里是将数值数据作为一个字符串来看待的，只计算其占据的存储空间大小。

下面这段代码分别使用了FUNCTION LENGTH语句和LENGTH OF语句得到字符串及数值数据的长度。可以看出，两种方式得到的最终结果是一致的。代码如下：

```cobol
    …
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01     SOURCE-STR     PIC    X(10).
    01     SOURCE-NUM     PIC    9(10).
    01     LEN-1             PIC    99.
    01     LEN-2             PIC    99.
    *
    PROCEDURE   DIVISION.
          MOVE   'ABC'    TO  SOURCE-STR.
          MOVE    123     TO  SOURCE-NUM.
          COMPUTE  LEN-1  =  FUNCTION  LENGTH (SOURCE-STR).
          COMPUTE  LEN-2  =  FUNCTION  LENGTH (SOURCE-NUM).
          DISPLAY  'STR BY FUNCTION LENGTH:', LEN-1.
          DISPLAY  'STR BY LENGTH OF:', LENGTH OF SOURCE-STR.
          DISPLAY  'NUM BY FUNCTION LENGTH:', LEN-2.
          DISPLAY  'NUM BY LENGTH OF:', LENGTH OF SOURCE-NUM.
            STOP RUN.
```

该段代码的运行结果如下所示：

```text
    STR BY FUNCTION LENGTH: 10
    STR BY LENGTH OF:10
    NUM BY FUNCTION LENGTH:3
    NUM BY LENGTH OF:3
```

需要注意的是，此处是通过MOVE语句将字符串'ABC'传送到变量SOURCE-STR的。SOURCE-STR变量最初被定义为10个字符长度。因此，复制后该变量中前3个字符为'ABC' ，后面7个字符为空格。该变量仍然为10个字符长度。这里可以知道其长度我们在变量定义的时候已经划分好了。

而对于变量SOURCE-NUM而言，将数据123复制到其中后，该数值数据只占用最后3个存储单元。因此，SOURCE-NUM的长度为3。

<span id="text00008.html_pg81"></span>

下面例子和子字符串一节中的最后一个例子类似，也是将前缀字符转换为后缀字符。不过此处通过计算原字符串的长度，指定了SUB-STR-1子字符串的第二个参数数值。代码如下：

```cobol
    …
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
     01   SOURCE-STR      PIC  X(10).
     01   SUB-STR-1       PIC  X(10).
     01   SUB-STR-2       PIC  X(10).
     01   I              PIC  9.
     01   NEW-STR         PIC  X(10).
    *
    PROCEDURE   DIVISION.
          MOVE  '0000AB1234'  TO  SOURCE-STR.
          MOVE  ZERO  TO I.
          INSPECT  SOURCE-STR
               TALLYING  I  FOR  LEADING '0'.
          MOVE  SOURCE ( I+1: LENGTH OF SOURCE-STR - I )
                 TO SUB-STR-1.       /*此处通过原字符串长度指定了子字符串第二个参数数值*/
          MOVE  SOURCE ( 1:I)  TO SUB-STR-2.
          STRING
               SUB-STR-1  DELIMITED  BY SPACE
               SUB-STR-2  DELIMITED  BY SPACE
               INTO  NEW-STR.
          DISPLAY 'SOURCE:', SOURCE-STR.
          DISPLAY 'NEW:    ',NEW-STR.
            STOP RUN.
```

程序执行后，将有以下输出结果：

```text
    SOURCE: 0000AB1234
    NEW:    AB12340000
```

字符串长度的计算有时还会涉及求取字符串最大长度和最小长度。下面这段代码直接求得了两个字符串中较大字符串的长度：

```cobol
    …
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01     STR-1     PIC    X(10).
    01     STR-2     PIC    X(5).
    01     LEN      PIC    99.
    *
    PROCEDURE   DIVISION.
          MOVE  'A'    TO  STR-1.
          MOVE  'B'    TO  STR-2.
          COMPUTE  LEN = FUNCTION  LENGTH ( FUNCTION MAX (STR-1 STR-2) ).
          DISPLAY  'MAX ITEM'S LENGTH:', LEN.
            STOP RUN.
```

该段代码的运行结果如下：

```text
    MAX ITEM'S LENGTH: 5
```

<span id="text00008.html_pg82"></span>

<a id="text00008.html_hh2-68"></a>

## 4.9　小结

本章主要讲解COBOL中字符串的概念及用法，如如何进行字符串拆分与合并，如何进行字符串的转换、比较等。学习本章大家还需要了解一些库函数的用法，这些内容在实际的开发中都会使用到。

<a id="text00008.html_hh3-69"></a>

### 习题

1．字符的替换方式有哪几种，每种是如何实现的？

2．字符串的库函数大体是怎么处理字符串的？

3．写一个小程序，将以上字符串的处理都包含进去。

</div>

<span id="text00009.html"></span>

<a id="text00009.html_chapter"></a>

<div class="chapter">

# 第5章　数据的运算

本章主要介绍COBOL开发中常用的一些基本运算。我们知道，在所有的程序处理中，都少不了数值运算。主要包括三大类型的基本运算：算术运算、关系运算和逻辑运算。本章将依次讲解这三种运算。学习本章，关键要能够将所讲解的各种运算在实际中进行灵活的运用。

<a id="text00009.html_hh2-70"></a>

## 5.1　算术运算

当使用COBOL处理各种数值型数据时，基本上都会涉及最基本的四则运算。此外，对算术运算的结果进行处理将会贯穿于各种算术运算的始终。

<a id="text00009.html_hh3-71"></a>

### 5.1.1　四舍五入运算ROUNDED

在讲解具体的算术运算之前，有必要先了解一下对运算结果进行处理的方式。其中使用ROUNDED选项对运算结果进行四舍五入是最常用的处理方式。这种处理方式在后面讲解各种具体的算术运算的实例中会经常用到。

注意，使用ROUNDED选项得到的运算结果通常是整数。下面例子说明了ROUNDED选项的实际用法：

```cobol
    …
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01     NUM1              PIC    99V9.
    01     NUM2              PIC    99V9.
    01     REAL-RESULT        PIC    99V9.
    01     REAL-DISPLAY       PIC    99.9.
    01     RESULT             PIC     99.
    *
    PROCEDURE   DIVISION.
         MOVE    12.3    TO  NUM1.
         MOVE    45.6    TO  NUM2.
         ADD  NUM1  TO  NUM2
              GIVING  REAL-RESULT.
         MOVE  REAL-RESULT  TO  REAL-DISPLAY.
         DISPLAY  'REAL  RESULT: ', REAL-DISPLAY.
         ADD   NUM1  TO  NUM2
              GINVING  RESULT.
         DISPLAY  'RESULT WITHOUT ROUNDED: ', RESULT.
         ADD   NUM1  TO  NUM2
            GINVING  RESULT  ROUNDED.       /*此处使用 ROUNDED 选项对运算结果进行舍入*/
         DISPLAY  'RESULT WITH ROUNDED: ', RESULT.
           STOP RUN.
```

以上代码运行后，将有如下输出结果：

```text
    REAL  RESULT: 57.9
    RESULT WITHOUT ROUNDED:57
    RESULT WITH ROUNDED: 58
```

由此可见，使用ROUNDED选项后，对运算结果第1位小数进行了四舍五入操作。在以上运算中，两数据相加的原始结果为57.9。如果在运算中没有加上ROUNDED选项，则结果数据将被截断。根据保存结果的变量RESULT的定义，截取原始数据小数点前两位数字，因此结果显示为57。当在运算中加上ROUNDED选项后，将对57.9进行四舍五入处理。由于9是大于5的，因此最终结果为58。

<a id="text00009.html_hh3-72"></a>

### 5.1.2　溢出错误ON SIZE ERROR

当结果数据长度超过保存结果数据的变量所定义的长度时，称为运算结果溢出。当运算结果溢出时，可以使用ON SIZE ERROR选项进行报错，并执行相应处理过程。

下面这段代码进行相加运算后，得到的结果数据长度超出了保存结果的变量所定义的长度。因此，运算结果溢出了。当运算结果溢出时，在屏幕上输出相应提示信息。代码如下：

```cobol
    …
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01     NUM1            PIC    99.
    01     NUM2            PIC    99.
    01     REAL-RESULT      PIC   999.
    01     RESULT           PIC    99.
    01     OVER-FLOW-FLAG  PIC    X  VALUE 'N'.
    *
    PROCEDURE   DIVISION.
         MOVE    56    TO  NUM1.
         MOVE    78    TO  NUM2.
         ADD  NUM1  TO  NUM2
              GIVING  REAL-RESULT.
         DISPLAY  'REAL  RESULT: ', REAL-RESULT.
         ADD   NUM1  TO  NUM2
           GINVING  RESULT
                 ON SIZE ERROR   /*此处使用 ON SIZE ERROR 选项，当结果溢出时进行以下处理*/
                 DISPLAY  'OVER FLOW!'
                 PERFORM  OVER-FLOW-ROUTINE.
         IF  OVER-FLOW-FLAG = 'N'
             DISPLAY 'CORRECT RESULT:', RESULT
         END-IF.
         STOP RUN.
    OVER-FLOW-ROUTINE.
         MOVE 'Y' TO OVER-FLOW-FLAG.
         DISPLAY 'TRUNCATED  RESULT: ',RESULT.
```

以上代码运行后，将有如下输出结果：

```text
    REAL  RESULT: 134
    OVER FLOW!
    TRUNCATED  RESULT: 34
```

本例中结果数据为134，占3个字符长度，而保存结果的变量RESULT被定义为只占两个字符长度。因此，结果数据将溢出，RESULT只能保存实际结果的后两为数字，即34。此外，当不使用ON SIZE ERROR选项时，结果数据仍然将溢出。只是此时不会报错，只能进行截断处理。

这两种对运算结果的处理方式区别如下：

- ROUNDED选项对结果进行四舍五入处理，针对的是小数点右边的小数部分。
- ON SIZE ERROR选项判断结果是否溢出，并在溢出时进行相应处理。其针对的是小数点左边的整数部分。

<a id="text00009.html_hh3-73"></a>

### 5.1.3　算术加运算ADD

前面两小节讲解了对运算结果进行处理的两种常用方式。从本小节开始，将依此讲解COBOL中常用的算术运算，包括常用的加减乘除四则运算以及乘方运算。最后，将讲解基于以上各种运算的复合算术运算。

本小节主要讲解算术加运算。在COBOL中进行算术加运算，通常有两种方式：一种是直接通过运算符号“＋”进行算术加运算；另一种则是通过ADD语句完成。本节只介绍如何通过ADD语句实现算术加运算。

下面这段代码将NUM1中的数值加到NUM2中，并将结果保存在NUM2中。此时，运算结果将覆盖NUM2中原来的数值，而NUM1中数值不变。代码如下：

```cobol
    …
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01     NUM1              PIC    9.
     01     NUM2              PIC    9.
    *
    PROCEDURE   DIVISION.
         MOVE    2    TO  NUM1.
         MOVE    3    TO  NUM2.
         DISPLAY 'NUM1 BEFORE ADD: ',NUM1.
         DISPLAY 'NUM2 BEFORE ADD: ',NUM2.
         ADD  NUM1  TO  NUM2
               ON SEZE ERROR
               DISPLAY  'OVER FLOW!'
         END-ADD.
         DISPLAY 'NUM1 AFTER ADD: ',NUM1.
         DISPLAY 'NUM2 AFTER ADD: ',NUM2.
            STOP RUN.
```

<span id="text00009.html_pg86"></span>

以上代码运行后，将有如下输出结果：

```text
    NUM1 BEFORE ADD:2
    NUM2 BEFORE ADD:3
    NUM1 AFTER ADD:2
    NUM2 AFTER ADD:5
```

上面NUM1中的数据为2，NUM2中的数据为3。两数相加后，结果为5，并且结果5保存在NUM2中，覆盖了其原来的数据3。而NUM1中的数据2在运算后是不变的。

以上进行的是两个数的算术加运算，实际上，这种方式也可用于多个数的算术加运算。下面代码实现了3个数的相加运算：

```cobol
    …
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01     NUM1              PIC    9  VALUE 2.
    01     NUM2              PIC    9  VALUE 3.
    01     NUM3              PIC    9  VALUE 4.
    *
    PROCEDURE   DIVISION.
         DISPLAY 'NUM1: ',NUM1.
         DISPLAY 'NUM2: ',NUM2.
         DISPLAY 'NUM3: ',NUM3.
         ADD  NUM1  NUM2  TO  NUM3.
               ON SEZE ERROR
               DISPLAY  'OVER FLOW!'
         END-ADD.
         DISPLAY 'TOTAL: ',NUM3.
         DISPLAY 'NUM3 AFTER ADD: ',NUM3.
            STOP RUN.
```

以上代码运行后，将有如下输出结果：

```text
    NUM1: 2
    NUM2: 3
    NUM3: 4
    TOTAL: 9
    NUM3 AFTER ADD: 9
```

上面讲解的实际上是ADD语句的其中一种使用方式。ADD语句还有另一种使用方式，就是配合GIVING子句来使用。在这种使用方式中，运算结果并不会覆盖用来相加的某一数值，而是另外保存在一个新的变量中。此外，通常也可省略掉ADD语句的结束标志END-ADD，而直接使用句点表示该语句的结束。下面代码使用了ADD…GIVING语句，并省略掉了END-ADD，代码如下：

```cobol
    …
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01     NUM1              PIC    9  VALUE 2.
    01     NUM2              PIC    9  VALUE 3.
    01     NUM3              PIC    9  VALUE 4.
    01     TOTAL             PIC    9.
    *
    PROCEDURE   DIVISION.
         ADD  NUM1  NUM2  TO  NUM3.
               GIVING  TOTAL .
         DISPLAY 'NUM1: ',NUM1.
         DISPLAY 'NUM2: ',NUM2.
         DISPLAY 'NUM3: ',NUM3.
         DISPLAY 'TOTAL: ',TOTAL .
         DISPLAY 'NUM3 AFTER ADD: ',NUM3.
           STOP RUN.
```

以上代码运行后，将有如下输出结果。这里大家可以想想，GIVING起到一个什么样的作用？

```text
    NUM1: 2
    NUM2: 3
    NUM3: 4
    TOTAL: 9
    NUM3 AFTER ADD: 4
```

<a id="text00009.html_hh3-74"></a>

### 5.1.4　算术减运算SUBTRACT

当需要进行算术减运算时，通常也可以直接使用运算符号“－”或者使用SUBTRACT语句完成。本小节只介绍SUBTRACT语句。这里可以跟ADD的用法做个对比。

同ADD语句类似，SUBTRACT语句也有两种使用方式：其中一种是将结果覆盖到最后一个运算数中；另一种是将结果保存到一个新的变量中。下面先介绍第一种方式。以下这段代码将NUM3中的数据同时减去NUM1和NUM2中的数据。该段代码使用的便是SUBTRACT语句的第一种方式，即将结果保存到NUM3中，并覆盖其原始数据。代码如下：

```cobol
    …
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01     NUM1              PIC    9  VALUE 2.
    01     NUM2              PIC    9  VALUE 3.
    01     NUM3              PIC    9  VALUE 9.
    01     TOTAL             PIC    9.
    *
    PROCEDURE   DIVISION.
         SUBTRACT  NUM1  NUM2  FROM  NUM3.
         END-SUBTRACT.
         DISPLAY 'NUM1: ',NUM1.
         DISPLAY 'NUM2: ',NUM2.
         DISPLAY 'NUM3: ',NUM3.
         DISPLAY 'RESULT: ',NUM3.
         DISPLAY 'NUM3 AFTER SUBTRACT: ',NUM3.
          STOP RUN.
```

以上代码运行后，将有如下输出结果：

```text
    NUM1: 2
    NUM2: 3
    NUM3: 9
    RESULT: 4
    NUM3 AFTER SUBTRACT: 4
```

<span id="text00009.html_pg88"></span>

下面这段代码同样进行算术减运算。被减数为NUM3，减数为NUM2和NUM1。不过，这里使用了SUBTRACT的第二种方式，即将运算结果保存到新变量RESULT中。同时，这里使用了浮点数的运算，故使用ROUNDED选项，代码如下：

```cobol
    …
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01     NUM1              PIC    9V9    VALUE 2.1.
    01     NUM2              PIC    9V9    VALUE 3.2.
    01     NUM3              PIC    9V9    VALUE 9.8.
    01     RESULT            PIC    9.
    01     NUM3-PRT          PIC    9.9.
    *
    PROCEDURE   DIVISION.
         MOVE NUM3 TO NUM3-PRT.
         DISPLAY 'NUM3 BEFORE SUBTRACT: ',NUM3-PRT.
         SUBTRACT  NUM1  NUM2  FROM  NUM3
              GIVING RESULT
              ROUNDED.
         DISPLAY 'RESULT: ',RESULT.
         MOVE NUM3 TO NUM3-PRT.
         DISPLAY 'NUM3 AFTER SUBTRACT: ',NUM3-PRT.
           STOP RUN.
```

以上代码运行后，将有如下输出结果：

```text
    NUM3 BEFORE SUBTRACT: 9.8
    RESULT: 5
    NUM3 AFTER SUBTRACT: 9.8
```

<a id="text00009.html_hh3-75"></a>

### 5.1.5　算术乘运算MULTIPLY

MULTIPLY语句和运算符号“＊”都可用于实现算术乘运算，本小节主要讲解MULTIPLY语句。该语句的使用方式同前面讲过的ADD语句和SUBTRACT语句基本上类似。下面先介绍该语句的第一种使用方式，即将运算结果覆盖到最后一个运算数上。实现该方式的示例代码如下：

```cobol
    …
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01     NUM1              PIC    9.
     01     NUM2              PIC    9.
    *
    PROCEDURE   DIVISION.
         MOVE    2    TO  NUM1.
         MOVE    3    TO  NUM2.
         DISPLAY 'NUM1 BEFORE MULTIPLY: ',NUM1.
         DISPLAY 'NUM2 BEFORE MULTIPLY: ',NUM2.
         MULTIPLY  NUM1  BY  NUM2
                  ON SEZE ERROR
                  DISPLAY  'OVER FLOW!'
         END-MULTIPLY.
         DISPLAY 'NUM1 AFTER MULTIPLY: ',NUM1.
         DISPLAY 'NUM2 AFTER MULTIPLY: ',NUM2.
            STOP RUN.
```

以上代码运行后，将有如下输出结果：

```text
    NUM1 BEFORE MULTIPLY:2
    NUM2 BEFORE MULTIPLY:3
    NUM1 AFTER MULTIPLY:2
    NUM2 AFTER MULTIPLY:6
```

大家可以看到，基本上所有的运算结果都是放在后面的变量当中。当使用MULTIPLY语句的第二种方式时，运算结果保存的位置就要清楚多了，其保存位置为GIVING子句后指明的变量。下面代码说明了这一点：

```cobol
    …
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01     NUM1              PIC    9.
    01     NUM2              PIC    9.
    01     RESULT            PIC    9.
    *
    PROCEDURE   DIVISION.
         MOVE    2    TO  NUM1.
         MOVE    3    TO  NUM2.
         MULTIPLY  NUM1  BY   NUM2  TO
               GIVING  RESULT.
         DISPLAY 'NUM1: ',NUM1.
         DISPLAY 'NUM2: ',NUM2.
         DISPLAY 'RESULT: ',RESULT.
         DISPLAY 'NUM2 AFTER MULTIPLY: ',NUM2.
           STOP RUN.
```

以上代码运行后，将有如下输出结果：

```text
    NUM1: 2
    NUM2: 3
    REUSLT: 6
    NUM2 AFTER MULTIPLY: 3
```

<a id="text00009.html_hh3-76"></a>

### 5.1.6　算术除运算DIVIDE

本小节讲解基本四则运算中的最后一种运算，即算术除运算。算术除运算同样可分别由直接运算符号“／”或者DIVIDE语句完成。关于使用直接运算符号进行算术运算的方式，将统一放在下一小节复合算术运算中讲解。本小节只讲解如何通过DIVIDE语句进行算术除运算。

<span id="text00009.html_pg90"></span>

同前面所讲解的3种用于基本算术运算的语句一样，DIVIDE语句也有两种使用方式，分别为包含GIVING子句的使用方式和不包含GIVING子句的使用方式。下面这段代码使用了DIVIDE语句的第一种方式，代码如下：

```cobol
    …
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01     NUM1              PIC    99.
    01     NUM2              PIC    9.
    *
    PROCEDURE   DIVISION.
         MOVE     8    TO  NUM1.
         MOVE    20    TO  NUM2.
         DISPLAY 'NUM1 BEFORE DIVIDE: ',NUM1.
         DISPLAY 'NUM2 BEFORE DIVIDE: ',NUM2.
         DIVIDE   NUM1  INTO  NUM2
         END-DIVIDE.
         DISPLAY 'NUM1 AFTER DIVIDE: ',NUM1.
         DISPLAY 'NUM2 AFTER DIVIDE: ',NUM2.
           STOP RUN.
```

以上代码运行后，将有如下输出结果：

```text
    NUM1 BEFORE DIVIDE: 8
    NUM2 BEFORE DIVIDE: 20
    NUM1 AFTER MULTIPLY:8
    NUM2 AFTER MULTIPLY:2
```

通过运行结果可以看到，使用这种方式的DIVIDE语句得到的运算结果仍然保存在第2个操作数中。第1个操作数内容仍然是不变的。实际上所有用于四则运算的语句，当不含GIVING子句时，其运算结果通常都保存在最后一个操作数中。当包含GIVING子句时，运算结果由GIVING子句后所指定的变量保存。

注意，以上例子中用20除以8，将得到一个小数，其数值为2.5。此处仅仅保留了实际结果中的整数部分，而将小数部分直接截断了。由于除法操作常常会出现结果为小数的情况，因此在实际应用中常常包含ROUNDED选项。当结合ROUNDED选项进行该算术除运算时，将得到不同的结果。代码如下：

```cobol
    …
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01     NUM1              PIC    99.
     01     NUM2              PIC    9.
    *
    PROCEDURE   DIVISION.
         MOVE     8    TO  NUM1.
         MOVE    20    TO  NUM2.
         DISPLAY 'NUM1 BEFORE DIVIDE: ',NUM1.
         DISPLAY 'NUM2 BEFORE DIVIDE: ',NUM2.
         DIVIDE   NUM1  INTO  NUM2
              ROUNDED
         END-DIVIDE.
         DISPLAY 'NUM1 AFTER DIVIDE: ',NUM1.
         DISPLAY 'NUM2 AFTER DIVIDE: ',NUM2.
           STOP RUN.
```

以上代码运行后，将有如下输出结果：

```text
    NUM1 BEFORE DIVIDE: 8
    NUM2 BEFORE DIVIDE: 20
    NUM1 AFTER MULTIPLY:8
    NUM2 AFTER MULTIPLY:3
```

当要求运算结果必须为整数时，对于除不尽的情况，将使用余数来表示。但以上这种DIVIDE的使用方式是得不到算术除运算所产生的余数的。此时，可以通过GIVING和REMAINDER选项分别得到其商和余数。示例代码如下：

```cobol
    …
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01     NUM1              PIC    99.
    01     NUM2              PIC    9.
    01     QUOT              PIC    9.
    01     REMAIND          PIC    9.
    *
    PROCEDURE   DIVISION.
         MOVE     3    TO  NUM1.
         MOVE    10    TO  NUM2.
         DIVIDE   NUM2  BY  NUM1  GIVING  QUOT
             REMAINDER  REMAIND
         END-DIVIDE.
         DISPLAY 'THE QUOTIENT IS: ',QUOT.
         DISPLAY 'THE REMAINDER IS: ',REMAIND.
           STOP RUN.
```

以上代码运行后，将有如下输出结果：

```text
    THE QUOTIEN IS: 3
    THE REMAINDER IS: 1
```

该段代码计算10除以3，并将得到的商保存在变量QUOT中，得到的余数保存在变量REMAIND中。此外，注意，这里使用的是DIVIDE…BY…表达形式。因此，此处是将DIVIDE语句中的第1个操作数作为被除数，第2个作为除数。而前面例子中所使用的DIVIDE…INTO…的表达形式则不同。该形式下是将DIVIDE语句中的第1个操作数作为除数，而第2个作为被除数。

最后还需注意的是，在DIVIDE语句中，ROUNDED和REMAINDER选项是不可同时出现的。否则，若通过ROUNDED将结果的小数部分进行舍入操作了，又如何能通过REMAINDER得到余数呢？这在逻辑上行不通。

小结：在简单的四则运算中，大家总结一下，有没有GIVING，有什么区别？

<span id="text00009.html_pg92"></span>

<a id="text00009.html_hh3-77"></a>

### 5.1.7　乘方运算COMPUTE

在COMPUTE语句中，主要是通过算术表达式进行算术运算的。算术表达式中除可包含前面所讲的基本四则运算的运算符外，还可包含乘方的运算符。本小节将主要讲解乘方运算。

在COBOL中，乘方运算符由两个连续的乘法运算符组成，即“\*＊”。其中乘方符号左边的数为进行乘方运算的底数，乘方符号右边的数为该底数的幂。下面这段代码计算5的3次方，并将结果保存在变量RESULT中：

```cobol
    …
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01     NUM1              PIC    9.
     01     NUM2              PIC    9.
     01     RESULT            PIC    999.
    *
    PROCEDURE   DIVISION.
         MOVE    5    TO  NUM1.
         MOVE    3    TO  NUM2.
         DISPLAY 'NUM1: ',NUM1.
         DISPLAY 'NUM2: ',NUM2.
         COMPUTE   RESULT = NUM1  **  NUM2
               ON SEZE ERROR
               DISPLAY  'OVER FLOW!'
         END-COMPUTE.
         DISPLAY 'RESULT: ',RESULT.
           STOP RUN.
```

以上代码运行后，将有如下输出结果：

```text
    NUM1: 5
    NUM2: 3
    RESULT: 125
```

<a id="text00009.html_hh3-78"></a>

### 5.1.8　复合算术运算COMPUTE

通过上一小节中的例子可看到，COMPUTE语句是直接通过算术表达式进行算术运算的。COMPUTE语句中通常要包含一个等号。在这里可以跟数学当中的方程式做比较，其中等号左边的变量用于保存运算结果，等号右边则为任意的算术表达式。在COMPUTE语句中，通常允许包含下面几种参量。

- 常用运算符号
- 数字直接数
- 保存数值数据的变量
- 括号

此外，在算术表达式中需要用空格将各操作数和运算符相隔开。但是，在括号及其所包含的内容之间则通常是不应该有空格的。这些地方大家一定要注意。关于这一点说明如下：

```cobol
    COMPUTE  A  =  (B  +  C  +  D  +   E)  /  4
                   ↑               ↑
```

操作数和运算符间都用空格隔开　括号与所包含的内容之间不应有空格

<span id="text00009.html_pg93"></span>

实际上，通过COMPUTE语句进行的复合算术运算就是由前面所讲的各种基本运算组成的。复合算术运算既可以包含1个基本运算，也可以由多个基本运算组成。下面这段代码通过COMPUTE语句进行了各种复合算术运算：

```cobol
    …
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01     NUM1              PIC    9.
    01     NUM2              PIC    9.
    01     NUM3              PIC    9.
    01     RESULT            PIC    99.
    *
    PROCEDURE   DIVISION.
         MOVE    2    TO  NUM1.
         MOVE    3    TO  NUM2.
         MOVE    5    TO  NUM3.
         COMPUTE   RESULT = NUM2  +  NUM3
         END-COMPUTE.
         DISPLAY 'RESULT-1: ',RESULT.
         COMPUTE   RESULT = (NUM3  -  NUM1)  *  NUM2
         END-COMPUTE.
         DISPLAY 'RESULT-2: ',RESULT.
         COMPUTE   RESULT = NUM1  **  NUM2  +  NUM3  *  2
         END-COMPUTE.
         DISPLAY 'RESULT-3: ',RESULT.
         COMPUTE   RESULT = (1  +  2)  *  3  -  4
         END-COMPUTE.
         DISPLAY 'RESULT-4: ',RESULT.
         COMPUTE   RESULT = NUM1 + ( 3  +  2  -  NUM3)  *  NUM2  /  5 - 2
         END-COMPUTE.
         DISPLAY 'RESULT-5: ',RESULT.
           STOP RUN.
```

以上代码运行后，将有如下输出结果：

```text
    RESULT1: 8
    RESULT2: 9
    RESULT3: 18
    RESULT4: 5
    RESULT5: 0
```

通过以上代码，你应该对使用COMPUTE语句有了一个整体的认识。在此基础上，下面关键需要了解复合算术运算中各个运算的运算顺序。关于运算顺序，有下面两条基本原则：

- 括号内的先运算，括号外的后运算。
- 当运算符优先级相同时，从左到右顺次进行运算。

其中各运算符的优先级从高到低依此为：

- 乘方运算符：\*\*

<span id="text00009.html_pg94"></span>

- 乘除运算符：＊和/
- 加减运算符：+和–

当进行复合算术运算时，首先根据第1条基本原则，先算括号内的，再算括号外的。其后，再根据各运算符优先级的高低，先算优先级高的运算，后算优先级低的运算。对应实际运算，也就是先算乘方，再算乘除，最后算加减。最后，当优先级相同时，如乘和除运算、连续的乘运算等，则依照第2条基本原则，从左到右顺次运算。这个跟数学中的公式一样，大家记住。

通过下面两段代码对比可看出，在复合算术运算中，若运算顺序不一致，则结果往往也不一致。其中第一段代码如下：

```cobol
    …
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01     NUM1              PIC    9.
    01     NUM2              PIC    9.
    01     RESULT            PIC    99.
    *
    PROCEDURE   DIVISION.
         MOVE    6    TO  NUM1.
         MOVE    3    TO  NUM2.
         COMPUTE   RESULT = NUM1  +  NUM2  /  3
         END-COMPUTE.
         DISPLAY 'RESULT: ',RESULT.
           STOP RUN.
```

以上代码运行后，将有如下输出结果：

```text
    RESULT: 7
```

在该段代码中，根据运算符优先级高低，先进行除法运算。此处即先将NUM2中的3除以直接数3，得到1。然后，再进行加法运算，将NUM1中的6和除法运算得到的1相加，得到最终结果为7。

第二段代码将使用和第一段代码相同的操作数和运算符，只是运算顺序不同。此时，将会得到不同的运算结果。该段代码如下：

```cobol
    …
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01     NUM1              PIC    9.
    01     NUM2              PIC    9.
    01     RESULT            PIC    99.
    *
    PROCEDURE   DIVISION.
         MOVE    6    TO  NUM1.
         MOVE    3    TO  NUM2.
         COMPUTE   RESULT = (NUM1  +  NUM2)  /  3
         END-COMPUTE.
         DISPLAY 'RESULT: ',RESULT.
           STOP RUN.
```

<span id="text00009.html_pg95"></span>

以上代码运行后，将有如下输出结果：

```text
    RESULT: 3
```

在该段代码中，根据先算括号里的运算，再算括号外的运算的原则，将首先进行加法运算。此时将NUM1中的6和NUM2中的3相加，得到9。然后再算括号外的运算，即除法运算。此时将前面相加的结果9除以直接数3，得到最终结果为3。这和前面得到的结果7是不同的。

最后需补充的一点是，COMPUTE语句的结束标识符END-COMPUTE是在COBOL-85版本中推出的。在COBOL的前一个版本COBOL-74中是没有这一标识符的，该版本中直接使用句点表示该语句的结束。当然，由于COBOL是向上兼容的，因此在COBOL-85版本中，同样也可以使用句点表示该语句的结束。现在的编译版本中一般很少出现END-COMPUTE。

<a id="text00009.html_hh3-79"></a>

### 5.1.9　统计算术运算COMPUTE

这一小节主要介绍统计算术运算，主要有三种，分别为计算总和、计算中位数和计算平均数。统计算术运算只能通过COMPUTE语句实现。并且，这也是COBOL-85版本所推出的新功能，只能在COBOL-85版本中使用。三种统计算术运算的基本格式分别如下。

- 计算总和：COMPUTE sum-name = FUCTION SUM (name1 name2 name3 …)。
- 计算中位数：COMPUTE middle-name = FUCTION MEDIAN (name1 name2 name3 …)。
- 计算平均数：COMPUTE average-name = FUCTION MEAN (name1 name2 name3 …)。

下面分别结合3个实例，具体说明这三种统计算术运算在实际中是如何应用的。其实还是使用COBOL当中的库函数。

#### 1．计算总和

下面这段代码分别使用复合算术运算的方式和统计算术运算的方式计算一串数字的总和。可以看到，这两种方式得到的结果是一致的，但后者是将求和功能进行了集成。代码如下：

```cobol
    …
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01     NUM1              PIC    9.
    01     NUM2              PIC    9.
    01     NUM3              PIC    9.
    01     TOTAL-1          PIC    99.
    01     TOTAL-2          PIC    99.
    *
    PROCEDURE   DIVISION.
         MOVE    5    TO  NUM1.
         MOVE    6    TO  NUM2.
         MOVE    7    TO  NUM3.
         COMPUTE   RESULT-1  =  (NUM1  +  NUM2  +  NUM3)
         END-COMPUTE.
         COMPUTE   RESULT-2  =  FUNCTION  SUM  (NUM1  NUM2  NUM3).
         DISPLAY 'TOTAL BY COMPLEX ARITHMETIC: '  TOTAL-1.
         DISPLAY 'TOTAL BY FUNCTION ARITHMETIC: '  TOTAL-2.
           STOP RUN.
```

<span id="text00009.html_pg96"></span>

以上代码运行后，将有如下输出结果：

```text
    TOTAL BY COMPLEX ARITHMETIC: 18
    TOTAL BY FUNCTION ARITHMETIC: 18
```

#### 2．计算中位数

所谓中位数，就是一列数值数据中数值的大小正好位于中间的数。下面这段代码通过统计算术运算求取出了5个数值数据中其中位数的大小：

```cobol
    …
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01     NUM1              PIC    9   VALUE     4.
    01     NUM2              PIC    9   VALUE     7.
    01     NUM3              PIC   99   VALUE    12.
    01     NUM4              PIC    9   VALUE     8.
    01     NUM5              PIC  999   VALUE   402.
    01     MIDDLE-NUM        PIC   99   VALUE    53.
    *
    PROCEDURE   DIVISION.
         COMPUTE   MIDDLE-NUM  =  FUNCTION  MEDIAN
                                      (NUM1  NUM2  NUM3  NUM4  NUM5).
         DISPLAY 'MIDDLE NUM: '  MIDDLE-NUM.
           STOP RUN.
```

以上代码运行后，将有如下输出结果：

```text
    MIDDLE NUM: 8
```

#### 3．计算平均数

下面这段代码分别使用复合算术运算的方式和统计算术运算的方式计算一串数字的平均数。这两种方式得到的结果是一致的，但后者将功能进行了集成，更为简便。代码如下：

```cobol
    …
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01     NUM1              PIC     9.
    01     NUM2              PIC     9.
    01     NUM3              PIC     9.
    01     AVG-1             PIC    99.
    01     AVG-2             PIC    99.
    *
    PROCEDURE   DIVISION.
         MOVE    2    TO  NUM1.
         MOVE    3    TO  NUM2.
         MOVE    7    TO  NUM3.
         COMPUTE   AVG-1  =  (NUM1  +  NUM2  +  NUM3)  /  3
         END-COMPUTE.
         COMPUTE   AVG-2  =  FUNCTION  MEAN  (NUM1  NUM2  NUM3).
         DISPLAY 'AVG BY COMPLEX ARITHMETIC: '  AVG-1.
         DISPLAY 'AVG BY FUNCTION ARITHMETIC: '  AVG-2.
           STOP RUN.
```

<span id="text00009.html_pg97"></span>

以上代码运行后，将有如下输出结果：

```text
    AVG BY COMPLEX ARITHMETIC: 4
    AVG BY FUNCTION ARITHMETIC: 4
```

最后需注意的一点是，以上3种统计算术运算方式常用于对COBOL中的表进行操作。当对表进行操作时，还要加上ALL选项。详细情况将在关于COBOL中的表一章中进行讲解。

<a id="text00009.html_hh2-80"></a>

## 5.2　关系运算

关系运算主要用于对两个操作数间大小的关系进行比较。关系运算的运算结果只有两种，要么为真，要么为假。在一些流程的判断当中，往往会使用到这些关系运算。关系运算中的关系主要有以下几种：

- =，运算语句为EQUAL TO，简写为EQ，对应等于关系。
- \>，运算语句为GREATER THAN，简写为GT，对应大于关系。
- \<，运算语句为LESS THAN，简写为LT，对应小于关系。
- \>=，运算语句为GREATER THAN OR EQUAL TO，简写为GE，对应大于或等于关系。
- \<=，运算语句为LESS THAN OR EQUAL TO，简写为LE，对应小于或等于关系。

可以看到，以上5种关系实际上是建立在3种关系的基础之上的。这3种关系分别为等于、大于和小于。其他2种关系是对以上3种关系的扩展。

下面这段代码依次进行了各种关系运算。通过该段示例代码，你可以看到关系运算在实际中通常的使用方式：

```cobol
    …
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01     NUM1              PIC     9.
    01     NUM2              PIC     9.
    01     NUM3              PIC     9.
    01     CHR1              PIC     X  VALUE  'A'.
    01     CHR2              PIC     X  VALUE  'B'.
    *
    PROCEDURE   DIVISION.
         MOVE    2    TO  NUM1.
         MOVE    3    TO  NUM2.
         MOVE    5    TO  NUM3.
         IF  NUM1 = NUM2
             DISPLAY '1-TRUE'
         ELSE
             DISPLAY '1-FALSE'
             END-IF.
         IF  NUM1 + NUM2 > NUM3
             DISPLAY '2-TRUE'
           ELSE
               DISPLAY '2-FALSE'
```

<span id="text00009.html_pg98"></span>  

```cobol


           END-IF.
           IF  CHR1  <  CHR2
               DISPLAY '3-TRUE'
           ELSE
               DISPLAY '3-FALSE'
           END-IF.
         IF  NUM1 >= NUM3 – NUM2
             DISPLAY '4-TRUE'
          ELSE
           DISPLAY '4-FALSE'
          END-IF.
          IF  NUM1 * NUM2  <=  NUM3 - NUM1
              DISPLAY '5-TRUE'
          ELSE
           DISPLAY '5-FALSE'
          END-IF.
           STOP RUN.
```

以上代码运行后，将有如下输出结果：

```cobol
    1-FALSE
    2-FALSE
    3-TRUE
    4-TRUE
    5-FALSE
```

由该段代码，可以看到关系运算包含有以下3个特点：

- 关系运算中的等号“＝”表示判断两个操作数是否相等。这点和使用COMPUTE语句进行的算术运算是不同的。在算术运算中，等号为赋值操作；而在关系运算中，等号为判断比较操作。这一点一定要牢记。
- 关系运算中运算符左右两边的两个操作数可以为算术运算表达式。如上面代码中以下几条关系运算的操作数就包含了算术运算表达式。

```text
        NUM1 + NUM2 > NUM3
        NUM1 >= NUM3 – NUM2
        NUM1 * NUM2  <=  NUM3 - NUM1
```

- 关系运算除可对数值数据进行比较外，也可以对字母及字符串进行比较。字母及字符串的大小由字符编码顺序决定。普通计算机的字符编码为ASCII码，大型机上通常为EBCDIC编码。上面代码中的以下这条关系运算就是对两个包含字母的变量进行比较。

```text
        CHR1  <  CHR2
```

但需要注意的是，关系运算只能将同类型的数据进行比较，而不能将字母与数值进行比较。例如，下面这条关系运算就是错误的：

```text
    CHR1  <  NUM2
```

此外，关系运算通常还可在其前面加上NOT，表示对原关系的取反。加上NOT后的运算符所表示的关系如下：

<span id="text00009.html_pg99"></span>

- NOT =，表示不等于
- NOT\>，表示不大于
- NOT\< ，表示不小于

在\>＝前加上NOT以及在\<=前加上NOT实际上分别就是\<和\>所表示的关系。

<a id="text00009.html_hh2-81"></a>

## 5.3　逻辑运算

逻辑运算是建立在多个关系运算的基础之上的，并且其也常用于流程控制中的条件判断。逻辑运算分为3种类型，分别为逻辑与、逻辑或和逻辑非。本节将依次对这3种类型的逻辑运算进行讲解，并在此基础上重点讲解复合逻辑运算。最后，关于逻辑运算表达式的常用省略方式也是值得注意的。

<a id="text00009.html_hh3-82"></a>

### 5.3.1　逻辑与运算

在COBOL中，逻辑与运算是通过逻辑运算符“AND”表示的。下面这段代码使用了逻辑与运算，并且当结果为真时输出“TRUE”，当结果为假时输出“FALSE”：

```cobol
    …
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01     DATA1              PIC     99.
    01     DATA2              PIC     XX.
    *
    PROCEDURE   DIVISION.
           MOVE    10    TO  DATA1.
           MOVE    'AA'   TO  DATA2.
           IF DATA1 = 10  AND  DATA2 = 'AA'
              DISPLAY 'TRUE'
           ELSE
              DISPLAY 'FALSE'
           END-IF.
             STOP RUN.
```

以上代码运行后，将有如下输出结果：

```text
    TRUE
```

实际上，逻辑与运算是通过比较多个用于条件判断的关系运算的结果而得出的最终运算结果。下面这段代码里的逻辑与运算中有3个关系运算，并且其中有一个关系运算的结果为假。通过和上一段代码比较，可以看出逻辑与运算的特点。代码如下：

```cobol
    …
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01     DATA1              PIC     99.
    01     DATA2              PIC     XX.
    01     DATA3              PIC      9.
    *
```

<span id="text00009.html_pg100"></span>  

```cobol


    PROCEDURE   DIVISION.
           MOVE    10    TO  DATA1.
           MOVE    'AA'   TO  DATA2.
           MOVE     8    TO  DATA3.
           IF DATA1 = 8  AND  DATA2 = 'AA'  AND DATA3 < 10
              DISPLAY 'TRUE'
           ELSE
              DISPLAY 'FALSE'
           END-IF.
             STOP RUN.
```

以上代码运行后，将有如下输出结果：

```text
    FALSE
```

在该段代码的逻辑与运算中，第一个关系运算“DATA1=8”的结果就为假。由于逻辑与运算中只要其中有一个关系运算的结果为假，则整个运算结果就为假。因此，此时不必再去考虑后面两个关系运算（虽然后两个结果都为真），而直接得出运算结果为假。其实这就是多个复合条件的组合。

<a id="text00009.html_hh3-83"></a>

### 5.3.2　逻辑或运算

逻辑或运算的运算符为“OR”。和逻辑与运算不同的是，逻辑或运算只要其中有一个关系运算的结果为真，最终结果就为真。下面这段代码说明了逻辑或运算的特点：

```cobol
    …
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01     DATA1              PIC     99.
    01     DATA2              PIC     XX.
    01     DATA3              PIC      9.
    *
    PROCEDURE   DIVISION.
           MOVE    10    TO  DATA1.
           MOVE    'AA'   TO  DATA2.
           MOVE     8    TO  DATA3.
           IF DATA1 = 8  OR  DATA2 = 'AA'  OR  DATA3 < 10
              DISPLAY 'TRUE'
           ELSE
              DISPLAY 'FALSE'
           END-IF.
             STOP RUN.
```

以上代码运行后，将有如下输出结果：

```text
    TRUE
```

在该段代码的逻辑或运算中，第一个关系运算“DATA1=8”为假，此时继续进行后面的关系运算。第二个关系运算“DATA2='AA'”为真。由于逻辑或运算中只要有一个关系运算结果为真，则最终结果就为真。因此，此时不必再去理会第三个关系运算，而直接得出其最终结果为真。用OR的情况只需要满足任何一个条件就可以。

<span id="text00009.html_pg101"></span>

<a id="text00009.html_hh3-84"></a>

### 5.3.3　逻辑非运算

逻辑非运算的运算符为“NOT”。逻辑非运算和前面两种逻辑运算有所不同，该运算中并不包含多个关系运算语句。逻辑非运算实际上就是对逻辑结果求反值。下面这段代码说明了逻辑非运算的特点：

```cobol
    …
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01     DATA1              PIC     99.
    *
    PROCEDURE   DIVISION.
           MOVE    10    TO  DATA1.
           IF DATA1 = 8
              DISPLAY 'BEFORE  ''NOT''  IS  TRUE'
           ELSE
              DISPLAY 'BEFORE  ''NOT''  IS  FALSE'
           END-IF.
           IF DATA1 NOT = 8
              DISPLAY 'AFTER  ''NOT''  IS  TRUE'
           ELSE
              DISPLAY 'AFTER  ''NOT''  IS  FALSE'
           END-IF.
             STOP RUN.
```

以上代码运行后，将有如下输出结果：

```text
    BEFORE 'NOT' IS TRUE
    AFTER 'NOT' IS FALSE
```

<a id="text00009.html_hh3-85"></a>

### 5.3.4　复合逻辑运算

复合逻辑运算是逻辑运算中的重要内容。复合逻辑运算主要由多个基本逻辑运算所组成。学习复合逻辑运算，关键要掌握其包含的各个基本逻辑运算，以及其他一些常用运算的处理顺序。通常，复合逻辑运算包括基本逻辑运算在内，各项运算的处理顺序由先到后依次如下：

- 算术运算
- 关系运算
- 逻辑非运算
- 逻辑与运算（如果同时多个关系出现，则从左至右依次执行）。
- 逻辑或运算（如果同时多个关系出现，则从左至右依次执行）。

下面首先看一段示例代码，该代码中使用了复合逻辑运算。在给出其输出结果之后，再回头分析其复合逻辑运算是如何一步步执行的。代码如下：

```cobol
    …
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01     DATA1              PIC     XX  VALUE 'AA'.
    01     DATA2              PIC     XX  VALUE 'BB'.
```

<span id="text00009.html_pg102"></span>  

```cobol


    01     DATA3              PIC     XX  VALUE 'CC'.
    01     NUM1               PIC      99  VALUE 10.
    01     NUM2               PIC      99  VALUE 20.
    01     NUM3               PIC      99  VALUE 30.
    *
    PROCEDURE   DIVISION.
           IF  DATA1 NOT = DATA2  AND  NUM1 > NUM2  AND  (NUM1 + NUM2) = NUM3
              OR  DATA2  <=  DATA3
              DISPLAY 'THE RESULT IS TRUE'
           ELSE
              DISPLAY 'THE RESULT IS FALSE'
           END-IF.
             STOP RUN.
```

以上代码运行后，将有如下输出结果：

```text
    THE RESULT IS TRUE
```

该段代码中涉及的复合逻辑运算实际上可提取为以下这条运算表达式：

```cobol
    DATA1 NOT = DATA2  AND  NUM1 > NUM2  AND  (NUM1 + NUM2) = NUM3   OR  DATA2  <=
DATA3
```

为分析方便，首先将各变量名替换为其所包含的实际内容，则表达式如下：

```text
        'AA' NOT = 'BB'  AND  10 > 20  AND  (10 + 20) = 30   OR  'BB'  <=  'CC'
```

下面，根据复合逻辑运算中各运算的先后顺序，具体分析该复合逻辑运算表达式是如何执行的。

1．根据前面所讲的运算顺序，首先进行算术运算。该表达式中的算术运算只有一条，即算术加。执行完算术运算后表达式如下：

```text
        'AA' NOT = 'BB'  AND  10 > 20  AND  30 = 30   OR  'BB'  <=  'CC'
```

2．算术运算执行后，将执行关系运算。该表达式中的关系运算有三条，分别为大于、等于以及小于或等于。关系运算的结果要么为真，要么为假。此处不妨以符号“T”代表真，符号“F”代表假。则执行关系运算后表达式如下：

```text
        'AA' NOT = 'BB'  AND  F  AND  T   OR  T
```

此处需要注意的是，关于'BB'\<= 'CC'这条关系运算实际上是对字符串大小的比较。根据大型机的EBCDIC编码机制，字符B是小于字符C的。此处只要字符串BB小于或等于字符串CC便为真。因此，该条关系运算结果为真。

3．接下来再进行逻辑非运算。实际上，该表达式中的逻辑非运算是和关系运算等于结合在一起的。字符串AA和BB显然是不相同的，因此运算结果为真。此时，表达式将如下：

```text
        T  AND  F  AND  T   OR  T
```

4．其后进行逻辑与运算。以上表达式中有两条连续的逻辑与运算，因此此处将从左至右依次执行。根据逻辑与运算的运算特点，执行完第一条运算后的表达式如下：

```text
        F       AND  T   OR  T
```

执行完第二条逻辑与运算后，表达式如下：

```text
        F        OR  T
```

<span id="text00009.html_pg103"></span>

5．最后，执行逻辑或运算。以上表达式中仅包含一条逻辑或运算。根据逻辑或运算的运算特点，最终得到的整个复合逻辑运算的结果如下：

```text
                 T
```

此外，也可在复合逻辑运算表达式中加上括号。根据通常运算先算括号内的，再算括号外的顺序，括号可以改变和控制复合逻辑运算的运算顺序。通过使用括号，往往能使运算顺序更加清晰。下面使用括号注明了上例中的复合逻辑运算表达式。此处使用的括号没有改变该表达式原本的运算顺序，因此得到的结果也是一致的。使用括号注明后的表达式如下：

```text
    (((DATA1 NOT = DATA2)  AND  (NUM1 > NUM2))  AND  ((NUM1 + NUM2) = NUM3))   OR
(DATA2  <=  DATA3)
```

这样，对应每层括号都为一独立的运算，其中只包含一个运算符。显然，注明后该运算表达式的结构将更加清晰。但需注意的是，若不清楚其原本的执行顺序，乱用括号往往会改变原本的顺序，并得到错误的结果。下面这则包含括号的表达式将得到和原表达式相反的结果：

```text
    (DATA1 NOT = DATA2)  AND  (NUM1 > NUM2)  AND  (((NUM1 + NUM2) = NUM3)   OR  (DATA2
<=  DATA3))
```

最后需要说明的一点是，复合逻辑运算通常用在流程控制中的条件判断里。在实际中，过于复杂的复合逻辑运算往往会造成结构混乱，难于理解和判断。此时，通常使用多层嵌套的IF语句来进行替代。关于IF语句，将在流程控制一章中进行更详细的讲解。

<a id="text00009.html_hh3-86"></a>

### 5.3.5　逻辑常用的省略方式

在逻辑运算表达式中，若前一个运算的操作数和后一个相同，则通常可省略后一个运算中的左操作数。此处所说的左操作数，即出现在运算符左边的操作数。此时，前一个运算的左操作数将暗含在后一个运算中。下面这段代码通过比较，说明了在逻辑运算表达式中具体是如何进行省略的。现在的代码为了标准化，很少有省略的情况发生。

```cobol
    …
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01     TEST-NUM          PIC      99.
    *
    PROCEDURE   DIVISION.
        MOVE  18  TO  TEST-NUM.
        IF  TEST-NUM > 8  AND  TEST-NUM < 10
            DISPLAY  'TRUE'
        ELSE
            DISPLAY  'FALSE'
        END-IF.
        IF  TEST-NUM > 8  AND  < 10               /*此处省略了第二个运算中的左操作数*/
             DISPLAY  'WITH OMITTED IDENTIFIER: TRUE'
        ELSE
            DISPLAY  'WITH OMITTED IDENTIFIER: FALSE'
        END-IF.
          STOP RUN.
```

<span id="text00009.html_pg104"></span>

以上代码运行后，将有如下输出结果：

```text
    TRUE
    WITH OMITTED NUM: TRUE
```

在该段代码中，逻辑与运算两边的两个关系运算中左操作数都为TEST-NUM，因此可以省略。省略后，该运算的性质及其得到的运算结果是不变的。

同时，当后一个运算中左操作数和前一个的相同，而且运算符也相同时，则连运算符也可省略。下面这段代码揭示了这一点：

```cobol
    …
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01     TEST-NUM          PIC      99.
    *
    PROCEDURE   DIVISION.
           MOVE  18  TO  TEST-NUM.
           IF  TEST-NUM = 8  OR  TEST-NUM = 10
         DISPLAY  'TRUE'
           ELSE
         DISPLAY  'FALSE'
           END-IF.
           IF  TEST-NUM = 8  OR  10         /*此处省略了第二个运算中的左操作数和运算符*/
                DISPLAY  'WITH OMITTED IDENTIFIER AND OPERATOR: TRUE'
           ELSE
                DISPLAY  'WITH OMITTED IDENTIFIER AND OPERATOR: FALSE'
           END-IF.
             STOP RUN.
```

以上代码运行后，将有如下输出结果：

```text
    FALSE
    WITH OMITTED IDENTIFIER AND OPERATOR: FALSE
```

最后需要注意的一点是，当省略后，前一个运算的逻辑非运算是不能暗含在后一个运算中的。例如，下面为一条含逻辑非运算的表达式，其中省略了前一个运算的左操作数：

```text
    TEST-NUM NOT = 8 OR = 10
```

对于以上省略后的表达式，初学者往往容易想当然地认为其对应的原始表达式为：

```text
    TEST-NUM NOT = 8 OR TEST-NUM NOT = 10      /*错误的*/
```

实际上，此处的逻辑非运算并不能暗含在第二个运算式中。因此，其真正对应的原始表达式应该为如下这条：

```text
    TEST-NUM NOT = 8 OR TEST-NUM = 10
```

<a id="text00009.html_hh2-87"></a>

## 5.4　小结

本章主要讲解了COBOL程序中涉及的基本运算，分别为算术运算、关系运算以及逻辑运算。

<span id="text00009.html_pg105"></span>

在算术运算中，我们通常需要注意数据溢出以及四舍五入的情况，本章对于这两种常用方式进行了讲解。其后，依次介绍了算术运算中常用的加减乘除四则运算。其中每种包括两种形式：一种为将运算结果保存在一个操作数中，另一种为将运算结果保存在一个新的变量中。

在介绍完基本的四则运算后，最后又分别介绍了使用COMPUTE语句进行的一些算术运算。其中依次为使用COMPUTE语句进行乘方运算、复合算术运算和统计算术运算。且还是使用库函数实现。在讲解完算术运算后，接下来讲解了关系运算。在关系运算中共分为5种关系比较，分别为等于、大于、小于、大于等于和小于等于。最后讲解了逻辑运算。逻辑运算是建立在多个关系运算的基础之上的。逻辑运算主要包括3种，分别为逻辑与运算、逻辑或运算和逻辑非运算。本章重点讲解了复合逻辑运算及其内部运算顺序。同时，在最后还简单介绍了一下逻辑运算表达式在实际编程中书写上的常用省略方式。

学习本章，需要在牢固掌握各种运算的基础上，能够对其进行灵活的应用。由于COBOL程序主要用于对大量数据进行处理，因此本章所讲内容在实际开发中会经常用到。

<a id="text00009.html_hh3-88"></a>

### 习题

1\. COMPUTE运算与几种关系运算有什么区别？

2．在进行逻辑运算时，要注意哪些方面？

</div>

<span id="text00010.html"></span>

<a id="text00010.html_chapter"></a>

<div class="chapter">

# 第6章　流程控制

本章主要介绍COBOL程序中常用的流程控制。程序中最基本的流程结构有3种，分别为顺序结构、选择结构和循环结构。本章将对这3种流程进行详细的讲解。学习本章不仅要学习COBOL语言是如何进行以上3种流程控制的，更要学习程序流程设计的思想。

<a id="text00010.html_hh2-89"></a>

## 6.1　顺序结构

顺序结构是3种流程结构中最基本的一种。顺序结构就是顺序依次执行程序中的每条语句。虽然通常按照人的常规思维，一般程序本该是如此执行的。但是还是有必要单独提出来讲一讲。下面这一段完整的顺序结构程序，根据4个季度的销售额得出全年的总销售额以及每个季度的平均销售额。其中每个季度的销售额由用户从键盘输入，并且输出结果需要包含标题。程序代码如下：

```cobol
    IDENTIFICATION   DIVISION.
    PROGRAM-ID      SEQUENTIAL-PROG.
    AUTHER           XXX.
    *
    ENVIRONMENT   DIVISION.
    *
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01     SALES-1            PIC  9(6)V9.
    01     SALES-2            PIC  9(6)V9.
    01     SALES-3            PIC  9(6)V9.
    01     SALES-4            PIC  9(6)V9.
    01     ANNUAL-TOTAL       PIC  9(7).
    01     ANNUAL-AVERAGE      PIC 9(6).
    01     TITLE               PIC X(50).
    *
    PROCEDURE   DIVISION.
    *
     DISPLAY-TITLE.
         MOVE '        ANNUAL SALES REPORT     '  TO TITLE.
         DISPLAY  TITLE.
    *
     GET-QUARTER-SALES.
```

<span id="text00010.html_pg107"></span>  

```cobol


         DISPLAY   'THE FIRST QUARTER SALES : '.
         ACCEPT   SALES-1.
         DISPLAY   'THE SECOND QUARTER SALES : '.
         ACCEPT   SALES-2.
         DISPLAY   'THE THIRD QUARTER SALES : '.
         ACCEPT   SALES-3.
         DISPLAY   'THE FOURTH QUARTER SALES : '.
         ACCEPT   SALES-4.
    *
    COMPUTER-ANNUAL-SALE.
         COMPUTE  ANNUAL-TOTAL  =  (SALES-1 + SALES-2 + SALES-3 + SALES-4)
                                        ROUNDED.
         COMPUTE  ANNUAL-AVERAGE = (SALES-1 + SALES-2 + SALES-3 + SALES-4)  /  4
                                        ROUNDED.
    *
     DISPLAY-RESULT.
         DISPLAY 'ANNUAL  TOTAL: '  ANNUAL-TOTAL.
         DISPLAY 'ANNUAL  AVERAGE: '  ANNUAL-AVERAGE.
           STOP  RUN.
```

该程序执行后，应该有如下输出结果：

```text
                  ANNUAL SALES REPORT
    THE FIRST QUARTER SALES :
    104784.5
    THE SECOND QUARTER SALES :
    124784.3
    THE THIRD QUARTER SALES :
    100986.6
    THE FOURTH QUARTER SALES :
    135476.8
    ANNUAL  TOTAL:  466033
    ANNUAL AVERAGE:  116508
```

<div class="kindle-cn-sidebar-right">

<img src="images/Image00027.jpg" style="width:100.0%" alt="image" />

图6.1　顺序结构示例程序流程图

</div>

该段示例程序中各个季度的销售额是由用户从键盘上直接输入的。以上结果显示的季度销售额为任意选取的4个数。

下面给出该程序的流程图，以便更好地理解程序流程中的顺序结构。该程序流程图如图6.1所示。

<a id="text00010.html_hh2-90"></a>

## 6.2　选择结构

选择结构相对顺序结构要复杂一些，其实它也是顺序结构的一种变化，只是在其中多了很多选择的关系，并不需要执行所有的代码。本节将分成几个小节来详细讲解该结构流程。在COBOL中，控制选择结构的语句主要为IF语句和EVALUATE语句。同时，ZERO和88层条件名也常用来简<span id="text00010.html_pg108"></span> 化选择结构的编码。本节将对以上内容分别进行讲解。

<a id="text00010.html_hh3-91"></a>

### 6.2.1　选择结构的基本流程

选择结构根据选择条件判断的结果而选择不同的语句进行执行。条件判断只有两种结果，要么为真，要么为假。因此，在选择结构中，对于某个主选择语句，只能有两条分支，其中一条可以缺省。同时，当某一分支语句作为一个新的主干语句时，又可以对应两条新的分支语句。此时便形成了嵌套选择结构。下面分别对这三种情况予以介绍。

#### 1．基本选择结构

下面直接给出基本选择结构的流程图。通过该流程图，可以更好理解选择结构的基本流程。流程图如图6.2所示。

<img src="images/Image00028.jpg" style="width:80.0%" alt="image" />

图6.2　基本选择结构的流程图

#### 2．一个分支语句为空语句的选择结构

下面直接给出一个分支语句为空语句的选择结构流程图。通过该流程图，可以更好地理解在其中一个分支语句为空语句的情况下，选择结构的流程，如图6.3所示。

<img src="images/Image00029.jpg" style="width:80.0%" alt="image" />

图6.3　一个分支语句为空语句时选择结构的流程图

<span id="text00010.html_pg109"></span>

#### 3．嵌套的选择结构

下面仍然直接给出一个嵌套选择结构的流程图。该嵌套选择结构含有两层嵌套。我们可以通过两层嵌套，推测到多层嵌套。通过该嵌套选择结构的流程图，可以更好地理解嵌套选择结构的流程。该流程图如图6.4所示。

<img src="images/Image00030.jpg" style="width:70.0%" alt="image" />

图6.4　嵌套选择结构的流程图

<a id="text00010.html_hh3-92"></a>

### 6.2.2　条件判断表达式

选择结构流程中具体选择哪一条分支执行是根据其中的条件判断得到的。因此，条件判断对于选择结构流程而言至关重要。实际上，在整个程序流程中，条件判断无处不在。不仅用于选择结构，也可以用于循环结构。

在程序流程图中，条件判断的内容按规定是写在菱形框内的，以区别于程序中其他通常的执行内容。然后条件判断只在选择结构和循环结构中出现。在顺序结构中，由于程序的所有语句都是顺序执行的，因此没有条件判断。

条件判断表达式主要由前面所讲的关系运算和逻辑运算组成。例如，下面这几条表达式就是几种常见的选择结构中的条件判断表达式：

```cobol
    IF  NUM > 10…
    IF  STR = '123'…
    IF  CHAR >= 'A'…
    IF  STR  IS  LESS THAN  '456'…
    IF  NUM1  IS  NOT = NUM2…
    IF  CHAR  IS  GREATER THAN OR EQUAL TO 'ABC'…
    …
```

<span id="text00010.html_pg110"></span>

以上各条件判断表达式后面的省略号表示完成该条件判断后，所执行的相关操作。可以看到，在选择结构中的条件判断表达式都是紧跟在IF后面的。并且，这些条件判断表达式实际上就是前面所讲的关系运算表达式和逻辑运算表达式。

对于以上表达式，为更清楚地指明条件，在表达式中加上了IS选项。实际上，加或者不加IS项在通常情况下是等价的。并且为方便起见，通常是不加IS项的。例如，下面这两条语句就是等价的，并且通常采用第2条语句：

```cobol
    IF  STR  IS  LESS THAN OR EQUAL TO '456'…
    IF  STR  <= '456'…
```

此外，需要再次强调的一点是，在条件判断表达式中，只能将同类型的数据进行比较。此处所说的同类型数据通常包含两类：一类是数值数据；另一类是字符型数据。不能将不同类型的数据进行比较，这不符合逻辑。例如，下面这几个条件判断表达式就是合法的：

```cobol
    IF  3 > 4…
    IF  NUM1 <= NUM2…
    IF  'AA' > 'BB'…
    IF  CHAR1 NOT = CHAR2…
    IF  STR1 > STR2…
    IF   CHAR < STR…
    IF  '123' = '456'…
```

而以下这几个条件判断表达式则是非法的：

```cobol
    IF  3 > 'A'…
    IF  NUM <= CHAR…
    IF  STR > NUM…
    IF  CHAR NOT = 2…
    IF  123 = '123'…
```

所以，在流程控制中，基本上是通过条件判断表达式来控制执行的流程的。

<a id="text00010.html_hh3-93"></a>

### 6.2.3　使用IF语句控制选择结构流程

在COBOL中对选择结构流程进行具体编码，通常是通过IF语句和EVALUATE语句实现的。本节将介绍如何使用IF语句来控制选择结构的流程。

使用IF语句来控制程序的流程，有两条分支语句以供执行。该程序对应的流程图如图6.5所示。

<img src="images/Image00031.jpg" style="width:60.0%" alt="image" />

图6.5　比较两个数大小的流程图

<span id="text00010.html_pg111"></span>

此处需要补充的一点是，在画选择结构的流程图时，通常是将条件判断结果为真的分支放在左边。这样做的原因是根据人从左到右的思维习惯，通常会先去看左边的分支语句。这只是个习惯写法而已。对应上面的流程图，下面这段代码使用IF语句实现了程序所要求的功能。代码如下：

```cobol
    …
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01     NUM1              PIC    9  VALUE 1.
    01     NUM2              PIC    9  VALUE 2..
    *
    PROCEDURE   DIVISION.
          IF  NUM1 >  NUM2
              DISPLAY  ' NUM1 GREATER THAN NUM2'
          ELSE
              DISPLAY  ' NUM1 LESS THAN NUM2'
          END-IF.
            STOP RUN.
```

以上代码运行后，将有如下输出结果：

```text
    NUM1 LESS THAN NUM2
```

下面再假设有一信息安全管理系统。当登录该系统时，需要判断管理员名称是否为“TOM”，以及密码是否为“1234”。若符合条件，则输出相应信息，并将该系统启动指示标志置为“ON”。否则不执行任何操作。则实现该功能的程序流程对应于一个分支语句为空语句的选择结构流程。该流程图如图6.6所示。

<img src="images/Image00032.jpg" style="width:70.0%" alt="image" />

图6.6　信息安全系统登录流程图

<span id="text00010.html_pg112"></span>

对应上面的流程图，下面这段代码使用IF语句实现了程序所要求的功能。代码如下：

```cobol
    …
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01     ADMIN             PIC   XXX.
    01     ADMIN-SOURCE     PIC   XXX  VALUE 'TOM'.
    01     PASSWORD         PIC   XXXX.
    01     PW-SOURCE        PIC   XXXX  VALUE '1234'.
    01     SYS-STATE-FLAG    PIC   X(5).
    *
    PROCEDURE   DIVISION.
            DISPLAY  'ENTER ADMIN NAME: '.
            ACCEPT  ADMIN.
            DISPLAY  'ENTER PASSWORD: '.
            ACCEPT  PASSWORD.
         IF  ADMIN = ADMIN-SOURCE AND PASSWORD = PW-SOURCE
            DISPLAY 'SYSTEM IS POWERED ON'
            MOVE 'ON' TO SYS-STATE-FLAG
        END-IF.
          STOP RUN.
```

以上代码运行后，将有如下输出结果：

```text
    ENTER ADMIN NAME:
    TOM
    ENTER PASSWORD:
    1234
    SYSTEM IS POWERED ON
```

其中管理员姓名“TOM”和密码“1234”是由用户从键盘上输入的。若输入其他姓名或密码，将不会执行任何操作。例如，当输入错误的密码后，将会有如下输出结果：

```text
    ENTER ADMIN NAME:
    TOM
    ENTER PASSWORD:
    4321
```

通过对比可以发现，对于基本的选择结构流程，使用IF语句进行控制的格式如下：

```cobol
    IF condition
      do something
    ELSE
      do something else
    END-IF.
```

对于一边分支语句为空语句的选择结构流程，使用IF语句进行控制的格式如下：

```cobol
    IF condition
      do something
    END-IF.
```

二者的区别在于，前一个IF语句中有ELSE项，而后一个IF语句中没有ELSE项。ELSE就<span id="text00010.html_pg113"></span> 是用来指定当不满足IF后所列条件时（即条件判断表达式结果为假），程序将如何执行。

此外，在IF语句的条件判断表达式后还可以加上THEN选项。加上THEN选项一般只是根据各人的编码习惯而来，不加THEN选项结果也是一样的。下面是加上THEN选项后的表示形式。现在一般为了维护代码的整合性，都要求加上THEN。

```cobol
    IF condition THEN
      do something
    ELSE
      do something else
    END-IF.
```

<a id="text00010.html_hh3-94"></a>

### 6.2.4　使用嵌套IF语句控制选择结构流程

当一条IF语句中执行的分支语句中也含有IF语句时，就形成了嵌套的IF语句。嵌套IF语句主要是为了控制嵌套的选择结构流程的。

如下为一个嵌套IF语句的结构：

<img src="images/Image00033.jpg" style="width:50.0%" alt="image" />

通过该结构可以看到，该嵌套IF语句共嵌套了3层。其中最里面一层为一个不含ELSE项的IF语句。外面两层都为含有ELSE项的标准IF语句。此处使用竖线将同一层的IF语句连接了起来，以利于观察其结构。

嵌套IF语句中存在多个IF、ELSE以及END-IF项，其相比单纯的IF语句，要复杂得多。对于嵌套IF语句，一定要特别注意以下几点：

- 在嵌套IF语句中，END-IF将和离其最近同时又没有其他END-IF配对的IF进行配对。
- 在嵌套IF语句中，ELSE将和离其最近同时又没有其他ELSE配对的IF进行配对。
- 现在的编程方式要求嵌套IF尽量不要超过3层。

在实际编程中，有人常常为了图方便，省略掉END-IF项不写。虽然此时程序也可正常执行，但在嵌套IF语句中省略掉END-IF项往往会改变程序原本的结构。此时，虽然不会有语法错误，但会出现逻辑错误。这些都需要一一对应的，千万不能缺。

例如，当省略掉以上示例嵌套IF语句中的END-IF时，其结构将变成如下所示：

<span id="text00010.html_pg114"></span>

<img src="images/Image00034.jpg" style="width:50.0%" alt="image" />

该结构的改变实际上是根据以下这条原则所来的。

“在嵌套IF语句中，ELSE将和离其最近同时又没有其他ELSE配对的IF进行配对。”

因此，在编程中书写IF语句时，特别是嵌套IF语句，最好应该在每条IF后面加上其对应的END-IF。在初学编程时，一定要养成良好的编程习惯。

下面举一个实例用以说明嵌套IF语句的用法。不妨设有一堆物品，数量为10。另外有两个背包，较大的背包最多可以装8个物品，较小的最多可以装3个物品。现要求如下：

- 首先用较大的背包来装所有的物品。若全部装下，则输出“COMPLETE”；否则，将该较大的背包装满，程序继续执行。
- 将剩下的物品用较小的背包来装。若全部装下，则输出“COMPLETE”；否则，说明物品用这两个背包装不完，输出“FAIL”。

根据以上要求，程序需要采用嵌套选择结构流程来完成，所对应的流程图如图6.7所示。

<img src="images/Image00035.jpg" style="width:70.0%" alt="image" />

图6.7　采用大小两个背包来装物品的流程图

<span id="text00010.html_pg115"></span>

对应该流程图，下面采用嵌套IF语句来具体实现其功能。代码如下：

```cobol
    …
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01     PACK-BIG        PIC   9 VALUE 8.
    01     PACK-SMALL     PIC   9 VALUE 3.
    01     ITEM-TOTAL      PIC  99 VALUE 10.
    01     ITEM-REST       PIC   9.
    *
    PROCEDURE   DIVISION.
         IF  ITEM-TOTAL  <=  PACK-BIG
             DISPLAY 'COMPLETE'
         ELSE
             SUBTRACT PACK-BIG FROM ITEM-TOTAL GIVING ITEM-REST
             IF  ITEM-REST  <=  PACK-SMALL
                 DISPLAY 'COMPLETE'
             ELSE
                 DISPLAY 'FAIL'
             END-IF
         END-IF.
           STOP RUN.
```

以上代码运行后，将有如下输出结果：

```text
    COMPLETE
```

由于较大背包容量为8，第一次将其装满后，物品还剩2个，继续用较小背包来装。由于较小背包容量为3，大于所剩物品数2，因此可以装满。故结果输出为“COMPLETE”。

此外需要说明的是，该段代码所实现的并不是所谓的“背包问题”。在“背包问题”中，背包不止两个，因此通常要用到递归和回溯的算法。但是该代码所含的算法思想和“背包问题”是类似的，即最优化算法思想。简单地说，就是该程序执行的思路是先用较大的背包来装物品，而并不是最先用较小的背包来装。

最后需要补充的一点是，在COBOL-74版本中，是没有END-IF结束标志的。COBOL-74里采用NEXT SENTENCE选项用以控制嵌套IF语句的结构。例如，对应于前面示例的嵌套IF语句结构，采用NEXT SENTENCE选项方式的代码将如下：

```cobol
    IF  condition1
        IF  condition2
            statements2
            IF  condition3
                statements3
            ELSE
                NEXT SENTENCE
        ELSE
            statements4
    ELSE
        statements5.
```

<span id="text00010.html_pg116"></span>

可以看出，NEXT SENTENCE实际上起到了跳出里层嵌套的结构，而到达外层嵌套的作用。然而，在新的COBOL-85版本中，通常不使用NEXT SENTENCE来控制嵌套IF语句的执行。因为在COBOL-85中，NEXT SENTENCE所实现的功能实际上已经被END-IF所取代了。现在很少会使用NEXT SENTENCE，一般都是使用END-IF解决。

<a id="text00010.html_hh3-95"></a>

### 6.2.5　使用EVALUATE语句控制多分支选择结构流程

前面所讲的通常的选择结构只有两条分支选择。多分支选择结构实际上也是建立在通常的选择结构基础之上的。EVALUATE语句正是用于控制多分支选择结构流程的。同时，EVALUATE语句也是在COBOL-85版本中新推出的功能语句。该语句实际上是建立在IF语句的基础之上的。在COBOL-74中，可以用IF语句控制的是只有两条分支的选择结构。

此处需要注意到，前面所说的只有两条分支语句的选择结构是对于选择结构的本质而言的。多分支选择结构是建立在该选择结构的基础之上发展而来的，相当于一个特殊的选择结构。例如，以下是一段采用嵌套IF语句控制的只有两条分支的选择结构：

```cobol
    IF  condition1
        statements1
    ELSE
        IF  condition2
            statements2
        ELSE
            IF condition3
                statements3
             ELSE
                Statements4
             END-IF
        END-IF
    END-IF.
```

以该两条分支的选择结构为基础，可将其改写成为较特殊的多分支选择结构。通过EVALUATE语句改写的多分支选择结构代码如下：

```cobol
    EVALUATE  TRUE
       WHEN  condition1
            statements1
       WHEN  condition2
            statements2
       WHEN  condition3
            statements3
       WHEN  OTHER
            statements4
    END-EVALUATE.
```

下面结合一个实例，具体说明EVALUATE语句在实际编程中是如何应用的。该实例所要实现的功能是由用户在键盘上任意输入一个数字，并根据输入情况产生相应输出。对于输入数据，要求必须为从1到4的整数，否则将输出错误提示信息。采用多分支选择结构，实现以上功能的流程图如图6.8所示。

<span id="text00010.html_pg117"></span>

<img src="images/Image00036.jpg" style="width:70.0%" alt="image" />

图6.8　对输入数据进行相关处理的流程图

对应以上流程图，使用EVALUATE语句实现该功能的代码如下：

```cobol
    …
    DATA  DIVISION.
    WORKING-STORAGE   SECTION.
    01    INPUT-DATA        PIC   9.
    *
    PROCEDURE   DIVISION.
         DISPLAY 'ENTER A CHOICE TO SELECT A FUNCTION: '.
         ACCEPT INPUT-DATA.
         EVALUATE  TRUE
             WHEN   INPUT-DATA = 1
                 DISPLAY 'FUNCTION 1'
             WHEN   INPUT-DATA = 2
                DISPLAY 'FUNCTION 2'
             WHEN   INPUT-DATA = 3
                DISPLAY 'FUNCTION 3'
             WHEN   INPUT-DATA = 4
                DISPLAY 'FUNCTION 4'
             WHEN   OTHER
                DISPLAY 'WRONG'
        END-EVALUATE.
          STOP RUN.
```

以上代码运行后，若用户输入数字3，则将有如下输出结果：

<span id="text00010.html_pg118"></span>

```text
    ENTER A CHOICE TO SELECT A FUNCTION:
    3
    FUNCTION 3
```

若用户输入数字5，则将有如下输出结果：

```text
    ENTER A CHOICE TO SELECT A FUNCTION:
    5
    WRONG
```

因此，最终的输出结果是根据具体输入数据的不同而不同的。同时，在实际中为方便起见，也可将以上代码中的EVALUATE语句写为如下形式：

```cobol
    EVALUATE  INPUT-DATA
             WHEN   1
                 DISPLAY 'FUNCTION 1'
             WHEN    2
                DISPLAY 'FUNCTION 2'
             WHEN    3
                DISPLAY 'FUNCTION 3'
             WHEN    4
                DISPLAY 'FUNCTION 4'
             WHEN   OTHER
                DISPLAY 'WRONG'
        END-EVALUATE.
```

这里EVALUATE语句中的条件判断结果似乎为多项，分别为1、2、3、4及其他。这似乎与前面所讲的选择结构中条件判断只有真假两种结果相矛盾。实际上，从程序本质的角度来看，EVALUATE语句实际上是由多项条件判断组成的。因此，对于每项条件判断而言，仍然只有真假两个结果。

例如，以上代码中的EVALUATE语句实际上共有4项条件判断，分别为：

```text
    INPUT-DATA = 1
    INPUT-DATA = 2
    INPUT-DATA = 3
    INPUT-DATA = 4
```

实际执行中，前3个条件判断分别对应一个分支语句为空语句的选择结构。当满足条件，即条件判断结果为真时，输出相应信息。当不满足条件，即条件判断结果为假时，则不做任何操作。最后一个条件判断对应一个基本的选择结构。当其条件判断结果为真时，输出“FUNCTION 4”。当条件判断结果为假时，则输出“WRONG”。

总之，EVALUATE语句实际上是基于IF语句所发展而来的。任何使用EVLAUATE语句所写的代码都可通过相应的IF语句进行改写。对于多选择的结构，我们还是尽量使用EVLAUATE语句，这样结构更加直观。

<a id="text00010.html_hh3-96"></a>

### 6.2.6　使用ZERO简化选择结构编码

在前面的基本数据类型一章中曾提到，ZERO属于一个象征常量。该象征常量所象征的内容为数字0或者字符“0”。因此，当在选择结构中的条件判断里要使用数字0或者字符“0”时，用<span id="text00010.html_pg119"></span> ZERO替代将更为方便一些。使用ZERO后，无论是数字0还是字符“0”，COBOL系统将自动根据实际情况进行相应的转换。

例如，下面这段代码判断数值变量NUM及字符变量CHAR是否分别为数字0和字符“0”。如果是，则执行相应输出，否则不进行任何操作。代码如下：

```cobol
    …
    DATA  DIVISION.
    WORKING-STORAGE   SECTION.
    01    NUM        PIC   9   VALUE   0.
    01    CHAR       PIC   X   VALUE  '0'.
    *
    PROCEDURE   DIVISION.
            IF  NUM = 0 AND CHAR = '0'
                DISPLAY  'THEY ARE BOTH ZERO'
            END-IF.
              STOP RUN.
```

以上代码运行后，将有如下输出结果：

```text
    THEY ARE BOTH ZERO
```

但是在实际开发中，特别是在对大段程序的编码中，常常会将数字0和字符“0”弄混淆。此时，可统一用ZERO替代两者。下面这段代码就使用ZERO替代了上段代码选择结构中条件判断表达式里的0和“0”。改写后的代码如下：

```cobol
    …
    DATA  DIVISION.
    WORKING-STORAGE   SECTION.
    01    NUM        PIC   9   VALUE   0.
    01    CHAR       PIC   X   VALUE  '0'.
    *
    PROCEDURE   DIVISION.
            IF  NUM = ZERO AND CHAR = ZERO
                DISPLAY  'THEY ARE BOTH ZERO'
            END-IF.
                STOP RUN.
```

<a id="text00010.html_hh3-97"></a>

### 6.2.7　使用88层条件名简化选择结构编码

88层条件名主要是为了方便对多重条件进行编码的。88层条件名在数据部进行定义，层号命名为88。下面是一段88层条件名的定义方式：

```cobol
    …
    DATA  DIVISION.
    WORKING-STORAGE   SECTION.
    01    CONDITION        PIC  9.
           88   COND1      VALUE  1.
           88  COND2   VALUE  2.
           88  COND3   VALUE  3.
           88  COND4   VALUE  4.
```

<span id="text00010.html_pg120"></span>  

```cobol


          88  COND5   VALUE  5.
          88  COND6   VALUE  6.
          88  COND7   VALUE  6.
```

对于以上88层条件名的定义方式，有以下3点需要注意：

- 88层条件名是在按通常方式定义的变量的下面进行定义的。如上面示例中的88层条件名都是在变量CONDITION的下面进行定义的。
- 88层条件名在定义时是不使用PIC语句的。
- 88层条件名在定义时需要使用VALUE语句。特别需要注意的是，此处VALUE语句后的值并不是对该条件名赋的初值。VALUE后的值仅表示当上面对应的变量内容为该值时，该值所对应的条件名为真。

下面给出一个具体示例用以说明88层条件名具体是如何使用的。在该示例中由用户从键盘上输入一个数字。程序将根据该数字输出相应的星期数。例如用户输入数字1，则输出星期一的名称，依次类推。该段代码使用了88层条件名方式，代码如下：

```cobol
    …
    DATA  DIVISION.
    WORKING-STORAGE   SECTION.
    01    DAY-NUM        PIC   9.
          88    MONDAY       VALUE  1.
          88    TUESDAY      VALUE  2.
          88    WEDNESDAY   VALUE  3.
          88    THURSDAY     VALUE  4.
          88    FRIDAY        VALUE  5.
          88    SATURDAY     VALUE  6.
          88    SUNDAY        VALUE  6.
    *
    PROCEDURE   DIVISION.
           DISPLAY  'PLS  INPUT  A  DAY  CODE:'.
           ACCEPT  DAY-NUM.
           IF   MONDAY
                DISPLAY  'MONDAY'.
           IF   TUESDAY
                DISPLAY  'TUESDAY'.
           IF   WEDNESDAY
                DISPLAY  'WEDNESDAY'.
           IF   THURSDAY
                DISPLAY  'THURSDAY'.
           IF   FRIDAY
                DISPLAY  'FRIDAY'.
           IF   SATURDAY
                DISPLAY  'SATURDAY'.
           IF   SUNDAY
                DISPLAY  'SUNDAY'.
              STOP RUN.
```

以上代码运行后，若用户输入数字3，则程序将有如下输出结果：

<span id="text00010.html_pg121"></span>

```text
    WEDNESDAY
```

当然，对于以上代码也可以使用EVALUATE语句完成同样的功能。但如果程序只要求对应周六和周日产生相应输出，则使用EVALUATE语句就不太适合了。并且，以上只是为了方便说明而做的示例，在实际中选择结构往往并不在一处出现，而是分散的。对于分散出现的选择结构，则只能使用IF语句了。例如，实际中的情况往往是这样的。

```cobol
    …
    PROCEDURE   DIVISION.
           DISPLAY  'PLS  INPUT  A  DAY  CODE:'.
           ACCEPT  DAY-NUM.
           …
           IF   SATURDAY
                do something
           …
           IF   SUNDAY
                do something else
           …
             STOP RUN.
```

以上代码中的省略号省略了其他操作语句。这种情况下，通常还是使用IF语句比较好。此时，合理地使用88层条件名必将简化编码。下面是对应上面示例中的两条IF语句的条件判断部分。其中第二条使用了88层条件名技术，而第一条则没有。对比如下：

```cobol
    IF  DAY-NUM = 5 …
    IF  FRIDAY…
```

以上两条语句是等价的。但显然，第二条语句要比第一条更加易于阅读，更加直观。这对程序后期的调试和维护是十分重要的。对于88层，我们一般会称为逻辑判断层。这样能够节约很多代码，而且更直观。

此外，在88层条件名中，不仅可以定义一个具体条件数值，也可定义一个条件范围。如下就定义了所有的工作日和周末的条件名：

```cobol
       88   WEEK-DAY       VALUES  1
                           THRU    5.
       88   WEEK-END       VALUES  6
                           THRU    6.
```

对于工作日而言，下面这两行条件判断是等价的：

```cobol
    IF  DAY-NUM  > 0  AND  <  6 …
    IF  WEEK-DAY…
```

对于休息日而言，下面这两行条件判断是等价的：

```cobol
    IF  DAY-NUM  =  6  OR  7…
    IF  WEEK-END…
```

需要注意的是，此时条件数值将可能会出现二义性情况。具体而言，就是对于一个条件数值，可能会有两个条件名与之对应。例如，下面为一个直接使用条件数值的条件判断：

```cobol
    IF  DAY-NUM  =  2 …
```

对于上面这一条件判断，将有以下两条使用了88层条件名的判断与之对应。

<span id="text00010.html_pg122"></span>

```cobol
    IF  TUESDAY …
    IF  WEEK-DAY …
```

当然，通常是使用88层条件名表示条件数值，而不是使用条件数值表示88层条件名。因此，此处对程序影响不大。总之，使用88层条件名的好处主要有以下这两点：

- 使程序更易于阅读，更加直观。
- 当需要改变判断条件时，只需在数据部进行统一修改，而不用去过程部修改每条相关语句。

<a id="text00010.html_hh3-98"></a>

### 6.2.8　选择结构的综合应用

下面以一个图书管理系统模型为实例，说明在实际中是如何综合应用选择结构的。通过该实例，加深对选择结构流程的理解和掌握。该模型的功能如下：

- 首先要求输入系统管理员ID。若ID正确，则继续要求输入密码；若ID错误，则输出“INVALID ID”，退出程序。此处不妨令管理员ID为“ABCD”。
- 令密码为“1234”。若密码输入正确，则进入系统；若密码输入错误，则输出“WRONG PASSWORD”，退出程序。
- 输入相应功能编号进行相关操作。此处可实现的功能分别为增加图书、删除图书、修改图书、查询图书以及退出系统。其对应的功能编号依次为1、2、3、4、0。
- 令该图书馆目前有4类图书，分别为TP、F、G、A。其中原来的馆藏图书每类为10本。当增加图书时，要求输入该书的分类号，并将对应类别图书的总量加1。
- 其余功能尽量简化，每一功能对应1条输出信息。

对于以上所要求的功能，可以分成3个功能模块来实现。其中第1个模块对应登录系统的功能；第2个模快对应操作选择的功能；第3个模块对应增加图书功能。登录系统功能模块所对应的流程图如图6.9所示。

<img src="images/Image00037.jpg" style="width:70.0%" alt="image" />

图6.9　登录系统功能流程图

<span id="text00010.html_pg123"></span>

选择操作功能模块的流程图如图6.10所示。

<img src="images/Image00038.jpg" style="width:70.0%" alt="image" />

图6.10　选择操作功能流程图

增加图书功能模块的流程图如图6.11所示。

<img src="images/Image00039.jpg" style="width:70.0%" alt="image" />

图6.11　增加图书功能流程图

实现该模型功能的代码如下：

```cobol
    …
    DATA  DIVISION.
    WORKING-STORAGE   SECTION.
    01  ADMIN-ID      PIC X(4).
    01  ID-SOURCE    PIC X(4)  VALUE  'ABCD'.
    01  PASS-WORD   PIC X(4).
    01  PW-SOURCE   PIC X(4)  VALUE  '1234'.
    01  FUNCTION-MENU   PIC  9.
          88    ADD          VALUE  1.
          88    DELETE      VALUE  2.
          88    MODIFY      VALUE  3.
          88    SEARCH     VALUE  4.
    01  BOOK-TYPE    PIC XX.
    01  BOOK-TYPE-NUM.
        05   TP-NUM   PIC 99 VALUE 10.
        05   F-NUM    PIC 99 VALUE 10.
        05   G-NUM    PIC 99 VALUE 10.
        05   A-NUM    PIC 99 VALUE 10.
    *
    PROCEDURE   DIVISION.
           ACCEPT  ADMIN-ID.
           IF ADMIN-ID = ID-SOURCE
                ACCEPT PASS-WORD
                    IF PASS-WORD = PW-SOURCE
                        PERFORM  100-SELECT-FUN.
                    ELSE  DISPLAY ' WRONG PASSWORD'
                    END-IF
            ELSE DISPLAY 'INVALID ID'
            END-IF.
              STOP RUN.
     100-SELECT-FUN.
           ACCEPT FUNCTION-MENU.
           IF   ADD  PERFORM 200-ADD-BOOK.
           IF   DELETE   DISPLAY 'DELETE'.
           IF   MODIFY   DISPLAY 'MODIFY'.
           IF   SEARCH  DISPLAY 'SEARCH'.
           IF   FUNCTION-MENU = ZERO
                DISPLAY  'EXIT'.
     200-ADD-BOOK.
           ACCEPT BOOK-TYPE.
           EVALUATE  TRUE
             WHEN  BOOK-TYPE = 'TP'  ADD 1 TO TP-NUM
             WHEN  BOOK-TYPE = 'F'   ADD 1 TO F-NUM
             WHEN  BOOK-TYPE = 'G'   ADD 1 TO G-NUM
             WHEN  BOOK-TYPE = 'A'   ADD 1 TO A-NUM
           END-EVALUATE.
```

以上代码综合应用了IF语句、嵌套IF语句、EVALUATE语句。同时，该段代码还用到了ZERO和88层条件名简化方法。通过以上示例代码，可以对前面所学的选择结构流程控制做一个整体的回顾。

<a id="text00010.html_hh2-99"></a>

## 6.3　循环结构

本节将介绍流程控制中的最后一个流程结构，即循环结构。在COBOL中，循环结构主要由PERFORM UNTIL语句控制。下面分别介绍循环结构的基本流程、控制语句，最后讲解一个综合应用实例。

<span id="text00010.html_pg125"></span>

<a id="text00010.html_hh3-100"></a>

### 6.3.1　循环结构的基本流程

循环结构是3种流程结构中最复杂的一种，不过它的功能也是最强大的。很多典型的算法，如快速排序算法、冒泡排序算法、二分查找算法等，都是基于循环结构的。因此，学好循环结构对于程序设计而言是至关重要的。下面首先给出一个典型的循环结构流程图，该流程图如图6.12所示。

在上面流程图中，初始化处理包括对循环条件进行初始化。初始化完毕，将判断循环条件是否满足。当循环条件满足时，进行循环主体程序处理以及基于循环条件的增量处理。此处所谓的基于循环条件的增量处理主要是为了不断改变循环条件的值，使循环最终能正常退出。当循环条件不满足时，将退出循环，并进行循环结束后的相关处理，最终程序结束。

需要注意的是，首先，第一次调用循环结构，一定要进行初始化，要不然很容易出现死循环；其次，通常都将循环判断条件放在最前面。而下面这一流程图将循环判断条件放在循环过程的最下面，通常不提倡这样做。该流程图如图6.13所示。

<img src="images/Image00040.jpg" style="width:50.0%" alt="image" />

图6.12　典型循环结构流程图

<img src="images/Image00041.jpg" style="width:50.0%" alt="image" />

图6.13　不被提倡的循环结构流程图

下面通过一个具体的小例子，来说明循环结构的基本流程在实际中是如何应用的。该例子要求计算从1到100的所有自然数的总和。这里只要求画出流程图，不要求编写代码实现。则实现此功能对应的流程图如图6.14所示。

求连续自然数的总和是使用循环结构进行处理的最典型的问题之一。实际上，对上图略作改变，便可实现其他许多类似功能。例如：

- 改变初始化处理，便可计算从任意小于100的自然数开始到100的总和。例如可以计算从3～100的总和，从28～100的总和，等等。
- 改变循环条件，便可计算从1开始直到任何数为止的所有自然数总和。例如可以计算从1～50的总和，从1～1000的总和，等等。

<span id="text00010.html_pg126"></span>

<img src="images/Image00042.jpg" style="width:60.0%" alt="image" />

图6.14　计算1～100所有自然数总和的流程图

- 改变增量处理，便可计算从1～100任意间隔的自然数总和。例如可以计算全体奇数的总和，全体偶数的总和，全体为3的倍数的自然数的总和，等等。

当然，也可同时改变以上3个条件，此时便可实现以上并行的功能。

<a id="text00010.html_hh3-101"></a>

### 6.3.2　使用PERFORM UNTIL语句控制循环结构流程

PERFORM UNTIL语句实际上是在PERFORM语句后加上UNTIL选项形成的。通过PERFORM UNTIL语句能够控制循环结构的流程。并且，在实际中通常也使用该语句编写循环结构。对应前面求1～100全体自然数总和的流程图，下面可使用PERFORM UNTIL语句实现其功能：

```cobol
    …
    DATA  DIVISION.
    WORKING-STORAGE   SECTION.
    01    I            PIC   9(3).
    01    SUM        PIC   9(4).
    *
    PROCEDURE   DIVISION.
           MOVE  1  TO  I.
           MOVE  0  TO  SUM.
           PERFORM   100-ADD-TOTAL
               UNTIL   I > 100.
           DISPLAY 'THE SUM IS: '  SUM.
               STOP RUN.
    *
     100-ADD-TOTAL.
           ADD  I  TO  SUM.
           ADD  1  TO  I.
```

<span id="text00010.html_pg127"></span>

以上代码运行后，输出结果如下所示：

```text
    THE SUM IS: 5050
```

由此，便得到了从1～100全体自然数总和的正确结果，即5050。可以看到，通过PERFORM UNTIL语句将能实现对循环结构流程的控制，进而实现相应的功能。

下面，不妨再结合一个例子，加深对使用PERFORM UNTIL语句控制循环结构流程的理解。该例要求计算从1～9的自然数中，以该数字作为底数和幂的所有乘方运算结果的总和。写成代数式，即要求计算下面这一式子的结果：

```cobol
        11
  +  22
  +  33
  +  44
  +  55
  +  66
  +  77
  +  88
  +  99
```

显然，为实现该功能，必须采用循环结构流程。首先，画出该循环结构的流程图，如图6.15所示。

<img src="images/Image00043.jpg" style="width:80.0%" alt="image" />

图6.15　计算连续自然数乘方的总和

根据以上流程图，完成该功能的代码如下：

```cobol
    …
    DATA  DIVISION.
```

<span id="text00010.html_pg128"></span>  

```cobol


    WORKING-STORAGE   SECTION.
    01    I            PIC   99.
    01    J            PIC   99.
    01    II           PIC   99.
    01    S            PIC  999.
    *
    PROCEDURE   DIVISION.
           MOVE  1  TO  I.
           MOVE  0  TO  S.
           PERFORM   100-ADD-DATA
               UNTIL   I > 9.
           DISPLAY 'THE  RESULT  IS: '  S.
               STOP RUN.
    *
     100-ADD-DATA.
           MOVE 1  TO  J.
           MOVE 1  TO  II.
           PERFORM   200-MULTIPLY-DATA
               UNTIL   J > I.
           COMPUTE S = S + II
           ADD 1 TO I.
    *
     200-MULTIPLY-DATA.
           COMPUTE II = I * II.
           ADD 1 TO J.
```

以上代码运行后，将有如下输出结果：

```text
    THE  RESULT  IS: 285
```

该段代码中有两条PERFORM UNTIL语句。并且，其中一条PERFORM UNTIL语句包含在另一条PERFORM UNTIL语句的处理过程中。实际上，此处便形成了两层相嵌套的循环结构。根据这两层循环结构对应的条件判断，可以看出这两层循环结构分别是由不同的条件变量控制的。其中外层循环结构是由变量i所控制的，而内层循环结构则是由变量j所控制的。这里大家可以比较一下COBOL的循环与其他语言循环的异同。

总之，在COBOL中编写循环结构流程最常使用的便是PERFORM UNTIL语句。结合前面的实例，可以知道在循环结构流程中使用PERFORM UNTIL语句的基本格式如下：

    init statement.  

```cobol
    PERFORM  process statement
                UNTIL   condition.
                finish statement.
```

对应以上基本格式，可总结使用PERFORM UNTIL语句控制循环结构流程的方式如下：

- 在使用PERFORM UNTIL语句之前，通过init statement对循环条件进行初始化处理。
- 通过PERFORM后面的process statement进行循环结构主体处理以及循环条件增量处理。
- 通过UNTIL后面的condition循环条件控制循环次数。
- PERFORM UNTIL语句运行结束后，通过finish statement进行循环结束后的处理。

<span id="text00010.html_pg129"></span>

最后需要补充的一点是，通过循环条件增量处理，最终必须能使循环条件不满足而退出循环。否则，循环将无限次进行下去，形成死循环。此时将会造成系统错误。

<a id="text00010.html_hh3-102"></a>

### 6.3.3　使用线上PERFORM语句控制循环结构流程

线上PERFORM语句与PERFORM UNTIL语句最大的区别是该语句将所有的处理都放在语句内了。而在PERFORM UNTIL语句中，循环结构主体处理以及循环条件增量处理都是在PERFORM后面指定的。这种方式的PERFORM语句也叫线外PERFORM语句。而线上PERFORM语句，则将循环结构主体处理和循环条件增量处理都放在该PERFORM语句内部了。

下面两段代码分别使用线外PERFORM语句和线上PERFORM语句计算从10～50所有奇数的总和。通过比较这里的代码，可更好地了解二者的差别。

其中使用线外PERFORM语句的代码如下：

```cobol
    …
    DATA  DIVISION.
    WORKING-STORAGE   SECTION.
    01    I            PIC   9(3).
    01    SUM         PIC   9(4).
    *
    PROCEDURE   DIVISION.
           MOVE  10  TO  I.
           MOVE  0  TO  SUM.
           PERFORM   100-ADD-TOTAL
               UNTIL   I > 50.
           DISPLAY 'THE SUM IS: '  SUM.
               STOP RUN.
    *
     100-ADD-TOTAL.
           ADD  I  TO  SUM.
           ADD  2  TO  I.
```

使用线上PERFORM语句的代码如下：

```cobol
    …
    DATA  DIVISION.
    WORKING-STORAGE   SECTION.
    01    I            PIC   9(3).
    01    SUM        PIC   9(4).
    *
    PROCEDURE   DIVISION.
           MOVE  10  TO  I.
           MOVE  0  TO  SUM.
           PERFORM
               UNTIL   I > 50
                  ADD  I  TO  SUM
                  ADD  2  TO  I
           END-PERFORM.
           DISPLAY 'THE SUM IS: '  SUM.
              STOP RUN.
```

<span id="text00010.html_pg130"></span>

二者运行后，结果输出都将如下：

```text
    THE SUM IS: 625
```

对比以上两段代码，我们会发现线上PERFORM语句和线外PERFORM语句的区别主要有以下几点：

- 线上PERFORM语句在PERFORM标识符后直接是UNTIL选项；而线外PERFORM语句在PERFORM标识符后是处理过程名。
- 线上PERFORM语句通过END-PERFORM结束标志表示语句结束；而线外PERFORM语句通过句点表示语句结束。
- 线上PERFORM语句在UNTIL选项所列的循环条件之后，与语句结束之前有几条其他处理语句；而线外PERFORM语句在UNTIL选项所列循环条件后，直接结束语句。

由此可见，虽然二者都用于循环结构流程控制，但各自的表达形式是不同的。此外，关于线上PERFORM语句，还有以下几点需要注意：

- 线上PERFORM语句主要用在循环结构主体处理部分较简单的情况下，该语句所包含的循环结构主体处理语句以及循环条件增量处理语句通常总共不应超过6条。
- END-PERFORM结束标志仅用于线上PERFORM语句，而不用于线外PERFORM语句。
- 线上PERFORM语句中若出现句点，则该句点同样可以结束线上PERFORM语句。因此，提倡使用END-PERFORM来结束线上PERFORM语句，否则容易出错。
- 线上PERFORM语句和PERFORM UNTIL语句是两个并行的概念。实际上，本小节介绍的线上PERFORM语句同时都为PERFORM UNTIL语句。
- 线上PERFORM语句属于较特殊的PERFORM语句。若不特别强调，通常所说的PERFORM语句都是指线外PERFORM语句。
- 线上PERFORM语句是在COBOL-85版本中新推出的。

最后，需要再次强调的是，线上PERFORM语句仅用于循环结构主体处理较简单的情况。此时将处理语句全部置于PERFORM语句内，而不另写处理过程，从而简化编码和结构。实际上，这也正是线上PERFORM语句最主要的用途。其实在实际开发中，并没有分得很细，大家怎么方便，就可以怎么使用。

<a id="text00010.html_hh3-103"></a>

### 6.3.4　循环结构的综合应用

同选择结构流程控制一节类似，在本节最后，仍然结合一个实例来说明循环结构的综合应用。首先，来看下面一个由星号组成的三角形：

```cobol
                                     *                     第1层
                                    *   *                  第2层
                                  *   *   *                第3层
                                *   *   *   *              第4层
                              *   *   *   *   *            第5层
                                      …                     …
                                      …                    第 n
 层
```

根据该结构，则三角形的层数与其所包含的星号数对应关系如下：

<span id="text00010.html_pg131"></span>

- 若三角形只有1层，则其包含的星号数为1个。
- 若三角形有2层，则其所包含的星号数为1+2=3个。
- 若三角形有3层，则其所包含的星号数为1+2+3=6个。
- …
- 若三角形有*n* 层，则其所包含的星号数为1+2+3+……+（*n* -1）+*n* 个。

本实例以该三角形结构为基础，要求分别输出层数从1直到10的每一个三角形面积的大小。其中面积为其所包含的星号个数。则实现该功能的流程图如图6.16所示。

<img src="images/Image00044.jpg" style="width:80.0%" alt="image" />

图6.16　计算每层三角形面积流程图

根据以上流程图，完成该功能的代码如下：

```cobol
    …
    DATA  DIVISION.
    WORKING-STORAGE   SECTION.
    01    LAYER            PIC   99.
    01    AREA             PIC   99.
    01    COUNT           PIC   99.
    *
    PROCEDURE   DIVISION.
           MOVE  1  TO  LAYER.
           PERFORM   100-OUTER-LOOP
               UNTIL   LAYER > 10.
           DISPLAY 'COMPLETE !' .
               STOP RUN.
    *
     100-OUTER-LOOP.
           MOVE 0  TO  AREA.
           MOVE 1  TO  COUNT.
           PERFORM
               UNTIL   COUNT > LAYER
           COMPUTE AREA = AREA + COUNT
           ADD 1 TO COUNT
           END-PERFORM.
           DISPLAY 'LAYER: '  LAYER      'AREA: ' AREA.
           ADD 1 TO LAYER.
```

以上代码运行后，将有如下输出结果：

```text
    LAYER: 1      AREA: 1
    LAYER: 2      AREA: 3
    LAYER: 3      AREA: 6
    LAYER: 4      AREA: 10
    LAYER: 5      AREA: 15
    LAYER: 6      AREA: 21
    LAYER: 7      AREA: 28
    LAYER: 8      AREA: 36
    LAYER: 9      AREA: 45
    LAYER: 10     AREA: 55
    COMPLETE !
```

以上结果列举出了不同层数的三角形分别所对应的面积。其中共有10个三角形，其层数依次从1层到10层。该代码通过循环结构流程，完成了实例的要求。

该代码中的循环结构实际上主要是由PERFORM UNTIL语句和线上PERFORM语句完成的。同时，以上循环结构仍然是一个嵌套的循环结构。嵌套的循环结构是基于循环结构所产生的，其嵌套过程同选择结构中的嵌套类似。最后要再次强调的是，大部分算法都是建立在循环结构流程的基础之上的。所以要学好循环结构的使用。

<a id="text00010.html_hh2-104"></a>

## 6.4　小结

本章主要介绍了COBOL程序中的三大典型流程，其中分别为顺序结构流程、选择结构流程以及循环结构流程。

- 顺序结构流程是指程序顺序执行其中的每条语句。此流程为一切流程的基础，所有的流程都会使用。
- 选择结构流程是指含有分支结构的流程。在选择结构流程中，根据条件判断的结果选择相应的语句执行，并不执行所有的语句。选择结构流程通常可以通过两分支的IF语句、多分支的EVALUATE语句控制。此外，通过使用ZERO以及88层条件名可以简化选择结构的编码。

<span id="text00010.html_pg133"></span>

- 循环结构流程是三种流程中最复杂的流程。在程序中，最常见的则是使用PERFORM UNTIL语句控制循环结构流程。同时，当循环主体处理较简单时，也可使用线上PERFORM语句。该语句和PERFORM UNTIL语句的概念是并行的。

实际上，任何程序设计语言都离不开以上这三种流程。程序设计的核心在于算法，算法是独立于语言而存在的，而流程则是算法的根源。

<a id="text00010.html_hh3-105"></a>

### 习题

1．在选择语句中，IF语句与EVALUATE语句有什么区别？

2．我们在处理循环结构的时候，应该要注意哪些方面？

</div>

<span id="text00011.html"></span>

<a id="text00011.html_chapter"></a>

<div class="chapter">

# 第7章　数据的排序与合并

本章主要介绍COBOL中数据的排序和合并功能，包括如何定义排序中间文件以及指定用于排序的输入／输出文件；如何使用SORT语句进行排序；如何编写排序的输入／输出过程等。最后，本章将演示使用包含有输入／输出过程的SORT语句进行排序。

对于数据的合并，本章将首先介绍如何指定用于排序的输入／输出文件。其后，介绍如何编写合并的输出过程。最后，重点介绍如何使用MERGE语句进行合并。

<a id="text00011.html_hh2-106"></a>

## 7.1　排序与合并

排序与合并是COBOL自带的功能，它们都是针对文件进行操作的。下面分别对排序和合并进行说明。

<a id="text00011.html_hh3-107"></a>

### 7.1.1　什么是排序

COBOL中的文件数据实际上是由记录组成的。根据业务的需求，需要将记录按照一定的顺序进行重新排列。一条记录中往往含有多个数据项，将记录排序时，必须以一个或多个数据项为基准。此处的数据项，也就是排序中所要用到的关键字。

例如，下面为一记录员工信息的文件。文件中每条记录对应一个员工信息。其中每个员工信息包括该员工的工号、姓名、住址、邮编。该文件中的数据如下：

```text
    1235    ZHU BO                   WU HAN          430074
    1024    WU GUO JUN               BEI JING        100085
    1346    ZHANG XIANG              SHEN ZHEN       518057
    1005    XIE FEI                  WU HAN          430023
    1253    XIE FEI                  WU HAN          430022
```

此时，如果以员工工号作为关键字，并按照升序进行排序，则排序后的数据如下：

```text
    1005    XIE FEI                WU HAN          430023
    1024    WU GUO JUN             BEI JING        100085
    1235    ZHU BO                 WU HAN          430074
    1253    XIE FEI                WU HAN          430022
    1346    ZHANG XIANG            SHEN ZHEN       518057
```

如果按照员工工号的降序排列，则排序后的数据如下：

```text
    1346    ZHANG XIANG           SHEN ZHEN       518057
    1253    XIE FEI               WU HAN          430022
    1235    ZHU BO                WU HAN          430074
    1024    WU GUO JUN            BEI JING        100085
    1005    XIE FEI               WU HAN          430023
```

<span id="text00011.html_pg135"></span>

此外，还可以按照员工的姓名排序。由于存在重名现象，因此可以将工号作为第二关键字。若将员工姓名作为第一关键字按升序排列，将工号作为第二关键字按降序排列，则排序结果将如下：

```text
    1024    WU GUO JUN             BEI JING        100085
    1253    XIE FEI                WU HAN          430022
    1005    XIE FEI                WU HAN          430023
    1346    ZHANG XIANG            SHEN ZHEN       518057
    1235    ZHU BO                 WU HAN          430074
```

由此可见，排序的结果主要是由两方面因素所决定的。其中一方面因素是排序的方式。排序方式分为升序和降序两种。排序方式的不同将导致完全相反的排序结果。另一方面因素是排序关键字的选取。关键字选取的不同通常也将直接导致排序结果的不同。

以上谈到了排序的基本概念。而在COBOL中排序时需要用到以下3种文件：

- 排序输入文件。该文件即排序操作的对象，其中包含用来进行排序的原始无序数据。
- 排序中间文件。该文件是一个临时工作文件，仅用于排序操作。该文件的功能是从排序输入文件得到原始数据，并将排序后的结果数据输出到排序输出文件中。该文件在此处相当于一个临时缓冲区。
- 排序输出文件。该文件保存排序后的结果，其中包含排序完成后的有序数据。

关于以上3种文件的使用方式以及排序功能的具体实现，将在后面的小节中进行详细讲解。此处只需要了解COBOL中排序的基本概念。

<a id="text00011.html_hh3-108"></a>

### 7.1.2　什么是合并

合并是指将两个及两个以上的文件中的数据合并到一个新的文件中。并且，用于合并的文件通常是已经排序过的文件。合并后的文件中的数据也是有序数据。

例如，下面为其中一个用于合并的记录大型机从业人员信息的文件。令文件中每条记录包括人员编号、姓名、公司、入职时间这几个数据项。假设该文件中的具体数据如下：

```text
    001000    WANG WEI        IBM CDL          2003/06/01
    001003    YU ZHU          EDS              2007/07/05
    001008    ZHENG JI        CSTS             2005/09/08
    001010    LI QIANG        IBM CSDL         2007/06/08
    001025    JIANG TAO       IBM ISSC         2006/11/20
```

另一个用于合并的文件中的数据如下：

```text
    001004    WANG WEI        IBM TSS          2002/06/20
    001007    YU ZHU          FDI              2004/07/12
    001012    ZHENG JI        ISTC             2007/09/15
```

将以上两文件按关键字为人员编号进行升序合并后，将生成一新的合并后的文件。该合并后的文件中的数据将如下：

<span id="text00011.html_pg136"></span>

```text
    001000    WANG WEI       IBM CDL          2003/06/01
    001003    YU ZHU         EDS              2007/07/05
    001004    WANG WEI       IBM TSS          2002/06/20
    001007    YU ZHU         FDI              2004/07/12
    001008    ZHENG JI       CSTS             2005/09/08
    001010    LI QIANG       IBM CSDL         2007/06/08
    001012    ZHENG JI       ISTC             2007/09/15
    001025    JIANG TAO      IBM ISSC         2006/11/20
```

类似于排序，合并在实际应用中也需要3种文件。这3种文件分别为合并输入文件、合并中间文件以及合并输出文件。以上3种文件的概念和排序中3种文件的概念基本类似，只是此处是用于合并功能的。

最后需要补充的一点是，无论是排序还是合并，其结果并不一定要保存在一个文件中。排序或合并的结果既可保存在多个文件中，也可不保存在任何文件中，而直接提供给程序进行处理。

<a id="text00011.html_hh2-109"></a>

## 7.2　数据的排序

本节将讲解用于排序的中间文件、输入文件和输出文件的定义及排序的操作过程。

<a id="text00011.html_hh3-110"></a>

### 7.2.1　定义排序中间文件

排序中间文件是一个临时工作文件，通过SD语句进行定义。其定义位置则仍然是在数据部的文件节中。

此处，不妨令员工信息文件为排序输入文件。该文件内容为：

```text
    1235    ZHU BO                WU HAN          430074
    1024    WU GUO JUN            BEI JING        100085
    1346    ZHANG XIANG           SHEN ZHEN        518057
    1005    XIE FEI               WU HAN          430023
    1253    XIE FEI               WU HAN          430022
```

假设对应以上内容需要定义的排序中间文件的文件名为“TEST-SORT-FILE”。同任何文件一样，在使用SD语句定义该文件之前，首先需要在环境部进行指定。指定方式如下：

```cobol
    …
     ENVIRONMENT DIVISION.
     INPUT-OUTPUT SECTION.
     FILE-CONTROL.
         SELECT  TEST-SORT-FILE
                         ASSIGN  TO  S-SORT.
    …
```

以上代码中的“S-SORT”为系统中所指定的一个文件名。而“TEST-SORT-FILE”则是本COBOL程序编写中所用到的文件名。两文件名对应同一个文件。此外，为体现程序结构的完整性，该段代码中分别使用两个省略号表示程序中的其他部分。其中前一个省略号表示标志部中的内容，后一个省略号表示环境部的其他内容及后面数据部中的内容。

在环境部指定文件后，便可使用SD语句在数据部的文件节中进行相应定义了。使用SD语句<span id="text00011.html_pg137"></span> 定义文件的方式如下：

```cobol
    …
     DATA DIVISION.
     FILE SECTION.
     SD  TEST-SORT-FILE.
          RECORD  CONTAINS 80 CHARACTERS
          DATA   RECORD  IS  SORT-RECORD.
     01   SORT-RECORD.
            05  EMP-CODE      PIC  9(4).
            05  FILLER        PIC  X(4)
                               VALUE SPACES.
            05  EMP-NAME      PIC  X(17).
            05  FILLER        PIC  XXX
                               VALUE SPACES.
            05  EMP-ADDR      PIC  X(12).
            05  FILLER        PIC  X(4)
                               VALUE SPACES.
            05  ADDR-CODE     PIC  9(6).
            05  FILLER        PIC  X(30)
                               VALUE SPACES.
    …
```

同样，为体现程序结构的完整性，该段代码中也使用省略号表示其上下文内容。其中前一个省略号表示环境部中的内容，后一个省略号表示数据部其他内容及过程部中的内容。

以上便完成了排序中间文件的定义。关于所定义的排序中间文件，还有以下两点需要注意：

- 排序中间文件在SD语句中定义之后必须包含有一条记录。例如，上面例子中的记录就为“SORT-RECORD”。
- 排序中间文件仅用于排序操作。也就是说，对于该文件而言，不能如通常文件一样对其进行输入／输出操作。

<a id="text00011.html_hh3-111"></a>

### 7.2.2　指定排序输入文件

排序输入文件实际上就是通常的文件，其为排序功能提供了原始数据。仍然使用前面员工信息文件的例子，让该文件作为排序输入文件，则在程序数据部中的定义应该如下：

```cobol
    …
     DATA DIVISION.
     FILE SECTION.
     FD  TEST-INPUT-FILE.
     01   INPUT-RECORD.
            05  EMP-CODE       PIC  9(4).
            05  FILLER         PIC  X(4)
                                VALUE SPACES.
            05  EMP-NAME       PIC  X(17).
            05  FILLER         PIC  XXX
                                VALUE SPACES.
            05  EMP-ADDR       PIC  X(12).
            05  FILLER         PIC  X(4)
                                VALUE SPACES.
            05  ADDR-CODE      PIC  9(6).
            05  FILLER         PIC  X(30)
                                VALUE SPACES.
    …
```

对于以上定义的排序输入文件，重点需要说明其在排序操作中是如何应用的。实际上，该文件是通过在用于排序功能的SORT语句里的USING短语所指定的。指定位置在程序过程部的具体编码中。相关代码如下：

```cobol
    …
     PROCEDURE DIVISION.
           …
           SORT  TEST-SORT-FILE
               ON   ASCENDING  KEY  EMP-CODE  OF SORT-RECORD
               USING   TEST-INPUT-FILE /*此处指定排序输入文件*/
               GIVING   TEST-OUTPUT-FILE.
           …
```

关于USING短语，其在排序功能中的内部处理过程如下：

1．打开与其后文件名相对应的排序输入文件。

2．读取该排序输入文件的每一条记录。

3．将读取的每一条记录释放到SORT排序中去。

4．关闭排序输入文件。

<a id="text00011.html_hh3-112"></a>

### 7.2.3　指定排序输出文件

排序输出文件所定义的内部组织形式也必须和前两种文件一致，否则将无法将记录内容正确输出。因此，对应于以上定义的排序中间文件和排序输入文件，此处的排序输出文件应定义如下：

```cobol
    …
     DATA DIVISION.
     FILE SECTION.
     FD  TEST-OUTPUT-FILE.
     01   OUTPUT-RECORD.
            05  EMP-CODE       PIC  9(4).
            05  FILLER         PIC  X(4)
                                VALUE SPACES.
            05  EMP-NAME       PIC  X(17).
            05  FILLER         PIC  XXX
                                   VALUE SPACES.
            05  EMP-ADDR       PIC  X(12).
            05  FILLER         PIC  X(4)
                                VALUE SPACES.
            05  ADDR-CODE      PIC  9(6).
            05  FILLER         PIC  X(30)
                                VALUE SPACES.
    …
```

<span id="text00011.html_pg139"></span>

在实际排序中，排序输出文件是通过SORT语句里的GIVING短语指定的。对照前面使用USING短语指定的排序输出文件，该文件在排序中的应用代码如下：

```cobol
    …
     PROCEDURE DIVISION.
           …
           SORT  TEST-SORT-FILE
               ON   ASCENDING  KEY  EMP-CODE  OF SORT-RECORD
               USING   TEST-INPUT-FILE
               GIVING   TEST-OUTPUT-FILE.   /*此处指定排序输出文件*/
           …
```

同样，GIVING短语在排序功能中的内部处理过程如下：

1．打开与其后文件名相对应的排序输出文件。

2．将排序中间文件里的每条记录顺次写入到该排序输出文件中。

3．关闭排序输出文件。

<a id="text00011.html_hh3-113"></a>

### 7.2.4　进行排序

使用SORT语句进行数据排序时，只需指定排序的输入／输出文件以及排序中间文件，并指定排序的关键字和排序方式。

SORT语句的基本格式如下：

```text
    SORT  sort-file-name
           ON   ASCENDING  KEY  sort-filed
           USING    input-file-name
           GIVING   output-file-name.
```

该语句实际上在上两小节中也出现过。此处关键需要注意该语句是如何指定排序关键字及排序方式的。排序关键字及排序方式的指定方法如下：

- 通过ON ASCENDING KEY选项指定此处的排序方式为升序。若要指定排序方式为降序，则通过ON DESCENDING KEY指定。
- 通过sort-filed指定排序关键字。其中该关键字为排序中间文件里所定义的一个数据项。当用到多关键字排序时，此处相应有多个关键字名称。

下面给出完成一个文件数据排序的完整程序，用以更好地说明排序功能具体是如何实现的。该程序代码如下：

```cobol
    IDENTIFICATION  DIVISION.
    PROGRAM-ID.  SORT-TEST-PROG.
    AUTHER.      XXX.
    *
    ENVIRONMENT  DIVISION.
    INPUT-OUTPUT  SECTION.
    FILE-CONTROL.
       SELECT  TEST-INPUT-FILE
                ASSIGN TO S-SYSIN.
       SELECT  TEST-OUTPUT-FILE
                ASSIGN TO S-SYSOUT.
       SELECT  TEST-SORT-FILE
                ASSIGN TO S-SORT.
    *
    DATA  DIVISION.
    FILE SECTION.
    SD  TEST-SORT-FILE.
          RECORD  CONTAINS 80 CHARACTERS
          DATA   RECORD  IS  SORT-RECORD.
     01   SORT-RECORD.
            05  EMP-CODE    PIC  9(4).
            05  FILLER        PIC  X(4)   VALUE SPACES.
            05  EMP-NAME    PIC  X(17).
            05  FILLER        PIC  XXX   VALUE SPACES.
            05  EMP-ADDR    PIC  X(12).
            05  FILLER        PIC  X(4)   VALUE SPACES.
            05  ADDR-CODE   PIC  9(6).
            05  FILLER        PIC  X(30)  VALUE SPACES.
    *
     FD   TEST-INPUT-FILE.
     01   INPUT-RECORD.
            05  EMP-CODE    PIC  9(4).
            05  FILLER        PIC  X(4)   VALUE SPACES.
            05  EMP-NAME    PIC  X(17).
            05  FILLER        PIC  XXX   VALUE SPACES.
            05  EMP-ADDR    PIC  X(12).
            05  FILLER        PIC  X(4)   VALUE SPACES.
            05  ADDR-CODE   PIC  9(6).
            05  FILLER        PIC  X(30)  VALUE SPACES.
    *
     FD   TEST-OUTPUT-FILE.
     01   OUTPUT-RECORD.
            05  EMP-CODE    PIC  9(4).
            05  FILLER        PIC  X(4)   VALUE SPACES.
            05  EMP-NAME    PIC  X(17).
            05  FILLER        PIC  XXX   VALUE SPACES.
            05  EMP-ADDR    PIC  X(12).
            05  FILLER        PIC  X(4)   VALUE SPACES.
            05  ADDR-CODE   PIC  9(6).
            05  FILLER        PIC  X(30)  VALUE SPACES.
    *
    PROCEDURE   DIVISION.
          SORT  TEST-SORT-FILE
                 ON   ASCENDING  KEY  EMP-NAME  OF SORT-RECORD
                       DESCENDING KEY  EMP-CODE  OF SORT-RECORD
                 USING   TEST-INPUT-FILE
                 GIVING   TEST-OUTPUT-FILE.
          STOP  RUN.
```

该程序完整地实现了数据排序的功能。程序中所定义的排序输入文件为TEST-INPUT-FILE，排序输出文件为TEST-OUTPUT-FILE，排序中间文件则为通过SD语句定义的TEST-SORT-FILE。

如果假设排序输入文件TEST-INPUT-FILE中的数据内容如下：

```text
    1235    ZHU BO                    WU HAN          430074
    1024    WU GUO JUN                BEI JING        100085
    1346    ZHANG XIANG               SHEN ZHEN       518057
    1005    XIE FEI                   WU HAN          430023
    1253    XIE FEI                   WU HAN          430022
```

则该程序执行后，排序输出文件TEST-OUTPUT-FILE中将有如下数据：

```text
    1024    WU GUO JUN                BEI JING        100085
    1253    XIE FEI                   WU HAN          430022
    1005    XIE FEI                   WU HAN          430023
    1346    ZHANG XIANG               SHEN ZHEN       518057
    1235    ZHU BO                    WU HAN          430074
```

实际上，该程序用于排序的核心代码就是过程部中的SORT语句，语句如下：

```text
          SORT  TEST-SORT-FILE
                ON   ASCENDING  KEY  EMP-NAME  OF SORT-RECORD
                      DESCENDING KEY  EMP-CODE  OF SORT-RECORD
                USING   TEST-INPUT-FILE
                GIVING   TEST-OUTPUT-FILE.
```

该语句对应的功能分别如下：

- 指定排序输入文件为TEST-INPUT-FILE。
- 指定排序输出文件为TEST-OUTPUT-FILE。
- 指定排序中间文件为TEST-SORT-FILE。
- 指定排序中的第一关键字为SORT-RECORD记录中的EMP-NAME数据项。
- 指定第一关键字的排序方式为升序。
- 指定排序中的第二关键字为SORT-RECORD记录中的EMP-CODE数据项。
- 指定第二关键字的排序方式为降序。

根据其现实意义，该程序的处理过程如下：

1．指定员工信息文件TEST-INPUT-FILE中的数据为原始数据。

2．以原始数据记录中的员工姓名作为第一关键字，并按照升序排序。

3．以原始数据记录中的员工工号作为第二关键字，并按照降序排序。

4．将排序后的信息输出保存到TEST-OUT-FILE中。

该程序中的排序输入文件里的内容和前面所讲排序基本概念中用到的文件一致。并且，本程序中指定的排序关键字及其排序方式也和7.1.1节中的第3个排序例子是等同的。因此，本程序最终得到的排序结果也和7.1.1节中的第3个排序例子所得到的结果是一致的。

以上结合具体实例详细说明了在COBOL中是如何进行文件数据的排序的。可以看到，在实际排序中对于文件的定义以及SORT语句的使用是最重要的。

此外还需补充的一点是，当排序中包含多个关键字，并且每一关键字的排序方式相同时，也<span id="text00011.html_pg142"></span> 可简化编码。此时不必写明每一关键字所对应的排序方式，而只用指明第一个关键字的排序方式便可。例如以下代码便将员工姓名、员工住址、员工工号分别作为第一、二、三关键字进行排序。并且，所有关键字的排序方式都为升序。该段代码如下：

```text
    SORT  TEST-SORT-FILE
                ON   ASCENDING  KEY  EMP-NAME  OF SORT-RECORD
                                        EMP-ADDR  OF SORT-RECORD
                                        EMP-CODE  OF SORT-RECORD
                USING   TEST-INPUT-FILE
                GIVING   TEST-OUTPUT-FILE.
```

最后，关于数据的排序，还有以下几点需要注意：

- 在OS/390和VM平台上使用COBOL进行排序时，必须具有IBM授予的DFSORT或相关权限。
- 数据排序中用到的排序输入文件、排序输出文件以及排序中间文件所定义的组织形式必须一致。
- 在完成排序之后，可使用包含有序数据的排序输出文件进行打印报表或者数据合并等操作。此时，必须重新打开排序输出文件，并读取其中的数据以进行处理。
- 除使用COBOL中的SORT语句对文件数据进行排序外，也可使用JCL中的实用程序进行排序。现行的很多代码都用JCL或者SHELL当中的排序处理。

<a id="text00011.html_hh3-114"></a>

### 7.2.5　编写排序中的输入处理过程

排序中的输入处理过程用于在排序之前对输入的原始数据进行处理。其主要有以下3点用途：

- 在正式排序之前，对从排序输入文件中读入的原始数据进行筛选或者处理。例如，若读入的一组数据为包含正负数在内的整型数据，可令其只对其中的正数进行排序。或者，对所有数据进行乘方运算后再将其进行排序。
- 将程序中其他地方读入的数据作为排序的输入数据。
- 将工作存储节中的数据作为排序的输入数据。

在实际程序中，输入处理过程是通过SORT语句中的短语INPUT PROCEDURE表示的。例如，下面这段代码就使用输入处理过程将工作存储节中的数据作为排序的输入数据。代码如下：

```cobol
     DATA  DIVISION.
     FILE  SECTION.
     SD  SORT-PROC-FILE.
     01   SORT-PROC-REC.
          05   S-KEY      PIC X(5).
          05   S-DATA     PIC X(75).
     FD   OUT-FILE.
     01   OUT-REC.
          05   OUT-KEY   PIC X(5).
          05   OUT-DATA  PIC X(75).
    *
     WORKING-STORAGE SECTION.
     01   WS-REC.
          05   WS-KEY     PIC X(5).
          05   WS-DATA    PIC X(75).
    *
     PROCEDURE  DIVISION.
           SORT  SORT-PROC-FILE
               ON  ASCENDING  KEY  S-KEY
               INPUT  PROCEDURE  SORT-INPUT-PROC  /*此处指明输入处理过程*/
               GIVING  OUT-FILE.
            STOP RUN.
    *
     SORT-INPUT-PROC.
           PERFORM   UNTIL  WS-KEY = ‘00000’
              ACCEPT  WS-REC
              RELEASE  SORT-PROC-REC   FROM  WS-REC
           END-PERFORM.
```

以上代码将工作存储节中的数据作为排序的输入数据进行排序。关于此处的输入处理过程，有以下两点需要注意：

- 由于此处已指定了工作存储节中的数据为排序的输入数据，因此不需再另行指定排序输入文件。
- 在此处的输入处理过程中，关键需要使用RELEASE FROM语句将输入数据释放到排序过程中。

<a id="text00011.html_hh3-115"></a>

### 7.2.6　编写排序中的输出处理过程

与输入处理过程对应，排序中的输出处理过程主要用于对排序后的结果数据进行处理。通常有以下3种方式：

- 选择部分结果数据写入到排序输出文件中。例如，对一组字符串数据进行排序后，可只将其中首字母为A的数据写入到排序输出文件中。
- 对排序后的结果数据进行处理后再将其写入到排序输出文件中。例如，对于上面字符串数据的排序，可将结果数据中所有字母A转换为B后再进行写入。
- 将排序后的结果数据输出到其他位置。例如，可以将其输出到显示屏上。

在实际程序中，输出处理过程是通过SORT语句中的短语OUTPUT PROCEDURE表示的。例如，下面这段代码就使用输出处理过程将排序后的结果数据在显示屏上进行输出。代码如下：

```cobol
     DATA  DIVISION.
     FILE  SECTION.
     SD  SORT-PROC-FILE.
     01   SORT-PROC-REC.
          05   S-KEY      PIC X(5).
          05   S-DATA     PIC X(75).
     FD   IN-FILE.
     01   IN-REC.
          05   IN-KEY   PIC X(5).
          05   IN-DATA  PIC X(75).
    *
     WORKING-STORAGE SECTION.
```

<span id="text00011.html_pg144"></span>  

```cobol


     01   WS-REC.
          05   WS-KEY     PIC X(5).
          05   WS-DATA    PIC X(75).
     01   END-OF-RECORDS    PIC X  VALUE  ’N’.
    *
     PROCEDURE  DIVISION.
           SORT  SORT-PROC-FILE
                ON  ASCENDING  KEY  S-KEY
                USING IN-FILE
                OUTPUT  PROCEDURE  IS   SORT-OUTPUT-PROC.  /*此处指明输出处理过程*/
            STOP RUN.
    *
     SORT-OUTPUT-PROC.
          RETURN  SORT-PROC-FILE
            AT END
              SET  END-OF-RECORDS  TO  TRUE.
          PERFORM  UNTIL  END-OF-RECORDS
                 DISPLAY  ‘SORTED-REC :’  SORT-PROC-REC
                 RETURN  SORT-PROC-FILE
                  AT  END
                     SET  END-OF-RECORDS  TO  TRUE
           END-PERFORM.
```

关于排序中的输出处理过程，还有以下几点需要注意：

- 在排序输出处理过程中，至少需要包含一条RETURN语句。RETURN语句使每一条排序后的记录能够被输出处理过程所使用。RETURN语句作用于排序中间文件，就好比READ语句作用于输入文件。
- 可以使用RETURN INTO语句替代RETURN语句。当使用RETURN INTO语句时，记录将返回到工作存储节或一块用于输出的区域。
- 在RETURN语句中，可以使用AT END或者END-RETURN短语指明返回结束后的操作。其中AT END短语表示在所有记录RETURN完毕后执行其后的操作；END-RETURN短语则相当于一个强制终止符，此处直接结束RETURN操作，并执行其后的操作。

<a id="text00011.html_hh3-116"></a>

### 7.2.7　包含输入／输出处理过程的SORT语句排序

前面分别介绍了排序中的输入／输出处理过程是如何编写的。在实际的应用中，这两种处理过程经常一起使用，下面给出具体实例。

仍然以此前的员工信息文件为例，此处在原有的基础上，新增一个员工状态的数据项。假设新的员工信息文件内容如下：

```text
    1235    ZHU BO              WU HAN           430074      A
    1024    WU GUO JUN          BEI JING         100085      A
    1346    ZHANG XIANG         SHEN ZHEN        518057      N
    1005    XIE FEI             WU HAN           430023      A
    1253    XIE FEI             WU HAN           430022      A
    1028    ZHENG GANG          BEI JING         100085      N
    1204    ZOU LI QIANG        SHANG HAI        201620      A
    1536    LING CHEN           BEI JING         100080      N
    1791    TIAN BO             SHANG HAI        201821      N
```

<span id="text00011.html_pg145"></span>

本例要求仅对员工状态信息为“A”的员工记录数据进行排序。同时，在排序完成后，要求将所有的员工姓名转换为用小写字母表示，最后再写入排序输出文件中。排序要求以员工姓名作为第一关键字，员工工号作为第二关键字，全部用升序排列。则实现以上功能的完整程序代码如下：

```cobol
    IDENTIFICATION  DIVISION.
    PROGRAM-ID.  ADVANCE-SORT-PROG.
    AUTHER.      XXX.
    *
    ENVIRONMENT  DIVISION.
    INPUT-OUTPUT  SECTION.
    FILE-CONTROL.
       SELECT  TEST-INPUT-FILE
                ASSIGN TO S-SYSIN.
       SELECT  TEST-OUTPUT-FILE
                ASSIGN TO S-SYSOUT.
       SELECT  TEST-SORT-FILE
                ASSIGN TO S-SORT.
    *
    DATA  DIVISION.
    FILE SECTION.
    SD  SORT-WORK-FILE.
          RECORD  CONTAINS 80 CHARACTERS
          DATA   RECORD  IS  SORT-RECORD.
     01   SORT-RECORD.
            05  EMP-CODE    PIC  9(4).
            05  FILLER        PIC  X(4)   VALUE SPACES.
            05  EMP-NAME    PIC  X(17).
            05  FILLER        PIC  XXX    VALUE SPACES.
            05  EMP-ADDR    PIC  X(12).
            05  FILLER        PIC  X(4)    VALUE SPACES.
            05  ADDR-CODE   PIC  9(6).
            05  FILLER        PIC  X(4)    VALUE SPACES.
            05  EMP-STATE    PIC  X.
            05  FILLER        PIC   X(25)  VALUE SPACES.
    *
     FD   IN-FILE.
     01   INPUT-RECORD.
            05  EMP-CODE    PIC  9(4).
            05  FILLER        PIC  X(4)    VALUE SPACES.
            05  EMP-NAME    PIC  X(17).
            05  FILLER        PIC  XXX    VALUE SPACES.
            05  EMP-ADDR    PIC  X(12).
            05  FILLER        PIC  X(4)    VALUE SPACES.
            05  ADDR-CODE   PIC  9(6).
            05  FILLER        PIC  X(4)    VALUE SPACES.
            05  EMP-STATE   PIC  X.
            05  FILLER        PIC  X(25)   VALUE SPACES.
    *
     FD   OUT-FILE.
     01   OUTPUT-RECORD.
            05  EMP-CODE    PIC  9(4).
            05  FILLER        PIC  X(4)    VALUE SPACES.
            05  EMP-NAME    PIC  X(17).
            05  FILLER        PIC  XXX    VALUE SPACES.
            05  EMP-ADDR    PIC  X(12).
            05  FILLER        PIC  X(4)    VALUE SPACES.
            05  ADDR-CODE   PIC  9(6).
            05  FILLER        PIC  X(4)    VALUE SPACES.
            05  EMP-STATE   PIC  X.
            05  FILLER        PIC  X(25)   VALUE SPACES.
    *
    PROCEDURE   DIVISION.
          SORT  SORT-WORK-FILE
                ON   ASCENDING  KEY  EMP-NAME  OF SORT-RECORD
                                          EMP-CODE  OF SORT-RECORD
                INPUT  PROCEDURE  IS  IN-PROC-01  THRU  IN-PROC-EXIT
                INPUT  PROCEDURE  IS  OUT-PROC-01  THRU  OUT-PROC-EXIT
          STOP  RUN.
    *
     IN-PROC-01.
            OPEN  INPUT  IN-FILE.
     IN-PROC-02.
            READ  IN-FILE
                AT END   GO TO IN-PROC-EXIT
            END-READ.
            IF  EMP-STATE OF INPUT-RECORD  NOT = ‘A’
                GO TO IN-PROC-02
             END-IF.
             RELEASE  SORT-RECORD  FROM  INPUT-RECORD.
             GO TO  IN-PROC-02.
     IN-PROC-EXIT.
             CLOSE  IN-FILE.
    *
     OUT-PROC-01.
            OPEN  OUTPUT  OUT-FILE.
     OUT-PROC-02.
            RETURN  SORT-WORK-FILE
               AT END
                 SET  END-OF-RECORDS  TO TRUE.
            PERFORM  UNTIL  END-OF-RECORDS
               WRITE   OUTPUT-RECORD  FROM  SORT-RECORD
               MOVE  FUNCTION  LOWER-CASE(EMP-NAME OF SORT-RECORD)
                   TO  EMP-NAME OF OUTPUT-RECORD
               RETURN  SORT-WORK-FILE
                  AT END
                     SET  END-OF-RECORDS  TO TRUE
            END-PERFORM.
     OUT-PROC-EXIT.
            CLOSE  OUT-FILE.
```

以上程序执行后，在其指定的排序输出文件OUT-FILE中将有如下数据记录。

```text
    1024    wu guo jun                 BEI JING       100085       A
    1005    xie fei                    WU HAN         430023       A
    1253    xie fei                    WU HAN         430022       A
    1235    zhu bo                     WU HAN         430074       A
    1204    zou li qiang               SHANG HAI      201620       A
```

该段程序综合应用了排序中的输入处理过程和输出处理过程。其中输入处理过程主要用于从输入的员工信息数据中筛选出人员状态为“A”的数据进行排序；输出处理过程将排序后的员工信息中的员工姓名数据项转换为小写字母表示。该实例既可作为对输入／输出处理过程知识的一个回顾与扩充，也可作为对数据排序技能的一个巩固和提高。

<a id="text00011.html_hh2-117"></a>

## 7.3　数据的合并

数据的合并通常在数据排序的基础上使用，其文件的定义、处理过程也和数据排序类似。本节在讲解完数据排序的基础上，简略地讲解数据的合并。在学习数据的合并时，可对照前面所讲的数据的排序，以便更好地理解。

<a id="text00011.html_hh3-118"></a>

### 7.3.1　指定合并输入／输出文件

合并同排序一样，也有3种相关文件。这3种相关文件分别为合并输入文件、合并输出文件以及合并中间文件。其中合并中间文件的定义及使用同排序中间文件几乎完全一致。因此，此处只讲解如何指定合并输入文件与合并输出文件。

#### 1．指定合并输入文件

合并输入文件也是通过USING短语进行指定的。但需要注意的是，对于合并而言，其输入文件至少应指定两个。并且，这些文件中的数据应该已经是排序过的，为有序数据。下面是合并输入文件的指定方式：

```text
       MERGE  merge-file-name
           ON   ASCENDING  KEY  key-name
           USING    in-file-one  in-file-two  …    /*此处指定合并输入文件*/
           GIVING   out-file.
```

此处还需注意的是，合并输入文件是不能被指定为排序中间文件或者合并中间文件的。实际上，用于数据排序的排序输入文件同样也是有此要求的。只是在数据合并中，这一点往往更容易被忽略掉。

总之，关于数据合并中的合并输入文件，主要有以下几点需要注意：

- 合并输入文件通过MERGE语句中的USING短语进行指定。
- 合并输入文件应该指定两个及两个以上文件，不能只指定一个文件作为合并输入文件。

<span id="text00011.html_pg148"></span>

- 合并输入文件中的数据应该为有序数据。
- 不能指定通过SD语句定义的排序中间文件或者合并中间文件为合并输入文件。

#### 2．指定合并输出文件

合并输出文件是通过MERGE语句中的GIVING短语所指定的。合并输出文件既可以只指定一个，也可以同时指定多个。该文件的指定方式如下：

```text
    MERGE  merge-file-name
           ON   ASCENDING  KEY  key-name
           USING    in-file-one  in-file-two  …
           GIVING   out-file. /*此处指定合并输出文件*/
```

关于合并输出文件，需要注意的是，当对该文件进行写入时，输入文件并不会被关闭。因此，不能将同一文件同时指定为合并输入文件与合并输出文件。例如，下面这段代码所指定的合并输出文件EMP-FILE-ONE，同时也是合并输入文件中的一个。因此，这种指定方式是**错误** 的。该代码如下：

```text
    MERGE  TEST-MERGE-FILE
           ON   ASCENDING  KEY  EMP-CODE
           USING    EMP-FILE-ONE  EMP-FILE-TWO
           GIVING    EMP-FILE-ONE.  /*错误，不能将同一文件同时指定为合并输入和输出文件*/
```

补充说明下，该方式在使用SORT语句进行的数据排序中则是允许的。因为在排序中对输出文件进行写入时，输入文件是关闭的。例如，以下代码便是正确的：

```text
    SORT  TEST-SORT-FILE
           ON   ASCENDING  KEY  EMP-CODE
           USING    EMP-FILE
           GIVING    EMP-FILE.
```

<a id="text00011.html_hh3-119"></a>

### 7.3.2　编写合并中的输出处理过程

合并中输出处理过程的编写同排序中输出处理过程的编写基本类似。在数据合并中，输出处理过程是通过MERGE语句里的OUTPUT PROCEDURE短语所指定的。下面为一段包含有输出处理过程的数据合并操作代码：

```cobol
        MERGE  TEST-MERGE-FILE
           ON   ASCENDING  KEY  EMP-CODE
           USING    EMP-FILE-ONE  EMP-FILE-TWO
           OUTPUT  PROCEDURE IS    TEST-MERGE-PROC.  /*此处指定输出处理过程*/
     …
     TEST-MERGE-PROC.
        RETURN TEST-MERGE-FILE
          AT END SET END-OF-RECORDS TO TRUE
        …
```

此外需要补充说明的一点是，该处理过程也可通过THRU短语指定多个处理步骤。实际上，这在之前的包含有输入／输出处理过程的排序综合应用例子中已使用过。此方式的输出处理过程代码如下：

<span id="text00011.html_pg149"></span>

```cobol
    MERGE  TEST-MERGE-FILE
           ON   ASCENDING  KEY  EMP-CODE
           USING    EMP-FILE-ONE  EMP-FILE-TWO
           OUTPUT  PROCEDURE IS    MERGE-PROC-01  THRU  MERGE-PROC-EXIT.
     …
     MERGE-PROC-01.
        do something
        …
    MERGE-PROC-02.
        do something else
    …
    MERGE-PROC-EXIT.
        do something to end the procedure
```

最后需要强调的一点是，在数据合并中的输出处理过程里，通常也需要用到RETURN语句。这里的RETURN语句的语法格式与SORT语句中的语法格式相同。该语句在此处主要用于按顺序将读入的每条记录放入合并中间文件中用于合并。

<a id="text00011.html_hh3-120"></a>

### 7.3.3　使用MERGE语句进行合并

使用MERGE语句对数据进行合并同使用SORT语句对数据进行排序基本类似。下面，结合在合并基本概念这一小节中所举的例子进行讲解。

仍然令记录大型机从业人员信息的其中一个文件IN-FILE-ONE中的数据如下：

```text
    001000    WANG WEI        IBM CDL          2003/06/01
    001003    YU ZHU          EDS              2007/07/05
    001008    ZHENG JI        CSTS             2005/09/08
    001010    LI QIANG        IBM CSDL         2007/06/08
    001025    JIANG TAO       IBM ISSC         2006/11/20
```

另一个记录大型机从业人员信息的文件IN-FILE-TWO中的数据如下：

```text
    001004    WANG WEI        IBM TSS           2002/06/20
    001007    YU ZHU          FDI               2004/07/12
    001012    ZHENG JI        ISTC              2007/09/15
```

下面这个程序将以上两个文件中的数据进行合并。其中合并关键字为人员编号数据项，合并顺序为升序。合并后所生成的文件名为OUT-FILE。该程序完整代码如下：

```cobol
    IDENTIFICATION  DIVISION.
    PROGRAM-ID.  MERGE-TEST-PROG.
    AUTHER.      XXX.
    *
    ENVIRONMENT  DIVISION.
    INPUT-OUTPUT  SECTION.
    FILE-CONTROL.
       SELECT  IN-FILE-ONE  ASSIGN TO S-SYSIN-1.
       SELECT  IN-FILE-TWO  ASSIGN TO S-SYSIN-2.
       SELECT  OUT-FILE   ASSIGN TO S-SYSOUT.
       SELECT  TEST-MERGE-FILE  ASSIGN TO S-MERGE.
    *
```

<span id="text00011.html_pg151"></span>  

```cobol


    DATA  DIVISION.
    FILE SECTION.
    SD  TEST-MERGE-FILE.
          RECORD  CONTAINS 80 CHARACTERS
          DATA   RECORD  IS  SORT-REC.
     01   SORT-REC.
            05  MEM-CODE    PIC  9(6).
            05  FILLER        PIC  X(4)   VALUE SPACES.
            05  MEM-NAME    PIC  X(17).
            05  FILLER        PIC  XXX   VALUE SPACES.
            05  MEM-COMP    PIC  X(17).
            05  FILLER        PIC  XXX   VALUE SPACES.
            05  ON-BOARD    PIC  X(10).
            05  FILLER        PIC  X(20)  VALUE SPACES.
     FD   IN-FILE-ONE.
     01   IN-REC-ONE.
            05  MEM-CODE    PIC  9(6).
            05  FILLER        PIC  X(4)   VALUE SPACES.
            05  MEM-NAME    PIC  X(17).
            05  FILLER        PIC  XXX   VALUE SPACES.
            05  MEM-COMP    PIC  X(17).
            05  FILLER        PIC  XXX   VALUE SPACES.
            05  ON-BOARD    PIC  X(10).
            05  FILLER        PIC  X(20)  VALUE SPACES.
     FD   IN-FILE-TWO.
     01   IN-REC-TWO.
            05  MEM-CODE    PIC  9(6).
            05  FILLER        PIC  X(4)   VALUE SPACES.
            05  MEM-NAME    PIC  X(17).
            05  FILLER        PIC  XXX   VALUE SPACES.
            05  MEM-COMP    PIC  X(17).
            05  FILLER        PIC  XXX   VALUE SPACES.
            05  ON-BOARD    PIC  X(10).
            05  FILLER        PIC  X(20)  VALUE SPACES.
     FD   OUT-FILE.
     01    OUT-REC.
            05  MEM-CODE    PIC  9(6).
            05  FILLER        PIC  X(4)   VALUE SPACES.
            05  MEM-NAME    PIC  X(17).
            05  FILLER        PIC  XXX   VALUE SPACES.
            05  MEM-COMP    PIC  X(17).
            05  FILLER        PIC  XXX   VALUE SPACES.
            05  ON-BOARD    PIC  X(10).
            05  FILLER        PIC  X(20)  VALUE SPACES.
    *
    PROCEDURE   DIVISION.
           MERGE  TEST-MERGE-FILE
                ON   ASCENDING  KEY  MEM-CODE  OF SORT-REC
                USING   IN-FILE-ONE   IN-FILE-TWO
                GIVING   OUT-FILE.
           STOP  RUN.
```

该程序执行后，输出文件OUT-FILE中的数据应该如下：

```text
    001000    WANG WEI        IBM CDL        2003/06/01
    001003    YU ZHU          EDS            2007/07/05
    001004    WANG WEI        IBM TSS        2002/06/20
    001007    YU ZHU          FDI            2004/07/12
    001008    ZHENG JI        CSTS           2005/09/08
    001010    LI QIANG        IBM CSDL       2007/06/08
    001012    ZHENG JI        ISTC           2007/09/15
    001025    JIANG TAO       IBM ISSC       2006/11/20
```

由此可见，数据的合并处理同数据的排序处理基本类似。对于合并同排序的区别与联系，可简单地归纳为如下这几条：

- 数据的合并使用MERGE语句；数据的排序使用SORT语句。
- 合并输入文件至少有两个；排序输入文件通常则为一个。
- 合并输入文件中的数据必须为有序数据；排序输入文件中的数据通常为无序数据。
- 合并中只能有输出处理过程；排序中既可有输出处理过程，也可有输入处理过程。
- 合并与排序中通常都具有合并／排序输入输出文件以及合并／排序中间文件。以上3种文件在合并与排序中的定义方式是相同的。并且，每种文件之间的组织结构也应该是相同的。

<a id="text00011.html_hh2-121"></a>

## 7.4　小结

本章主要介绍了COBOL的数据排序和合并功能。此处所说的排序与合并指的是通过特定语句实现的相应功能，而并不是通常所说的算法。

数据的排序主要通过SORT语句实现。关于数据的排序，需要掌握如何使用SD语句定义排序中间文件；如何通过SORT语句中的USING短语和GIVING短语指定排序输入／输出文件；能够使用完整的SORT语句进行基本的数据排序。同时，还应该掌握如何编写排序中所用到的输入/输出处理过程；以及通过SORT语句，并综合应用排序中的输入／输出过程完成相对较复杂的数据排序。

数据的合并在很大程度上与数据的排序类似。数据的合并同样也需要指定合并中间文件及输入／输出文件；也需要编写合并中的输出处理过程；同时使用MERGE语句完成基本的合并功能。

最后，在现行的代码编写风格中，已经很少直接在程序中使用SORT语句了，一般在IBM环境中用JCL实现，其他的环境可以用SHELL来实现。

<a id="text00011.html_hh3-122"></a>

### 习题

1．数据的排序需要注意哪些地方？

2．排序跟合并有什么相同点与不同点？

</div>

<span id="text00012.html"></span>

<a id="text00012.html_chapter"></a>

<div class="chapter">

# 第8章　COBOL中的表

表是一组存储在连续空间上的相似数据的集合。表有一个最重要的功能，就是能对数据进行查找。本章首先介绍表的概念和用途，并重点介绍几类具有典型结构的表。同时，还将介绍使用表进行数据查找的一些常用方式和语句。

<a id="text00012.html_hh2-123"></a>

## 8.1　认识表

表最基本的用途是方便程序员的开发工作，提高程序执行效率，同时方便数据的查找。本节主要介绍表的基本概念和用途。同时，在最后还会简单介绍一下几类具有典型结构的表的一般概念。

<a id="text00012.html_hh3-124"></a>

### 8.1.1　为什么要使用表

- COBOL语言主要应用于大型高端领域的开发，如国内的金融银行业。因此，需要实现对于大量数据的处理。然而在实际应用中，这些大量的数据往往很多都是有联系性和相似性的。早期由于没有使用数据库，很多都用文件来代替数据库，因此需要用表的结构处理数据。将这些有着联系性和相似性的数据作为一个整体来进行处理，主要有以下两大好处：减少代码编写量；极大地方便程序员的开发工作。
- 优化数据操作，提高程序执行效率。

将有着相似属性的数据作为一个整体来进行处理的方式，实际上正是引入表这样一个机制的初衷。在实际应用中，基于以上概念所产生的表最主要的用途是对数据进行查找。

<a id="text00012.html_hh3-125"></a>

### 8.1.2　什么是表

表就是一组存储在连续空间上的相似数据的集合。所有这些数据被指定为一个名称，即表的一个条目名。以下是一个表的典型结构：

```cobol
    01  EXAMPLE-TABLE-ONE.                      /*表的名称*/
        05  TABLE-COL  OCCURS 5  TIMES.          /*表的一列，共重复5列*/
            10  TABLE-ITEM-1     PIC X(1).      /*表的第一个条目*/
            …                                   /*省略表的其他条目*/
            10  TABLE-ITEM-N     PIC X(3).      /*表的最后一个条目*/
```

由以上代码可看出，表这种数据结构主要是通过OCCURS语句创建的。关于OCCURES语句，将在后面进行更详细的讲解。表的一列包含了表的所有条目。当表中仅有一个条目时，则不需要定义表的列，而直接由条目取代。在该情况下表的定义如下：

<span id="text00012.html_pg153"></span>

```cobol
    01  EXAMPLE-TABLE-TWO.                       /*表的名称*/
        05  TABLE-ITEM     PIC X(5).             /*表的条目*/
                           OCCURES 3 TIMES.      /*该条目重复3次*/
```

<a id="text00012.html_hh3-126"></a>

### 8.1.3　表的基本用途

表的基本用途是减少代码编写量，优化数据操作，便于数据查找。对于如何通过表减少代码编写量和优化数据操作，下面将结合一个简单实例进行具体讲解。

在银行系统的应用软件中，一个类似于零存整取的系统是十分常见的。下面我们以最单纯的零存整取系统为基本模型，不考虑利率和税率等。并假设存取时间为一年，同时只涉及每个月的存款额这样一个数据项。

为更好地体现出使用表机制的优势，我们可以针对不使用表和使用表这两种情况分别进行讨论。通过对比，可以更直观地理解表的用途。下面对这两种情况作详细介绍。

#### 1．不使用表的情况

在不使用表的情况下，通常将得到下面这样一组数据定义：

```cobol
    01  ANNUAL-DEPOSIT-DATA.                /*年度存款数据，是一个01级数据。*/
        05  JAN-DEPOSIT       PIC 9(5).     /*一月份存款数据，是一个05级数据。*/
        05  FEB-DEPOSIT       PIC 9(5).     /*二月份存款数据，是一个05级数据。*/
        05  MAR-DEPOSIT      PIC 9(5).      /*三月份存款数据，是一个05级数据。*/
        …                                   /*省略四月份到十一月份的存款数据*/
        05  DEC-DEPOSIT       PIC 9(5)      /*十二月份存款数据，是一个05级数据。*/
```

然而，这样一种定义方式在实际应用中是存在着很多不足之处的，分别列举如下：

- 在COBOL中的数据部中编写以上这段定义的完整代码就是一项费时费力并且相当枯燥的工作。
- 以上只是假设存取时间为一年，并且只包含月存款额这样一个数据，实际中往往并不是这样的。例如某人的存取时间为十年，那么依照以上这种定义方式，就不仅仅是12条PIC语句了，而是120条PIC语句。同时，在实际操作中每个月所涉及的数据也不可能只包含存款额一项数据，至少还要包括一些利息额、税款，等等。这样，即使存取时间仅为一年，在定义中也不只有12条PIC语句了。
- 在COBOL程序的过程部里对通过以上方式定义的数据进行处理也是件十分麻烦的事情。最常见的是，比如用之前讲到的EVALUATE语句对该组数据进行处理，这时就需要对应地在其后添加12个WHEN子句来完成操作了。

#### 2．使用表的情况

仔细分析表的定义，可以看到若要形成一个表，必须具备以下两个基本条件：

- 数据存储在连续空间上。
- 所有数据具有相同的数据类型（即相似数据）。

每个月的存款额是依据月份顺序来安排的，在内存中显然应该将其存储在一片连续的存储空间上。这样，该数据结构就实现了第一个条件。

对于每个月所存入的金额这样一个数据类型，月和月之间必然具有相似的属性。结合前面不使用表机制所定义的月存款额，可以看到这些数据都有着相同的数据类型——PIC9（5）。于是，<span id="text00012.html_pg154"></span> 该数据结构又实现了第二个条件。

实现建立表的两个基本条件后，便可重新将以上数据定义为一个表，代码如下：

```cobol
    01  ANNUAL-DEPOSIT-TABLE.
        05  DEPOSITS         PIC 9(5)
                             OCCURES 12 TIMES.
```

对于该代码，说明如下：

- ANNUAL-DEPOSIT-TABLE。年度存款数据，是一个01级数据，同时也是该表的名称。
- DEPOSITS。每个月存款数据，是一个05级数据，同时也是该表的一个条目。
- OCCURES 12 TIMES。重复出现12次。
- PIC 9(5)。每个月的存款数据类型，为5个单位长度的数值数据类型。

这种方式的定义，和之前没有使用表机制的定义在本质上是等同的。引入了表的机制后，将大大方便程序员的开发工作，同时也方便了数据处理，提高了程序运行效率。

<a id="text00012.html_hh3-127"></a>

### 8.1.4　几类具有典型结构的表

由表的基本概念发展开来，在COBOL中有几类具有典型结构的表。这几类具有典型结构的表在大体上可分为下标表和索引表两大类。另外，根据表的重复次数定义又有定长表和变长表。此外，表还允许嵌套，因此还有嵌套表。这几类表均符合表的基本定义，都是一组连续存储的相似数据的集合。但每种类型的表在此基础上又各有特色。以下几种类型的表两两之间各自存在排它性，即一个表不可能同时为此两种类型的表。

- 下标表和索引表
- 定长表和变长表

其余各表之间都是并行的。例如一个表可同时为嵌套表和索引表，或同时为定长表、下标表和嵌套表等。

对于下标表，本章将主要介绍OCCURS语句、PERFORM VARYING语句和FUNCTION语句。并且，该部分内容还将涉及下标的基本概念和表的初始化。最后，还将介绍COBOL中3种基于表的典型数据查找方式，即直接查找方式、顺序查找方式和二分查找方式。

<a id="text00012.html_hh2-128"></a>

## 8.2　下标表

下标表为通过下标组织和访问表中定义的数据条目的表。此种类型的表是最常见的表，其他各种类型的表的结构可以说都是由该表的结构派生而来的。这里讲的基本都是下标表。

<a id="text00012.html_hh3-129"></a>

### 8.2.1　如何定义下标表

在COBOL中，下标相当于各数据在表中的编号。因此，下标表的定义方式，同上节中表的定义方式类似。这里不妨继续延用上节的例子，则下标表的结构定义如下：

```cobol
    01  ANNUAL-DEPOSIT-TABLE.
        05  DEPOSITS         PIC 9(5)
                            OCCURES 12 TIMES.
```

<span id="text00012.html_pg155"></span>

此外，由于是下标表，因此还需再定义一个下标。下标名称可任意指定，但通常是在对应的表的条目后加上SUB，以利区分。定义语句如下：

```cobol
    05  DEPOSITS-SUB    PIC 99     USAGE IS COMP.
```

将下标定义语句加入到表的基本结构定义语句中就可定义一个下标表了。对于上节零存整取系统的例子而言，完整的下标表的定义语句如下：

```cobol
    01  ANNUAL-DEPOSIT-TABLE.
        05  DEPOSITS         PIC 9(5)
                            OCCURES 12 TIMES.
        05  DEPOSITS-SUB     PIC 99     USAGE IS COMP.
```

这里，ANNUAL-DEPOSIT-TABLE是该下标表的名称；DEPOSITS是该表的一个条目名，其中共包括12个相似数据；DEPOSITS-SUB是该表的下标。

<a id="text00012.html_hh3-130"></a>

### 8.2.2　下标的作用

前面已经讲过，在表中，相似数据被指定为同一个名称，作为表的一个条目。那么，如何访问这些拥有同一个名称的不同数据呢？这里就要用到下标了。下标相当于表中各数据的编号，以此指定和访问表中定义的各项数据。这可以跟其他的语言数组做比较。

仍然通过上例进行讲解。对应上面定义的下标表，原始数据结构即在8.1.3节中“不使用表的情况”下的定义，代码如下：

```cobol
    01  ANNUAL-DEPOSIT-DATA.
        05  JAN-DEPOSIT       PIC 9(5).
        05  FEB-DEPOSIT       PIC 9(5).
        05  MAR-DEPOSIT       PIC 9(5).
        …
        05  DEC-DEPOSIT       PIC 9(5)
```

当使用此前定义的下标表来访问上面定义的不同月份的存款额时，就需要用到下标了。访问不同月份存款额所对应的含有不同下标的条目依次如下：

- 访问JAN-DEPOSIT对应于DEPOSITS（1）
- 访问FEB-DEPOSIT对应于DEPOSITS（2）
- 访问MAR-DEPOSIT对应于DEPOSITS（3）
- ……
- 访问DEC-DEPOSIT对应于DEPOSITS（12）

在本例中的下标表里已定义了下标，即DEPOSITS-SUB。因此，通常使用DEPOSITS-SUB变量保存1～12这12个数字，以访问所对应的不同月份的数据。

使用下标DEPOSITS-SUB访问数据，也就是将表的数据条目和下标相组合。组合后形成的表示方式如下：

```text
    DEPOSITS（DEPOSITS-SUB）
```

该表示方式可被看作是一项独立的数据，如某一个月的存款额等。DEPOSITS-SUB根据定义为不超过两位数字的整数。当DEPOSITS-SUB为5时，以上数据就为5月份的存款额；当DEPOSITS-SUB为10时，以上数据就为10月份的存款额，依次类推。

<span id="text00012.html_pg156"></span>

这样，通过在数据条目后使用下标，就可以访问表中任意一项具体的数据了。此外，下标作为一个数值类型的变量，还可以用来指定相关数据项或进行条件判断。

使用下标指定相关数据项，通常是通过“＋”和“－”号实现的。比如，若要比较3月份和5月份存款额的大小，则可通过以下代码进行：

```cobol
    MOVE 3 TO DEPOSITS-SUB
    IF   DEPOSITS（DEPOSITS-SUB）>= DEPOSITS（DEPOSITS-SUB + 2）
         IF  DEPOSITS（DEPOSITS-SUB）> DEPOSITS（DEPOSITS-SUB + 2）
             MOVE 'MARCH' TO MAX-MONTH
         ELSE
             MOVE 'EQUAL' TO MAX-MONTH
         END-IF
    ELSE
         MOVE 'MAY' TO MAX-MONTH
```

该段代码中，首先将“3 " MOVE到下标DEPOSITS-SUB中。这样，表示三月份存款额数据的代码便如下了：

```text
    DEPOSITS（DEPOSITS-SUB）
```

对于5月份的存款额，同样也可以通过这种方式进行表示，但这样就略嫌麻烦。若此前在下标中已保存有数据，则可通过“＋”、“－”号来访问相关数据。本例中由于下标DEPOSITS-SUB已经保存了数字“3”，故可直接表示5月份的数据如下：

```text
    DEPOSITS（DEPOSITS-SUB + 2）
```

这时，DEPOSITS-SUB仍然保存数字“3”。但括号中的下标通过运算已为数字“5”了，表示的是5月份的存款数据。当然，也可先得到5月份的数据，再以5月份的数据为基准得到3月份的数据。实现方式见以下代码，效果和上面的是等同的。这里可以通过一系列的运算，得到我们所需要的下标。

```cobol
    MOVE 5 TO DEPOSITS-SUB
    IF   DEPOSITS（DEPOSITS-SUB - 2）>= DEPOSITS（DEPOSITS-SUB）
         IF  DEPOSITS（DEPOSITS-SUB - 2）> DEPOSITS（DEPOSITS-SUB）
              MOVE 'MARCH' TO MAX-MONTH
         ELSE
             MOVE 'EQUAL' TO MAX-MONTH
         END-IF
    ELSE
         MOVE 'MAY' TO MAX-MONTH
```

<a id="text00012.html_hh3-131"></a>

### 8.2.3　下标的格式要求

关于下标的格式要求，主要有以下几点注意的地方：

- 下标必须为整型数据。
- 下标既可为具体数字，也可为在数据部中定义的一个变量。通过具体数字定义的下标包含在以下示例语句中：

```cobol
        MOVE  DEPOSITS（10）

 TO  PL-DEPOSIT.
```

通过变量定义的下标包含在以下示例语句中：

<span id="text00012.html_pg157"></span>

```cobol
        SUBTRACT  TAX-RATE  FROM  DEPOSITS（DEPOSITS-SUB
）.
```

- 下标可通过输入数据得到。但在实际开发中，通常仍然需要在数据部的工作存储节WORKING-STORAGE中定义。
- 在定义下标时，最好还应在后面加上USAGE IS COMP代码。USAGE IS COMP代码并非必须添加，只是加上后可以提高该数据访问的效率。定义方式如下：

```cobol
        05  DEPOSITS-SUB    PIC 99     USAGE IS COMP

.
```

此处也可将其简写为“COMP”，方式如下：

```cobol
        05  DEPOSITS-SUB    PIC 99    COMP

.
```

- 每个后面跟有OCCURS语句的数据条目都应有相应的下标。如此，定义的一组数据方能通过下标访问到。
- 在定义拥有下标结构的数据时，括号和前面的数据条目名称之间至少应有一个空格。否则，系统会认为其是一个含有括号的非法数据。如下所示：

```text
        DEPOSITS  （DEPOSITS-SUB）
                  ↑
                  此处至少应有一个以上的空格（含一个）
```

最后，关于第④点和第⑥点需要再次强调一下，这两点内容是十分重要的。同时，在初学COBOL进行开发时，也是最容易被忽视的。下面特将此二点要求提取出来，列举如下：

- 在定义下标时，提倡在后面加上USAGE IS COMP代码。不添加该代码亦不会报错，但添加后可以提高该数据访问的效率。
- 在定义拥有下标结构的数据时，括号和前面的数据条目名称之间至少应有一个空格。

<a id="text00012.html_hh2-132"></a>

## 8.3　定义表语句OCCURS

从前面所述可以看到，定义一个表关键是使用OCCURS语句。OCCURS语句定义了表中条目的重复次数。拥有可重复的数据条目结构是表区别于其他数据结构的本质特征。因此，可以直观地根据是否具有OCCURS语句，来判断该数据结构是否为表。

<a id="text00012.html_hh3-133"></a>

### 8.3.1　OCCURS语句的使用方法

OCCURS语句的语法格式如下：

```text
    OCCURS n TIMES.
```

其中，“n”为一个整型数据，其指明了重复的次数。“TIMES”是该语句固定的关键字。OCCURS语句用于在数据部的工作存储节定义表，并且OCCURS不能出现在01级数据类型后。例如，以下代码就错误地使用了OCCURS语句：

```cobol
    01   TEST-TABLE-ONE               OCCURS 5 TIMES.            ← 错误的用法
         05     TEST-ITEM-ONE     PIC  X (3).
         05     TEST-ITEM-TWO     PIC  X (5).
```

这里，TEST-TABLE是一个01级数据，其后是不允许跟OCCURS语句的。通常，应该如下使用OCCURS语句进行表的定义：

<span id="text00012.html_pg158"></span>

```cobol
    01   TEST-TABLE-ONE
         05     TEST-ITEM-ONE     PIC  X (3).     OCCURS 5 TIMES.
         05     TEST-ITEM-TWO     PIC  X (5).     OCCURS 5 TIMES.
```

以上代码中，TEST-ITEM-ONE数据条目和TEST-ITEM-TWO数据条目重复次数相同。因此，为简便起见，通常情况下可使用表的列来统一定义。当使用表的列来定义时，OCCURS语句应出现在表的列中，代码如下：

```cobol
    01   TEST-TABLE-ONE
         05     TEST-ROW           OCCURS 5 TIMES.         /*OCCURS 语句在表的列后*/
              10     TEST-ITEM-ONE     PIC  X (3).
              10     TEST-ITEM-TWO     PIC  X (5).
```

这样，该段代码和上段代码实现的效果是等价的，但此处只出现了一条OCCURS语句。当表中数据条目较多而且重复的次数相同时，这样可以很显著地简化代码的书写。

<a id="text00012.html_hh3-134"></a>

### 8.3.2　使用OCCURS语句得到的表空间结构

使用OCCURS语句只是避免了重复书写相类似的定义代码。OCCURS语句并没有压缩定义数据的存储空间。数据的存储空间大小和不使用OCCURS语句时是相同的。

通过下面的图解可以更直观地看到这一点。首先，使用OCCURS语句定义一个普通结构的表，代码如下：

```cobol
    01   TEST-TABLE-TWO
         05     TEST-ROW           OCCURS 3 TIMES.
              10     TEST-ITEM-ONE     PIC  X (1).
              10     TEST-ITEM-TWO     PIC  X (2).
```

则对应该表数据的存储结构如图8.1所示。

<img src="images/Image00045.jpg" style="width:60.0%" alt="image" />

图8.1　TEST-TABLE-TWO表的存储结构

由此可见，使用表定义的数据存储空间大小和不使用表的大小是一样的。使用表定义的数据<span id="text00012.html_pg159"></span> 存储空间大小的计算公式如下：

```text
    ( item 1  + item 2 + item 3 + ……  +  item n ) * OCCURS 重复的次数 =  空间大小
```

这里，item 1指数据条目1的存储空间大小。对应于上例，为如下代码中的后面PIC(1)中的“1”。

```cobol
    10     TEST-ITEM-ONE     PIC  X (1).
```

Item 2指数据条目2的存储空间大小。对应于上例，为代码中的后面PIC(2)中的“2”。

```cobol
    10     TEST-ITEM-TWO     PIC  X (2).
```

从item 3往后依次类推，直到最后一个数据项item n为止。上例中只有两个数据条目，因此item n即item 2。最后，根据以下语句得到OCCURS的重复次数为“3”。

```cobol
    05     TEST-ROW           OCCURS 3 TIMES.
```

通过上面的公式，我们已经知道了item 1直到item n的大小，同时也知道了OCCURS重复的次数。因此，可根据该公式计算表TEST-TABLE-TWO的存储空间大小如下：

```text
    (1 + 2) * 3 = 9
```

注意，对于初学者而言，常常容易忘记在最后乘上OCCURS重复的次数。如果没有乘上OCCURS重复的次数，将得到错误的空间大小如下：

```cobol
    1 + 2 =3              ←  错误的计算方式
```

以上这种计算方式，只是简单地将各数据条目的大小当作数据项的大小相加。这样做，错误地理解了表的结构定义，忽视了OCCURS语句的存在，这就失去了定义表的意义。

<a id="text00012.html_hh2-135"></a>

## 8.4　浏览表语句PERFORM VARYING

前面讲过，在表的定义中需要使用OCCURS语句。本节将主要讲解在表的操作中经常用到的一个语句，即PERFORM VARYING语句。

<a id="text00012.html_hh3-136"></a>

### 8.4.1　PERFORM VARYING语句的使用方法

PERFORM VARYING语句的基本格式如下所示：

```cobol
    PERFORM …
    VARYING …FROM …BY…
    UNTIL  …
```

其中，“…”部分则是相应的变量，根据具体的情况而有所不同。

- statement变量：指处理过程的名称。
- item-sub变量：通常为表中数据对应的下标。
- x1变量：通常指从表中的哪一个下标开始处理。
- x2变量：通常指每次处理后对于下标的增量。
- x3变量：通常指下标经过増量处理后达到的上限值。

使用PERFORM VARYING语句的处理过程所对应的流程图如图8.2所示。

<span id="text00012.html_pg160"></span>

<img src="images/Image00046.jpg" style="width:70.0%" alt="image" />

图8.2　PERFORM VARYING语句处理过程流程图

通过此流程图可以看到，PERFORM VARYING语句的处理过程实际上是通过以下步骤完成的：

1．将表的下标变量item-sub赋值为x1。

2．判断item-sub的值是否大于x3。若不大于，则顺次执行步骤3，否则跳转到步骤（6）。

3．执行statement处理过程。该处理过程通常都会涉及对含有下标数据类型的操作。

4．将item-sub的值增加x2，同时保存在item-sub里。

5．跳转到步骤（2）继续执行。

6．结束处理。

从上面的流程图我们可以看到，这跟我们之前讲过的循环结构处理过程类似。

<a id="text00012.html_hh3-137"></a>

### 8.4.2　如何使用PERFORM VARYING语句处理表中数据

上面谈到了PERFORM VARYING语句的基本处理流程。那么，如何使用PERFORM VARYING语句处理表中数据呢？下面仍然结合具体实例进行讲解。

以员工工资管理系统为例，首先进行简化模型提取。提取模型只包括一个员工一年12个月的工资，即只含有12个数据项。将这12个数据定义为下标表结构，如下所示：

```cobol
    01  ANNUAL-SALARY-TABLE.
        05   SALARIES           PIC 9(5)
                                OCCURS 12 TIMES.
        05   SALARY-SUB         PIC 99    USAGE IS COMP.
```

<span id="text00012.html_pg161"></span>

这时，若要计算全年总工资，通常的做法是将每月工资一条条地相加。代码如下：

```cobol
    COMPUTE  ANNUAL-TOTAL =
                SALARIES  (1) + SALARIES  (2) + SALARIES  (3) +
                SALARIES  (4) + SALARIES  (5) + SALARIES  (6) +
                SALARIES  (7) + SALARIES  (8) + SALARIES  (9) +
                SALARIES  (10) + SALARIES  (11) + SALARIES  (12) .
```

这种方法比较浪费时间，而且12个月的数据结构都相似。我们可以通过下标进行相关处理，简化代码。利用PERFORM VARYING语句对表进行操作，正是基于这个原理。

使用PERFORM VARYING语句计算全年总工资的代码如下：

```cobol
    PERFORM   200-ADD-TO-TOTAL
                 VARYING   SALARY-SUB  FROM 1 BY 1
                 UNTIL      SALARY-SUB > 12
    …
    200-ADD-TO-TOTAL.
                 ADD SALARIES  (SALARY-SUB)
                      TO  ANNUAL-TOTAL.
```

这段代码对应于PERFORM VARYING原型语句结构的各名称如下：

- 200-ADD-TO-TOTAL对应于原型结构中的statement。
- SALARY-SUB对应于原型结构中的item-sub。
- FROM 1 BY 1前一个“1”对应于原型结构中的x1。
- FROM 1 BY 1后一个“1”对应于原型结构中的x2。
- SALARY-SUB\>12中的“12”对应于原型结构中的x3。

其中200-ADD-TO-TOTAL处理过程的代码如下：

```cobol
    200-ADD-TO-TOTAL.
                 ADD SALARIES  (SALARY-SUB)
                      TO  ANNUAL-TOTAL.
```

该段代码实现的功能是将SALARIES(SALARY-SUB）的值添加到ANNUAL-TOTAL数据中。由于SALARIES(SALARY-SUB）数据的下标——SALARY-SUB的值为从“1”到“12”，并且，每步处理过程执行后，SALARY-SUB的值都相应地增加“1”。因此，以上利用PERFORM VARYING语句进行处理的代码实现了计算全年总工资的功能。

通过上例可以看到，利用PERFORM VARYING语句处理表中数据，主要是利用表下标这一特征属性。PERFORM VARYING语句主要用到了循环结构。基于数据的相关性以及下标的连续性，通过循环结构进行数据处理，正是该语句的本质特征。

<a id="text00012.html_hh3-138"></a>

### 8.4.3　PERFORM VARYING语句的一些灵活应用

在实际应用中，PERFORM VARYING语句不仅仅用于计算表中所有数据的总和。下面，仍然结合工资管理系统的模型，通过几个例子讲解PERFORM VARYING语句的灵活应用。

（1）计算单月份的工资总和。这里实际上是要计算1、3、5、7、9、11这6个月的工资总和。可以看出，相邻两个月之间都相隔1个月，是有规律的。实际上，具体到代码实现，也就是表中<span id="text00012.html_pg162"></span> 的下标每次增量为2。代码如下：

```cobol
    PERFORM   200-ADD-TO-TOTAL
                 VARYING  SALARY-SUB    FROM 1 BY 2
                 UNTIL     SALARY-SUB > 11
```

（2）计算第四季度的工资总和。这里是要计算10月份、11月份、12月份这3个月的工资总和。因此，就不能再从1月份开始计算起了。代码如下：

```cobol
    PERFORM   200-ADD-TO-TOTAL
                 VARYING  SALARY-SUB    FROM 10 BY 1
                 UNTIL     SALARY-SUB > 12
```

（3）计算前半年的工资总和。这里是要计算1月份～6月份的工资总和。因此，最后就不能以12月份作为结束了。实际上，例1中最后也是以11月份作为结束的。本例实现代码如下：

```cobol
    PERFORM   200-ADD-TO-TOTAL
                 VARYING  SALARY-SUB    FROM 1 BY 1
                 UNTIL     SALARY-SUB > 6
```

<a id="text00012.html_hh3-139"></a>

### 8.4.4　PERFORM VARYING语句和PERFORM语句的比较

最后，来比较一下PERFORM VARYING语句和之前学习过的PERFORM语句。通过比较，可加深对于PERFORM VARYING语句的理解。同时，也可以此作为对于PERFORM语句的一个简单回顾。

在上述工资管理系统模型中，使用PERFORM VARYING语句计算全年总工资的代码如下：

```cobol
    PERFORM   200-ADD-TO-TOTAL
                 VARYING   SALARY-SUB  FROM 1 BY 1
                 UNTIL      SALARY-SUB > 12
    …
    200-ADD-TO-TOTAL.
                 ADD SALARIES  (SALARY-SUB)
                      TO  ANNUAL-TOTAL.
```

该段代码实现的功能实际上同样也可以使用PERFORM语句完成，代码如下：

```cobol
    MOVE  1  TO   SALARY-SUB.
    PERFORM  200-ADD-TO-TOTAL
                UNTIL      SALARY-SUB > 12
    …
    200-ADD-TO-TOTAL.
                ADD  SALARIES  (SALARY-SUB)
                      TO  ANNUAL-TOTAL.
                ADD 1 TO SALARY-SUB.
```

由此可见，PERFORM VARYING语句和PERFORM语句都具有循环结构。但PERFORM VARYING语句在循环结构的基础上，还增加了一个步进的功能。该功能用于对表进行操作是十分方便的，因为无论用何种方法都能实现表的循环操作过程。这里大家通过代码可以进行比较。

<span id="text00012.html_pg163"></span>

<a id="text00012.html_hh2-140"></a>

## 8.5　表的初始化

如果把表当做变量理解，那么在实际对表进行处理前，通常还要对其进行初始化。对表进行初始化可以分为硬性编码方式和输入文件载入方式两种类型。此外，还有一些初始化表的灵活技巧。以下分别进行介绍。

<a id="text00012.html_hh3-141"></a>

### 8.5.1　使用硬性编码方式初始化表

使用硬性编码方式初始化表，主要是通过VALUE语句实现的。VALUE跟在每个具体数据项之后（非数据条目）。VALUE语句指定的值也就是该数据的初始化值。对表中每个数据项初始化后，也就实现了对整个表的初始化。

例如，对于保存一周7天的数据的表，通过硬性编码方式初始化代码如下：

```cobol
    01   WEEK-VALUES.
          05   FILLER   PIC X(10)     VALUE  'MONDAY'.
          05            PIC X(10)     VALUE  'TUESDAY'.
          05            PIC X(10)     VALUE  'WEDNESDAY'.
          05            PIC X(10)     VALUE  'THURSDAY'.
          05            PIC X(10)     VALUE  'FRIDAY'.
          05            PIC X(10)     VALUE  'SATURDAY'.
          05            PIC X(10)     VALUE  'SUNDAY'.
    01   WEEK-TABLE-ONE   REDEFINES   WEEK-VALUES.
          05   DAYS     PIC X(10)     OCCURS 7 TIMES.
```

可以看到，使用硬性编码方式初始化表，实际上可通过以下3步进行：

1．使用VALUE语句给表中需要用到的各数据赋初值，并写入存储空间。

2．使用REDEFINES语句为以上数据存储空间指定另一个名称，即表名。

3．使用OCCURS语句建立表。

这里需要特别注意的是，REDEFINES语句仅仅是为存储空间另指定一个名称而已。该语句并没有再另外单独开辟一块存储空间。该语句作用于存储空间的方式如图8.3所示。

<img src="images/Image00047.jpg" style="width:50.0%" alt="image" />

图8.3　使用REDEFINES语句后的存储空间

<span id="text00012.html_pg164"></span>

<a id="text00012.html_hh3-142"></a>

### 8.5.2　使用输入文件载入方式初始化表

使用输入文件载入方式初始化表，首先需要有一个输入文件。该输入文件保存表中各数据的初始化值。将该输入文件在过程部读入后，使用前面讲到的PERFORM VARYING语句完成对表的初始化。对于使用硬性编码方式初始化表所用到的例子，可以通过输入文件载入方式来初始化。首先，需要有一个输入文件，不妨假设该文件的文件名为INPUT-WEEK-FILE。该文件的内容如表8.1所示。

**表8.1　INPUT-WEEK-FILE文件内容**

|           |
|-----------|
| MONDAY    |
| TUESDAY   |
| WEDNESDAY |
| THURSDAY  |
| FRIDAY    |
| SATURDAY  |
| SUNDAY    |

每行对应该文件的一个记录。可以看到，该文件的记录对应周一至周日这7天的数据，正好为硬性编码中赋给表中各数据的初始化值。在使用输入文件载入方式初始化表前，首先要对表进行定义。这一点和硬性编码方式是不同的。在硬性编码方式里，是直接通过REDEFINES语句对表进行定义的。定义代码如下：

```cobol
    01   WEEK-TABLE-TWO.
         05   DAYS     PIC X(10)
                        OCCURS  7  TIMES.
         05    DAY-SUB   PIC 9     USAGE IS COMP.
```

同时，对输入文件也要进行定义。定义输入文件主要使用前面所讲的FD语句。使用FD语句在数据部的文件节里对输入文件进行定义。代码如下：

```cobol
    DATA DIVISION.
    FILE SECTION.
    FD  INPUT-WEEK-FILE
        RECORDING MODE IS F.
    01  INPUT-DATA      PIC X(10).
```

在以上代码中，INPUT-WEEK-FILE为该输入文件的文件名。INPUT-DATA为该文件中每条记录的名称。每条记录的模式为F，也就是定长模式。

完成了表和输入文件的定义后，便可以通过以下代码完成对表的初始化了：

```cobol
    100-MAIN.
        READ   INPUT-WEEK-FILE.
        PERFORM   200-PROCESS-RECORD
                     VARYING DAY-SUB   FROM 1 BY 1
                     UNTIL    DAY-SUB > 7.
    …
    200-PROCESS-RECORD.
        MOVE  IN-DATA   TO   DAYS  (DAY-SUB).
        READ  INPUT.WEEK.DATA.
```

<span id="text00012.html_pg165"></span>

这里所使用的初始化方式便是输入文件载入方式。该方式的特点是将初始化数据保存在文件中。对表进行初始化时，先要将文件载入到程序中。载入文件数据后，再通过PERFORM VARYING语句依次对表中各项数据进行赋值，从而完成对表的初始化。

总之，对于数据量小并且不是经常用到这些数据的情况下，数据多为临时数据。因此通常采用硬性编码方式初始化表；对于数据量大且需要经常用到这些数据的情况下，数据应该保存在文件中。因此通常采用输入文件载入方式初始化表。无论是哪种初始化方式，其实都是用同样的数据结构开辟一段内存，然后直接用表结构进行分割，读取，使用。

<a id="text00012.html_hh3-143"></a>

### 8.5.3　对表初始化的一些灵活技巧

一些灵活的对表初始化的技巧，对于实际编码将带来一定的方便之处。下面分别介绍两种常用的灵活技巧。

（1）直接在01级数据项后对整张表进行初始化，方式如下：

```cobol
    01  SAMPLE-TABLE-ONE             VALUE 'ABCDE'.
        05   SAMPLE-ITEMS-ONE          PIC  X
                                     OCCURS 5 TIMES.
```

该方式和下面初始化代码的方式实现的效果是一样的。

```cobol
    01  SAMPLE-DATA-ONE.
        05    FILLER   PIC   X  VALUE  'A'.
        05              PIC  X  VALUE  'B'.
        05              PIC  X  VALUE  'C'.
        05              PIC  X  VALUE  'D'.
        05              PIC  X  VALUE  'E'.
    01   SAMPLE-TABLE-ONE    REDEFINES  SAMPLE-DATA-ONE.
        05    SAMPLE-ITEMS-ONE    PIC X  OCCURS 5 TIMES.
```

（2）直接在数据项后对其进行初始化，方式如下：

```cobol
    01  SAMPLE-TABLE-TWO.
        05    SAMPLE-ENTRY-TWO    OCCURS 2 TIMES.
              10    SAMPLE-ITEM-NUM    PIC  99  VALUE  00.
              10    SAMPLE-ITEM-DATA   PIC  XX  VALUE  'AA'.
```

该方式和下面初始化代码的方式实现的效果是一样的：

```cobol
    01  SAMPLE-DATA-TWO.
        05    FILLER    PIC 99   VALUE  00.
        05              PIC XX   VALUE  'AA'.
        05              PIC 99   VALUE  00.
        05              PIC XX   VALUE  'AA'.
    01  SAMPLE-TABLE-TWO     REDEFINES  SAMPLE-DATA-TWO.
        05    SAMPLE-ENTRY-TWO    OCCURS 2 TIMES.
               10    SAMPLE-ITEM-NUM   PIC 98.
               10    SAMPLE-ITEM-DATA  PIC XX.
```

<span id="text00012.html_pg166"></span>

<a id="text00012.html_hh2-144"></a>

## 8.6　直接查找方式

对表进行初始化后，就可对表中数据进行查找操作了。通常的查找方式共有3种，即直接查找方式、顺序查找方式和二分查找方式。本小节介绍直接查找方式。直接查找方式是COBOL中基于表的三种典型查找方式中最简单的一种。基于直接查找方式的下标表最本质的特征就是表中数据的编号和其所存储的位置是相同的。

<a id="text00012.html_hh3-145"></a>

### 8.6.1　如何定义用于直接查找的表

在使用表进行数据查找时，首先应明确“数据编号”这个概念。数据编号是人为指定的，是用于代表相应数据的一种编号。编号通常为数字形式，也可将其看作一项数据，并不等同于下标。

用于直接查找的表中数据的编号和存储位置是一致的，因此在定义该表时不必指定数据编号。数据的编号直接由其所在位置确定。因此，定义用于直接查找的表时往往只需包含一个条目，即数据的条目。例如，关于一个大学里全体人员的管理系统，可简单地将各人员的数据定义如下：

```cobol
    01  UNI-ROLE-TABLE.
        05  ROLE          PIC X(10)                     /*大学里各人员对应的角色*/
                            OCCURES 8 TIMES.           /*共有8种不同的角色*/
```

在实际应用中，还需将该表进行初始化。这里可通过上节所讲到的任意一种初始化表的方法进行初始化，即硬性编码方式或输入文件载入方式。不妨假设没有对应的输入文件加载数据，则可通过硬性编码方式初始化表，代码如下：

```cobol
    01  UNI-ROLE-VALUES.
        05  FILLER       PIC X(10)    VALUE  'FRESHMAN'.
        05               PIC X(10)    VALUE  'SOPHOMORE'.
        05               PIC X(10)    VALUE  'JUNIOR'.
        05               PIC X(10)    VALUE  'SENIOR'.
        05               PIC X(10)    VALUE  'MASTER'.
        05               PIC X(10)    VALUE  'DOCTOR'.
        05               PIC X(10)    VALUE  'FACULTY'.
        05               PIC X(10)    VALUE  'STAFF'.
    01  UNI-ROLE-TABLE  REDEFINES  UNI-ROLE-VALUES.
        05   ROLE      PIC X(10)     OCCURS 8 TIMES.
```

初始化后的表结构如表8.2所示。

**表8.2　大学全体人员表**

|                                              |
|----------------------------------------------|
| **Freshman** |
| Sophomore                                    |
| Junior                                       |
| Senior                                       |
| Master                                       |
| Doctor                                       |
| Faculty                                      |
| Staff                                        |

表8.2中所包含的内容，从上到下依次为：大一学生、大二学生、大三学生、大四学生、研<span id="text00012.html_pg167"></span> 究生、博士生、全体教员和全体职员。其中每项数据所在表中的编号和其存储位置都是一一对应的。并且编号从数字1开始。例如，大一学生对应的编号为1，大二学生对应的编号为2，等等。

<a id="text00012.html_hh3-146"></a>

### 8.6.2　如何进行直接查找

对于上例所定义的表，可以通过默认的编号对数据进行直接查找。例如，当需要访问研究生这一项数据时，可依照以下步骤进行：

1．首先，找到表中数据的存储位置，得到该数据对应的编号。对于本例而言，研究生对应于“Master”数据项，在表中存储位置为5。因此，该数据的编号即为5。

2．其次，将编号移动到数据条目的下标中，得到ROLE(5)。

3．最后，通过ROLE（5）直接访问该表中的研究生数据。

总之，对于用于直接查找的表而言，知道了表中数据的存储位置，也就可以得到该数据的编号。反之，若知道一个数据在表中的编号，也就知道了该数据的存储位置。在这里我们对表当中的每个元素都进行了编号，实际上在设计的时候就进行了编号，因而我们能很快地找到使用的数据。

<a id="text00012.html_hh3-147"></a>

### 8.6.3　对查找数据的处理

在COBOL的实际开发中，访问哪项数据往往并不是人为指定的。实际需要访问表中的哪项数据，一般情况下是通过流程控制中的条件判断指定的。对于本例而言，在实际开发中常常还需要指定以下两个变量：

- ROLE-CODE。用于保存在条件判断过程中数据的编号，应同其下标一致。
- DEAL-ROLE。用于保存完成条件判断后得到的需要处理数据的编号。

这样，在完成条件判断后，最终对数据进行处理的COBOL代码如下：

```cobol
    IF  ROLE-CODE > 0 AND ROLE-CODE < 8
        MOVE ROLE  (ROLE-CODE) TO DEAL-ROLE
    ELSE
        MOVE 'Y' TO ERROR-FLAG
    END-IF
```

通过该段代码可以看到，这里主要使用ROLE-CODE这一变量取代了人为直接指定的数字。对于ROLE-CODE变量究竟保存哪一个数字，是通过之前的条件判断得到的。同时，ROLE-CODE保存的数字即表中需要处理数据的编号。由于该表中数据的编号是从1～8，因此，在最后往往还应加上一条数据合法性检测语句。该检测语句应如下所示：

```cobol
    IF  ROLE-CODE > 0 AND ROLE-CODE < 9
```

这样，如果经过条件判断后得到的最终处理数据的编号在表的范围中，就对其进行处理。处理方式为将该编号从ROLE-CODE变量中移动到DEAL-CODE变量中。对应的代码如下所示。

```cobol
    MOVE ROLE (ROLE-CODE) TO DEAL-ROLE
```

若该编号不在表的范围中，则将报错。处理方式为将错误标志ERROR-FLAG置为“Y”。对应的代码如下所示

```cobol
      MOVE 'Y' TO ERROR-FLAG
```

<span id="text00012.html_pg168"></span>

综上所述，对查找数据进行处理主要在于以下两点：

- 使用变量表示下标，而非指定具体数值，以此能够通过程序中的条件判断指定查找哪一项数据。
- 对通过条件判断后得到的数据编号进行合法性检测。

<a id="text00012.html_hh3-148"></a>

### 8.6.4　直接查找方式的适用范围

基于直接查找方式的表的特性就是表中数据的编号和存储位置是一一对应的。基于该项特性，直接查找方式主要有下面两点优势：一方面，基于直接查找方式的表不用另行存储数据编号，不必另外定义变量，节省了程序空间；另一方面，直接查找方式是通过编号对数据进行直接查找的，提高了查找效率。

然而，在实际的数据处理中有时还会遇到这样一种情况，即如果使用直接查找方式，需要定义大量的数据，而真正用到的却只占很小一部分。

例如，对于一个网上电子商务的用户名，假设长度为5位，并且只允许为英文字母。如果通过直接查找方式进行处理，所需定义的数据共为26的5次方，即1200万个之多。而实际注册或者容许注册的用户，可能仅为100万个左右。因此，有大量的数据虽然定义了，但并未被使用。此时，虽然也可通过直接查找方式完成处理，但将浪费大量的存储空间，不提倡这样做。

基于直接查找方式以上的优缺点，该方式的适用范围需要满足以下两点：

- 数据编号同数据存放位置一致。
- 数据使用频率平均，不致浪费大量存储空间。

其中第一条为必要条件，是必须要满足的。第二条为非必要条件，但若不满足，则会造成很大的弊端。对于不满足以上两点的情况，可通过顺序查找方式或二分查找方式进行处理。关于这两类查找方式，将在下面的小节里依次介绍。

<a id="text00012.html_hh2-149"></a>

## 8.7　顺序查找方式

当数据编号同数据存放位置不一致时，就不能使用直接查找方式了。这时，通常可以使用顺序查找方式或二分查找方式。本小节主要介绍顺序查找方式。

顺序查找方式实际上是最通用的查找方式，因为它所需满足的条件最少。可以说，任何表都可以通过顺序查找方式查找数据。

<a id="text00012.html_hh3-150"></a>

### 8.7.1　如何进行顺序查找

下面以一个银行账户管理系统为例子，具体分析在通常情况下是如何进行顺序查找的。对于银行账户管理系统而言，最主要的数据是以下两条：

- 账号
- 账号所对应的用户名

下面仍然针对顺序查找提取一个简化的模型。该模型只包含以上两类数据，并且假设用户数为10人。对此，可定义银行账户管理表如下：

<span id="text00012.html_pg169"></span>

```cobol
    01  BANK-ACCOUNT-TABLE.
        05  ACCOUNT    OCCURS  10  TIMES.
            10   ACCOUNT-NUM     PIC 9(9).  /*定义账号。并假设其由9个数字组成*/
            10   ACCOUNT-NAME    PIC X(10). /*定义用户名。并假设其由不超过10个的字符组成*/
```

将该表通过任意一种方式初始化后，假设表中数据如表8.3所示。

**表8.3　银行账户表**

|  |  |
|----|----|
| **ACCOUNT-NUM** | **ACCOUNT-NAME** |
| 021845984 | TOM |
| 547874956 | HARRY |
| 201874698 | PITTER |
| 004847624 | SMITH |
| 478206045 | JONES |
| 032874512 | ROBIN |
| 064840574 | SIMON |
| 120873954 | FRANK |
| 657842216 | SANDY |
| 689-574-402 | SUE |

表8.3中的数据都是任意指定的。另外，这里需要再强调一下，数据编号和下标并不是一个概念。对于本例而言，数据编号就是账号ACCOUNT-NUM。该数据编号用以代表相应数据，即用户名ACCOUNT-NAME。数据通常是有具体意义的，如ACCOUNT-NAME数据表示人名。而编号则是没有具体意义的，只是为了更方便地表示数据。

通过表8.3可以看出，此处数据编号和数据存放的位置并不是一致的。为更好地说明这一点，银行账户表中的数据编号、数据以及数据存放位置的对应关系如表8.4所示。

**表8.4　数据编号、数据和数据存放位置的对应关系**

|  |  |  |
|----|----|----|
| **数据编号** | **数据** | **数据存放位置** |
| 021845984 | TOM | 1 |
| 547874956 | HARRY | 2 |
| 201874698 | PITTER | 3 |
| 004847624 | SMITH | 4 |
| 478206045 | JONES | 5 |
| 032874512 | ROBIN | 6 |
| 064840574 | SIMON | 7 |
| 120873954 | FRANK | 8 |
| 657842216 | SANDY | 9 |
| 689574402 | SUE | 10 |

对于该表而言，不妨假设需要查找数据编号（即账号）为“064840574”的数据（即用户名）。则使用顺序查找方式的代码如下：

```cobol
    …
    05   ACCOUNT-SUB     PIC 99  USAGE IS COMP.     /*定义下标*/
    05   FOUND-FLAG      PIC X.                     /*定义找到标志*/
```

<span id="text00012.html_pg170"></span>  

```cobol


    05   KEY-NUM         PIC 9(9).        /*该变量用于存放指定的数据编号*/
    05   FOUND-NAME      PIC X(10).       /*该变量用于存放查找到的数据*/
    …
    MOVE 'N' TO FOUND-FLAG.               /*将找到标志设为默认值'N'*/
    MOVE '064840574' TO KEY-NUM.          /*将指定的数据编号 MOVE 到 KEY-NUM 变量中*/
    PERFORM  100-FIND-NAME
              VARYING ACCOUNT-SUB FROM 1 BY 1
              UNTIL   ACCOUNT-SUB > 10
              OR
              FOUND-FLAG = 'Y'.
```

以上实际上是通过PERFORM VARYING语句从表的第一条数据开始，一条条顺次查找。因此，这也是该查找方式被称为顺序查找方式的原因。

对于上面的100-FIND-NAME表，具体的每一步的查找过程的代码如下：

```cobol
    100-FIND-NAME.
              IF  ACCOUNT-NUM  (ACCOUNT-SUB) = KEY-NUM
                  MOVE 'Y' TO FOUND-FLAG
                  MOVE ACCOUNT-NAME  (ACCOUNT-SUB) TO FOUND-NAME
              END-IF.
```

通过顺序查找方式查找后，最终找到的数据应该为“SIMON”。整个查找过程共进行了7次查找，查找过的数据如表8.5所示。

**表8.5　查找过的数据**

|  |  |
|----|----|
| **ACCOUNT-NUM** | **ACCOUNT-NAME** |
| 021845984 | TOM |
| 547874956 | HARRY |
| 201874698 | PITTER |
| 004847624 | SMITH |
| 478206045 | JONES |
| 032874512 | ROBIN |
| 064840574 | SIMON |

上面最后一条记录中的数据“Simon”即为所要查找的数据。

此外，整个查找结束后，下标ACCOUNT-SUB也应该为7。数据的存放位置实际上是和下标对应的，而不是数据的编号。数据编号和数据都要通过下标引用。使用下标引用数据编号的方式如下：

```text
    ACCOUNT-NUM  (ACCOUNT-SUB)
```

使用下标引用数据的方式如下：

```text
    ACCOUNT-NAME  (ACCOUNT-SUB)
```

<a id="text00012.html_hh3-151"></a>

### 8.7.2　使用顺序查找方式时的注意事项

从以上顺序查找方式可以看出，该方式实际上是从表的第一条记录开始查找。一条一条地顺次查找，直到找到所要求的数据项为止。因此，该查找方式平均查找次数的计算公式如下：

<span id="text00012.html_pg171"></span>

```text
    顺序查找方式平均查找次数 = 表中所有数据数量 / 2
```

为提高顺序查找方式的效率，通常将常用数据尽量放在靠近表头的位置。因为顺序查找方式是从表头开始查找的，因此越放在靠近表头的位置，越容易被找到。这样，查找效率从整体上会得到提高，平均查找次数在实际中将小于上面公式的运算结果。此外，在数据的查找过程中通常还存在一个“2/8原理”。也就是说80％会用到的数据通常只占总量的20%；而剩下80％的数据使用率还不到20%。因此，根据“2/8原理”动态分配表中数据的存放位置，将显著提高顺序查找的效率。

问题：在这里我们可以思考如果我们逆向查找会有什么结果？

<a id="text00012.html_hh2-152"></a>

## 8.8　二分查找方式

无论是直接查找方式，还是顺序查找方式，其中涉及的算法都比较简单。而二分查找方式，则主要建立在二分查找算法（也有书称为“折半查找”）的基础上。因此，二分查找方式是三种查找方式中最难的一种，故而放在最后进行讲解。二分查找概括地说主要有两大特点：

- 二分查找对应的表中数据排列方式必须有序。
- 二分查找从表的中间开始查找。

以下分别就可用于二分查找的表的特征，如何进行二分查找以及二分查找的好处进行详细讲解。其中，如何进行二分查找涵盖了二分查找的算法，是本小节的重点。

<a id="text00012.html_hh3-153"></a>

### 8.8.1　可用于二分查找的表的特征

不同于顺序查找方式，二分查找方式对表中数据的位置有着严格的要求。表中数据的排列必须有序，可以为升序，也可以为降序。

下面，以学生成绩管理系统为例，提取简化模型，定义表的结构如下：

```cobol
    01  STUDENT-REPORT-TABLE.
    05   REPORT   OCCURS  8  TIMES.                     /*设共有8门课的成绩*/
              10   SUBJECT-CODE          PIC 9。        /*课程编号*/
              10   SUBJECT-NAME          PIC X(10).     /*课程名称*/
              10   MARK                 PIC 98.         /*分数*/
```

对应于以上定义的表，显然SUBJECT-CODE应作为数据编号。SUBJECT-NAME和MARK都是该数据编号对应的一组相关数据。

为了能够进行二分查找，表中数据排列必须有序。这里所说的有序，实际上指的应该是表中数据编号要么从大到小，要么从小到大。因为单纯的数据，如考试科目名称SUBJECT-NAME，是无所谓大小的，也就无法进行排序。

定义完成之后，仍然需要对表初始化。此时，便不能同顺序查找方式一样，对表中数据任意进行初始化了。为实现二分查找，数据编号SUBJECT-CODE必须有序。因此，初始化后的表其内部数据通常应该如表8.6所示。

<span id="text00012.html_pg172"></span>

**表8.6　学生成绩表1**

|  |  |  |
|----|----|----|
| **SUBJECT-CODE** | **SUBJECT-NAME** | **MARK** |
| 1 | Politics | 88 |
| 2 | Math | 93 |
| 3 | Chinese | 86 |
| 4 | English | 78 |
| 5 | Physics | 73 |
| 6 | Chemistry | 75 |
| 7 | Biology | 82 |
| 8 | Geography | 85 |

这里，课程编号是SUBJECT-CODE，从1～8是有序的。由于本表中课程编号即为数据编号，数据编号有序即表明数据有序。因此，该表可以用于二分查找。

可以看到，以上初始化后的表，表中数据为升序排列。由于对于二分查找方式而言，只要表中数据有序排列就可以了，而不论升序还是降序。因此，以下将初始化数据进行降序排列的方式也是正确的。表内数据如表8.7所示。

**表8.7　学生成绩表2**

|  |  |  |
|----|----|----|
| **SUBJECT-CODE** | **SUBJECT-NAME** | **MARK** |
| 8 | Politics | 88 |
| 7 | Math | 93 |
| 6 | Chinese | 86 |
| 5 | English | 78 |
| 4 | Physics | 73 |
| 3 | Chemistry | 75 |
| 2 | Biology | 82 |
| 1 | Geography | 85 |

此外，以上两张表将数据编号都设为了一组连续数字。在没有特别要求的情况下，通常为方便起见，数据编号最好指定为连续数字。其实，在二分查找方式中，只需要我们查找的数据有序就行，并不需要一定要连续。下面的数据虽然不连续，但是还是符合我们的排序条件的。相应数据如表8.8所示。

**表8.8　学生成绩表3**

|  |  |  |
|----|----|----|
| **SUBJECT-CODE** | **SUBJECT-NAME** | **MARK** |
| 2 | Politics | 88 |
| 5 | Math | 93 |
| 8 | Chinese | 86 |
| 10 | English | 78 |
| 12 | Physics | 73 |
| 15 | Chemistry | 75 |
| 21 | Biology | 82 |
| 34 | Geography | 85 |

<span id="text00012.html_pg173"></span>

<a id="text00012.html_hh3-154"></a>

### 8.8.2　如何进行二分查找

二分查找方式最大的特点是从表的中间开始查找，这样往往能大幅提高查找效率。二分查找方式实际上是一种基于算法的高效查找方式。以下结合上面学生成绩管理的例子，先从直观上看看二分查找是如何进行的。

为便于分析，以表8.6中的数据作为例子进行讲解。对于表8.6而言，若要查找课程编号为7所对应的课程名称及该学生的分数，通常由以下几步完成。

1．在查找之前，要知道整张表的大小，即对表要有一个通篇的浏览。整张表的数据内容如下：

|              |              |      |
|--------------|--------------|------|
| SUBJECT-CODE | SUBJECT-NAME | MARK |
| 1            | Politics     | 88   |
| 2            | Math         | 93   |
| 3            | Chinese      | 86   |
| 4            | English      | 78   |
| 5            | Physics      | 73   |
| 6            | Chemistry    | 75   |
| 7            | Biology      | 82   |
| 8            | Geography    | 85   |

2．从表的中间位置开始查找。也就是从数据编号为4的位置查找。比较4和所要查找的编号7的大小，显然7比4大。由于表中数据编号是顺序编排的，并且为升序，因此编号为4及其以上的编号都比7要小。因此，可以略去编号为4及以上的半张表不看，只对下半张表进行查找。剩下需要关注的半张表如下：

|     |           |     |
|-----|-----------|-----|
| 5   | Physics   | 73  |
| 6   | Chemistry | 75  |
| 7   | Biology   | 82  |
| 8   | Geography | 85  |

3．将剩下的这半张表当作一张新的表，仍然按照上面的方式处理。这样，该表从6以上的半张表又将被略去，剩下的半张表如下：

|     |           |     |
|-----|-----------|-----|
| 7   | Biology   | 82  |
| 8   | Geography | 85  |

4．再将上面的表一分为二。发现上半张表仅剩一条记录，具体如下所示：

|     |         |     |
|-----|---------|-----|
| 7   | Biology | 82  |

而这正好就是我们要找的数据。通过该条记录可以知道，课程编号7所对应的课程名称为Biology，并且该生该门课程的考试分数为82分。

以上具体分析了使用二分查找法如何查找表中的数据。通过上例可以看到，二分查找实际上就是每次将一张表从中间一分为二。通过将所需查找的数据编号和表正中间的数据编号进行比较，略去不可能存在该数据的半张表。这样，每次查找后，数据都将减少一半，这大大提高了查找效率。

需要提到的一点是，对于整张表具有偶数条数据项而言，二分查找所选取的中间项为总数据<span id="text00012.html_pg174"></span> 量除以2。比如，上面那张表最初共有8条记录。每次进行查找时所比较的数据编号分别如下：

- 第一次查找将8除以2，得到4。故比较该表中第4条记录，也即编号为4的记录。
- 第二次查找时只剩4条记录。将4除以2，得到2。故比较该表的第2条记录，即编号为6的记录。
- 第三次查找时只剩2条记录。将2除以2，得到1。比较该表的第1条记录，即编号为7的记录。由于正好要求查找编号为7的相关数据，故成功找到，查找结束。

但对于整张表具有奇数条数据项的表而言，将总数据量除以2将得到一个小数。比如若整张表有7条记录，则将7除以2得到3.5，但没有第3.5条记录这么一说。此时，既可以对第3条记录进行比较，也可以对第4条记录进行比较。效果是类似的。具体和哪条比较，取决于内部的算法。

上面仅从直观上分析了二分查找是如何进行的，并没有说明在机器内部是如何实现的。下面，给出二分查找的伪代码，以了解其算法思想。

以下代码显示在可用于二分查找的表BST中查找数据编号为key的数据，若找到，函数返回该数据在表中的位置，否则返回0。代码如下：

```cobol
    int Search.Binary (BSTable BST, KeyNum key )
    {
    low=1;
    high=BST.length;
    while(low <= high )
    {
     mid = (low + high) / 2 ;
     if EQ (key, BST.elem[mid].key)
                     return mid ;
    else if   LT(key , ST.elem[mid].key)
                     high = mid – 1 ;
    else     low = mid + 1 ;
    }
    return 0 ;
    }
```

此段代码为伪代码，只用于表示算法过程，并不能实现具体的功能。若要使用COBOL编写该段代码，实现具体的功能，则难度比较大。由于本书是COBOL的入门教材，因此不去深究这个问题。有兴趣的读者朋友可以自己尝试编写。

最后，虽然本书并不要求使用COBOL编写实现二分查找功能的代码，但该算法思想是要掌握的。并且，在后面要讲到的用SEARCH ALL语句查找索引表，正是使用的二分查找方式。

问题：有余力的同学可以尝试用COBOL实现二分查找功能的代码。

<a id="text00012.html_hh3-155"></a>

### 8.8.3　二分查找方式的优点

二分查找方式最大的好处，就是查找效率高。特别是在表中数据量很大的时候，这个优势更加明显。通常，随着表中数据量越大，二分查找方式相对于顺序查找方式的优势就越大。我们可以用具体的数据来看看二分查找方式的优势如何体现。

<span id="text00012.html_pg175"></span>

假设有100条数据。如果采用顺序查找方式，最坏的情况下，是查找第100条数据。因此，若采用顺序查找方式，最大查找次数为100。若不考虑极端情况，只计算该查找方式下的平均查找次数，对应公式如下：

```text
    顺序查找方式平均查找次数 = 表中所有数据数量 / 2
```

根据公式，可知其平均查找次数为100/2=50次。而若采用二分查找方式，则在最坏的情况下，查找次数也远远小于顺序查找方式的平均查找次数。具体查找过程如下：

1．第1次查找，将100一分为二，比较第50条数据，并将拥有50条数据的半张表作为新表。

2．第2次查找，将50一分为二，比较新表中的第25条数据，将拥有25条数据的半张表作为新表。

3．第3次查找，将25一分为二，比较新表中的第13条数据，将含12条数据的半张表作为新表。

4．第4次查找，将12一分为二，比较新表中的第6条数据，将含6条数据的半张表作为新表。

5．第5次查找，将6一分为二，比较第3条数据，将含3条数据的半张表作为新表。

6．第6次查找，将3一分为二，比较新表中的第2条数据，将含1条数据的半张表作为新表。

7．第7次查找，比较新表中的唯一1条数据，若满足查找条件，则查找成功；否则查找失败。完成整张表的查找。

因此，可以看到，即使在最坏情况下，二分查找总共查找次数也只有7次。相比顺序查找最坏情况下的100次和平均情况下的50次，查找次数大大减少了，效率相应大大提高。

<a id="text00012.html_hh2-156"></a>

## 8.9　三种查找方式的比较和总结

前面依次介绍了直接查找方式、顺序查找方式和二分查找方式。这里对以上三种查找方式作一个简单的回顾和总结。

<a id="text00012.html_hh3-157"></a>

### 8.9.1　对表的要求

直接查找方式要求表中数据的编号和数据存储位置必须一致。用于直接查找方式的表，可不指定数据编号项。数据编号相当于数据在表中的存储位置。

顺序查找方式对表中数据没有特别的要求。由于该方式下表中数据编号和数据存储位置往往并不一致，因此，表中按常规必须包括数据编号。数据编号只是我们自己指定的。

二分查找方式要求表中数据必须为有序的。实际上，就是指表中的数据编号必须单调递增或单调递减，即要么为升序，要么为降序。

<a id="text00012.html_hh3-158"></a>

### 8.9.2　具体查找过程

以上3种查找方式实际是根据各自不同的查找过程进行区分的。下面对这3种查找方式的查找过程分别予以讲解。

<span id="text00012.html_pg176"></span>

#### 1．直接查找方式

直接查找方式就是通过数据编号直接对表中数据进行查找。具体做法就是将数据编号的值MOVE到下标中，再通过下标引用所要查找的数据。此外，由于下标是直接给出的，因此最后还要对其进行合法性检测。实现代码如下：

```cobol
    MOVE key TO sub.
    IF  sub > 0 AND sub < total                              /*对下标进行合法性检测*/
        MOVE data  (sub)  TO  found-data
    ELSE
        MOVE 'Y' TO ERROR-FLAG
    END-IF
```

其中key指要查找的数据编号，sub指下标，data是数据条目名称，total指表中数据总量。found-data变量保存查找到的数据。

#### 2．顺序查找方式

顺序查找方式就是从表的第一条数据开始，顺次往下进行查找，直到找到所需数据为止。若直到表中最后一条数据仍没有符合要求的，则查找失败。顺序查找方式通常要结合循环PERFORM VARYING语句完成。实现代码如下：

```cobol
    PERFORM  find-process
              VARYING  sub FROM 1 BY 1
              UNTIL     sub > total
              OR
              FOUND-FLAG = 'Y'.
    …
    find-process.
              IF  data-num  (sub) = key
                  MOVE 'Y' TO FOUND-FLAG
                  MOVE data  (sub) TO found-data
              END-IF.
```

其中，find-process为每一步查找过程的名称。data-num为表中数据编号条目名称，并通过下标引用具体的数据编号，引用形式为data-num (sub)。其余名称对应的变量意义和上面直接查找的代码中对应的是一样的。

#### 3．二分查找方式

二分查找方式就是每次从表的中间数据开始查找。每查找一次，将忽略掉一半数据，只在剩下的一半中继续查找。二分查找方式实际上用到了递归的算法。

关于二分查找方式的具体实现过程，本书不要求用COBOL语言来编写相应代码。但二分查找的算法思想是必须要掌握的。并且，在后面要讲到的用SEARCH ALL语句查找索引表，就是依据二分查找的算法进行的。

<a id="text00012.html_hh3-159"></a>

### 8.9.3　查找效率

对于直接查找方式，知道了数据编号也就知道了数据存储位置。因此，查找次数都仅为1次。但实际上这种方式下并没有实际的查找算法，因此不能从算法的角度分析其查找效率。

对于顺序查找方式，这里分别从最好情况、最坏情况和平均情况分析其查找效率。不妨假设<span id="text00012.html_pg177"></span> 表中总数据量为*n* 。

- 最好情况下，表中第一条数据即为所要查找的数据，查找次数为1。
- 最坏情况下，表中最后一条数据才为所要查找数据，查找次数为*n* 。
- 平均情况下，根据以下公式，查找次数为*n* /2：

```text
    顺序查找方式平均查找次数 = 表中所有数据数量 / 2
```

对于二分查找方式，这里仅从最好情况和最坏情况分析其查找效率。对于二分查找平均情况下的查找效率，这里暂且不作讨论。我们仍然假设表中总数据量为*n* 。

- 最好情况下，表中中间数据即为所要查找的数据，查找次数为1。
- 最坏情况下，表中第一条或最后一条数据才为要查找的数据。则对应的查找次数为对*n* 开方，取整后再加1。

因此，可以看出，从算法的角度看，二分查找方式是最高效的。并且，表中数据量*n* 越大，查找效率越高。

<a id="text00012.html_hh3-160"></a>

### 8.9.4　查找方式小结

以下综合三种查找方式对表的要求、各自的查找过程以及查找效率进行总结。关于这三种查找方式的总结如表8.9所示。

**表8.9　三种查找方式的总结**

<table style="with:100%">
<colgroup>
<col style="width: 25%" />
<col style="width: 25%" />
<col style="width: 25%" />
<col style="width: 25%" />
</colgroup>
<tbody>
<tr>
<td class="linet lineb liner linel" style="width: 20%"></td>
<td class="linet lineb liner" style="width: 20%">**对表的要求**</td>
<td class="linet lineb liner" style="width: 30%">**查找过程**</td>
<td class="linet lineb liner" style="width: 30%">**查找效率**</td>
</tr>
<tr>
<td class="lineb liner linel">直接查找方式</td>
<td class="lineb liner">表中数据编号同数据存放的位置要求一致。可省略定义数据编号</td>
<td class="lineb liner">将数据编号MOVE到下标中，通过下标引用数据</td>
<td class="lineb liner">每次查找次数均为1次。<br />
（不能从算法角度分析其查找效率）</td>
</tr>
<tr>
<td class="lineb liner linel">顺序查找方式</td>
<td class="lineb liner">无特别要求</td>
<td class="lineb liner">从表中第一条数据开始查找，顺次查找整张表，直到找到数据或查找到表中最后一条数据</td>
<td class="lineb liner">最好情况下查找1次<br />
最坏情况下查找*n* 次<br />
（*n* 为表中数据总量，下同）平均情况下查找*n* /2次</td>
</tr>
<tr>
<td class="lineb liner linel">二分查找方式</td>
<td class="lineb liner">表中数据必须有序排列。可以为升序，也可以为降序</td>
<td class="lineb liner">从表中间的数据开始查找，每次查找后将查找数据量缩小一半，通过递归算法实现</td>
<td class="lineb liner">最好情况下查找1次<br />
最坏情况下查找次数为对*n* 开平方，取整，再加1</td>
</tr>
</tbody>
</table>

<a id="text00012.html_hh2-161"></a>

## 8.10　对表中数据进行统计计算

有时还需对表中数据进行统计计算。关于统计计算，最常见的是计算表中数据总和、求取平均数和求取中位数。下面分别予以讲解。

<a id="text00012.html_hh3-162"></a>

### 8.10.1　计算数据总和

这里不妨以二分查找方式中的学生成绩表为原始数据分别进行讲解。该原始数据如表8.10所示。

<span id="text00012.html_pg178"></span>

**表8.10　学生成绩表1**

|  |  |  |
|----|----|----|
| **SUBJECT-CODE** | **SUBJECT-NAME** | **MARK** |
| 1 | Politics | 88 |
| 2 | Math | 93 |
| 3 | Chinese | 86 |
| 4 | English | 78 |
| 5 | Physics | 73 |
| 6 | Chemistry | 75 |
| 7 | Biology | 82 |
| 8 | Geography | 85 |

其中对于表中各数据的定义为：

```cobol
    01  STUDENT-REPORT-TABLE.
        05   REPORT   OCCURS  8  TIMES.
              10   SUBJECT-CODE          PIC 9。
              10   SUBJECT-NAME          PIC X(10).
              10   MARK                   PIC 98.
```

对于上表，若要求取某位学生各门功课的总成绩，就涉及了对表中数据的一个统计计算。通常，可以有两种方法实现这一功能。

第一种是不使用FUNCTION子句，直接进行计算。代码如下：

```cobol
    COMPUTE  TOTAL-MARK  =
            MARK  (1) + MARK  (2)  + MARK  (3)  +
            MARK  (4) + MARK  (5)  + MARK  (6)  +
            MARK  (7) + MARK  (8).
```

这种方法显然是非常费时费力的。并且，上表仅有8条数据，尚可以通过这种方法实现。但若有100条或更多数据，若要计算其数据总和，则要写100多个数据和加号。这显然是不现实的。

第二种方法就是使用FUNCTION子句来计算。代码如下：

```text
    COMPUTER  TOTAL-MARK =
             FUNCTION SUM (MARK (ALL)).
```

这里使用的是FUNCTION子句中的求和语句COMPUTER FUNCTION SUM. SUM即代表总和的意思。同时，需要在数据条目名称MARK后加上“（ALL）”，表示对表中全体数据进行计算。这种方法求得的结果和上面直接计算的结果是一样的，但显然要简便得多。

<a id="text00012.html_hh3-163"></a>

### 8.10.2　计算平均数

仍然是针对上面的学生成绩表，这次要求取某生各门功课的平均成绩。依然分两种情况进行讨论，即不使用FUNCTION子句的情况和使用该语句的情况。若不使用FUNCTION子句，仍然可以直接进行计算，代码如下：

```cobol
    COMPUTE  AVERAGE-MARK  =
               （MARK  (1) + MARK  (2)  + MARK  (3)  +
                  MARK  (4) + MARK  (5)  + MARK  (6)  +
                  MARK  (7) + MARK  (8) ）/ 8.
```

这种方法同计算数据总和时用到的直接计算方法一样费时费力。并且，当数据量较大时，同<span id="text00012.html_pg179"></span> 样在实际操作中无法实现。

若使用FUNCTION子句，则代码如下：

```text
    COMPUTER AVERAGE-MARK =
               FUNCTION MEAN (MARK (ALL)).
```

这里使用的是FUNCTION子句中的求平均数语句COMPUTER FUNCTION MEAN. MEAN在这里代表平均数的意思。同时，仍然需要在数据条目名称MARK后加上“（ALL）”，以表示对表中全体数据进行计算。同样，这种方法求得的结果和上面使用直接计算法得到的结果是一样的，但显然要简便得多。

<a id="text00012.html_hh3-164"></a>

### 8.10.3　计算中位数

所谓中位数，就是一列数据从小到大排列正中间的数据。对于一列数据中的中位数，比它大的数和比它小的数应该是一样多。

这里，若要求取该生所有考试成绩的中位数，仍然可以分两种方法进行。一种是不使用FUNCTION子句，另一种是使用FUNCTION子句。对于不使用FUNCTION子句的方法，涉及较复杂的算法设计，此处不加讨论。

下面，只看使用FUNCTION子句如何完成操作。若使用FUCNTION子句，代码如下：

```text
    COMPUTER MID-MARK =
               FUNCTION MEDIAN (MARK (ALL)).
```

这里使用的是FUNCTION子句中的求中位数语句COMPUTER FUNCTION MEDIAN. MEDIAN在这里代表中位数的意思。对于该语句，仍需在数据条目名称MARK后加上“（ALL）”，以表示对全体数据进行计算。

此外，对于前面讲到的二分查找方法，原始数据的编号也可不连续。如表8.11中的数据所示。

**表8.11　学生成绩表2**

|  |  |  |
|----|----|----|
| **SUBJECT-CODE** | **SUBJECT-NAME** | **MARK** |
| 2 | Politics | 88 |
| 5 | Math | 93 |
| 8 | Chinese | 86 |
| 10 | English | 78 |
| 12 | Physics | 73 |
| 15 | Chemistry | 75 |
| 21 | Biology | 82 |
| 34 | Geography | 85 |

SUBJECT-CODE为数据编号，但只是有序排列，并不连续。根据二分查找的方式，需要从表的中间数据项开始查找。此时要找到表的中间数据，不能使用类似连续编号情况下的方式进行。否则，若根据通常连续编号情况下的方式进行，将得到以下错误结果：

```cobol
    2+(34-2)/8=6
```

实际上，对于该表，中间数据编号应该为10或者12（根据具体算法细节不同而不同）。这里用求取中位数的方法便可以很方便地得到正确结果，代码如下：

<span id="text00012.html_pg180"></span>

```text
    COMPUTER MID-CODE =
                  FUNCTION MEDIAN (SUBJECT (ALL)).
```

<a id="text00012.html_hh3-165"></a>

### 8.10.4　统计计算小结

通过前面的例子可以看到，对表中数据进行统计计算的代码主体结构基本相似，都是使用COMPUTER语句中的FUNCTION子句完成。其基本结构如下：

```text
    COMPUTER required-data=
             FUNCTION option (data (ALL)).
```

其中“required-data”表示要计算的统计数据类型，如总和、平均数或中位数。“option”指相应不同的统计数据的不同选项。“data”指表中数据条目的名称。对表的统计计算最常见的是求三种数据：总和、平均数、中位数。

计算表中数据总和的代码如下：

```text
    COMPUTER required-data=
             FUNCTION SUM (data (ALL)).
```

计算表中数据平均数的代码如下：

```text
    COMPUTER required-data=
             FUNCTION MEAN (data (ALL)).
```

计算表中数据中位数的代码如下：

```text
    COMPUTER required-data=
             FUNCTION MEDIAN (data (ALL)).
```

实际上，以上各段代码和第4章中讲到的COMPUTER FUNCTION子句的三种功能代码是类似的。表的统计计算关键在于，处理的数据对象为表中数据条目名称，其后再加上“（ALL）”参数。形式如下：

```cobol
    data (ALL)
```

<a id="text00012.html_hh2-166"></a>

## 8.11　小结

本章主要讲解了COBOL中表的概念及应用。其中包含两类重要的表：下标表和索引表。其后介绍了定长表和变长表的概念。最后介绍了嵌套表的概念。

本章首先对COBOL中的表进行了简单介绍。然后重点讲解了下标表及与之相关的内容。学习这部分内容，需要理解表的基本概念；理解下标表的概念及特点；掌握如何使用OCCURS语句定义表；掌握如何使用PERFORM VARYING语句对表进行操作；掌握如何对表进行初始化。然后讲解了三种表的查找方式，通过学习，希望大家能够独立编写代码对表中的数据进行查找。最后，介绍了一些对表中数据进行统计计算的内容。

<a id="text00012.html_hh3-167"></a>

### 习题

1．将表的概念与其他语言的数组相比，有什么相同，有什么不同呢？

2．三种表数据的查找方式各自有什么特点？

3．编写二分查找算法的代码。

</div>

<span id="text00013.html"></span>

<a id="text00013.html_chapter"></a>

<div class="chapter">

# 第9章　COBOL中的高级表

第8章中讲到的下标表是通过下标来管理表中数据的。与之对应，本章开始讲解索引表。本章主要讲解COBOL中的一些高级表的概念及应用，包括定长表、变长表及嵌套表。

<a id="text00013.html_hh2-168"></a>

## 9.1　索引表

通过索引来管理数据的表称作索引表。索引表相对比较特殊。若某一张表为索引表，必须特别指明。以下分别从各方面对索引表进行详细讲解。

<a id="text00013.html_hh3-169"></a>

### 9.1.1　为何要使用索引表

索引表指的是表中数据通过索引来管理的表。学习索引表，必须建立在理解下标表的基础之上。对于索引表中所涉及的和下标表类似的知识，如OCCURS语句的用法、二分查找的概念等，第8章已经讲解过，本节将不再赘述。我们将COBOL当中的表，与数据库中的表进行对比，发现使用索引会有种种的方便。

使用索引表的目的除了包含使用表的用途外，主要是用于更高效地对数据进行查找。具体体现在以下两个方面：

- 提供更高效的目标代码，即索引。程序在实际运行中对索引的使用效率要远高于对下标变量的使用效率。
- 提供更快捷的查找方式。在索引表中，可以使用SEARCH和SEARCH ALL语句对数据进行查找。这两种语句使用的查找方式是二分查找方式，故更加快捷。同时，若要使用SEARCH和SEARCH ALL语句对数据查找，必须针对索引表进行。

<a id="text00013.html_hh3-170"></a>

### 9.1.2　如何定义索引表

定义索引表，除了要指明表的名称、数据条目、重复次数外，还应包含一个索引变量。重点是，索引变量只用指明，而不必进行定义。下面给出定义一个索引表的基本框架，代码如下：

```cobol
    01  sample-indexed-table.
        05    item-list    OCCURS  x1  TIMES
                        INDEXED BY  data-ndx.               /*此处指明索引变量*/
              10   item-num      PIC 9(x2).
              10   item-data     PIC X(x3).
```

这里，sample-indexed-table为该索引表的名称。item-list为表的一个列，由于表中涉及两个相<span id="text00013.html_pg182"></span> 关数据item-num和item-data，因此可以用列统一进行管理。item-num为数据编号。item-data为实际数据。x1、x2、x3为任意自然数。

通过以上代码可以看到，索引表不同于其他表最大之处在于索引表包含有一个索引变量。索引变量在定义索引表时就应该指明，指明方式如下：

```text
       INDEXED BY  data-ndx.
```

由此可见，索引表中的索引变量是通过关键字INDEXED BY语句进行指明的。并且，该语句通常出现在OCCURS语句之后。INDEXED BY语句后面出现的变量名data-ndx即为索引变量。索引变量不用另行定义。

<a id="text00013.html_hh3-171"></a>

### 9.1.3　索引的特点

理解索引表，最重要的是要理解索引的概念。下面结合一个使用索引表定义的银行账户信息，具体分析索引的特点。定义该索引表的代码如下：

```cobol
    01  BANK-ACCOUNT-TABLE.
        05    ACCOUNT-DATA    OCCURS  10  TIMES
                             INDEXED BY  ACC-NDX.
              10   ACCOUNT-NUM     PIC 9(9).
              10   ACCOUNT-NAME   PIC X(10).
```

以上代码中，ACC-NDX即为该索引表的索引。对于ACC-NDX而言，主要有下面几个特点，或者说是需要注意的地方。

#### 1．索引不用被直接定义

通过上面代码可以看到，被定义的只有两项数据，即ACCOUNT-NUM和ACCOUNT-NAME。其中ACCOUNT-NUM为银行账户的号码，作为表中的数据编号；ACCOUNT-NAME为该账户的姓名，是实际数据。

ACCOUNT-NUM被定义为一个含有9位数字的整型数据，定义代码如下：

```cobol
    10   ACCOUNT-NUM     PIC 9(9).
```

ACCOUNT-NAME被定义为一个含有10个字符的字符型数据，定义代码如下：

```cobol
    10   ACCOUNT-NAME   PIC X(10).
```

相比较而言，索引变量ACC-NDX则没有如上进行定义。ACC-NDX既不像ACCOUNT-NUM那样被定义为一整型数据；也不像ACCOUNT-NAME那样被定义为一字符型数据。

ACC-NDX是直接由COBOL系统本身存储在某一内存单元上的。ACC-NDX是占用内存空间的，但作为程序员并不用理会它存储在何处。

#### 2．不能对索引使用MOVE赋值操作

以上谈到，索引作为一个特殊的数据，是不用在数据部DATA DIVISION中进行定义的。同时，它的特殊之处还表现在不能对其使用MOVE语句。

对于本例中的索引变量ACC-NDX而言，下面的代码是错误的：

```cobol
    MOVE 5 TO ACC-NDX.                ←错误的用法，索引不能用 MOVE 语句进行赋值操作
```

这段代码企图将整型数据赋值给索引变量ACC-NDX。然而，ACC-NDX作为一个特殊的变量，<span id="text00013.html_pg183"></span> 是不允许对其使用MOVE语句进行赋值操作的。

同样，下面这段代码企图将一个变量中保存的数据赋值给ACC-NDX，也是错误的。原因仍然是不能对索引变量使用MOVE语句。代码如下：

```cobol
    MOVE TEST-DATA TO ACC-NDX.             ←错误的用法，索引不能用 MOVE 语句进行赋值操作
```

下面这段代码企图将ACC-NDX中的数据赋值给另外一个变量，同样也是错误的。其代码如下：

```cobol
    MOVE  ACC-NDX  TO  PL-DATA.            ←错误的用法，索引不能用 MOVE 语句进行赋值操作
```

#### 3．不能对索引进行算术运算操作

对索引变量ACC-NDX使用前面章节中讲到的算术运算也是不允许的。例如，下面几行代码都错误地对ACC-NDX进行了算术运算操作。

```cobol
    ADD 3 TO ACC-NDX.
    SUBTRACT DATA-SUB FROM ACC-NDX.
    MULTIPLY ACC-NDX BY 5 GIVING RESULT-DATA.
    COMPUTER ACC-NDX = (2+3) * 5.
    …
```

那么，如何对索引变量进行赋值操作或算术运算呢？这就需要使用到SET语句。关于SET语句，将在后面章节进行详细讲解。

<a id="text00013.html_hh3-172"></a>

### 9.1.4　索引表的内部存储结构

索引表的内部存储结构相对于下标表而言要相对复杂一些。在下标表中，数据的存储位置即下标的数值。而在索引表中，数据的存储位置和索引数值往往并不一致，需要计算得到。

对于索引表而言，其中的索引变量保存的是数据偏移量，而并不是数据实际存储位置。数据的实际存储位置，通过将索引变量除以每个数据的大小得到。

下面以一个公司一周内的营业额为基本模型，讨论索引表的内部存储结构。首先，对该表进行定义及初始化，代码如下：

```cobol
    01   WEEK-SALES-DATA.
         05  FILLER      PIC 9(5)    VALUE  '15874'.
         05              PIC 9(5)    VALUE  '10876'.
         05              PIC 9(5)    VALUE  '14586'.
         05              PIC 9(5)    VALUE  '13587'.
         05              PIC 9(5)    VALUE  '19784'.
         05              PIC 9(5)    VALUE  '10030'.
         05              PIC 9(5)    VALUE  '10088'.
    01    WEEK-SALES-TABLE  REDEFINES  WEEK-SALES-DATA.
          05    SALES          PIC  9(5)
                              OCCURS   7  TIMES
                              INDEXED BY  SALE-NDX.
```

为方便讨论，这里没有定义数据编号，只包含一周内每天的营业额SALES这一个数据条目。以上代码实际上也是定义一个最小化索引表的代码。

假设这里要引用周五的营业额数据，则代码如下：

<span id="text00013.html_pg184"></span>

```cobol
    SET  5   TO   SALE-NDX.
    MOVE  SALES  (SALE-NDX)   TO  RESULT-DATA.
```

这里，通过使用SET语句，将5赋值给SALE-NDX，以引用周五的营业额数据。但是，在内部存储结构里，SALE-NDX实际存储的并不是数字5，而是第5项数据的偏移量。

关于数据偏移量，也就是该数据相对于索引表中第一条数据的偏移位置量。简单地说，一个数据的偏移量就是该数据和索引表中第一条数据之间有多少个存储单元。以上周营业额索引表中索引的内部存储结构如表9.1所示。

**表9.1　周营业额索引表中的索引内部存储结构**

|  |  |  |
|----|----|----|
| **实际对应的时间** | **营业额数据SALES** | **索引变量SALE-NDX** |
| 周一 | 15874 | 0 |
| 周二 | 10876 | 5 |
| 周三 | 14586 | 10 |
| 周四 | 13587 | 15 |
| 周五 | 19784 | 20 |
| 周六 | 10030 | 25 |
| 周日 | 10088 | 30 |

通过表9.1可以看到，对应周五数据的索引变量实际上并不是5，而是20。这是因为，根据以下定义语句：

```cobol
          05    SALES        PIC  9(5)
```

该表中每项数据都占用5个单位的存储单元。因此，第5条数据相对于第1条数据的偏移量为20。

这里不妨假设一张索引表中每条数据占用*x* 个存储单元。则第*n* 条数据相应的索引在内部存储中的数值（即该数据的偏移量），可依据以下公式计算得到：

```text
    第 n
 条数据的偏移量＝（n
－1）*x
```

当然，对于上例而言，虽然通过以下语句将SALE-NDX实际的值置为了（5- 1）\*5= 20：

```cobol
    SET  5   TO   SALE-NDX.
```

但在程序中，SALE-NDX的值仍然以数字5的形式出现。也就是说，程序员在编码中只需将其看作数值5来进行处理（虽然其实际数值为20）。程序中的数值5和实际内存中的偏移量20是由COBOL系统本身进行转换的。

<a id="text00013.html_hh3-173"></a>

### 9.1.5　索引表和下标表的比较

为加深对索引表的理解，我们将索引表与下标表进行比较。索引表和下标表既有不同之处，也有相似之处，下面分别进行讲解。

#### 1．索引表和下标表的不同之处

索引表和下标表主要有4点区别，以下分别讲解。

（1）定义方式不同。依据前面学过的知识，对于下标表，除定义表的基本结构外，还要定义<span id="text00013.html_pg185"></span> 一个下标变量。定义下标表的代码通常如下：

```cobol
    01  sample-subscripted-table.
        05  item-list          OCCURES x1 TIMES.
          10  item-num       PIC 9(x2).
          10  item-data      PIC X(x3).
        05  sub              PIC 9(x4)     USAGE IS COMP.    /*此处定义下标*/
```

对于索引表而言，则需要指明相应的索引。这里需要再次强调一下，索引表中的索引只用指明，不需要定义。索引的存储位置和存储空间大小是由COBOL系统本身管理的，程序员不必去理会。定义索引表的代码通常如下：

```cobol
    01  sample-indexed-table.
    05    item-list    OCCURS  x1  TIMES
                      INDEXED BY  data-ndx.           /*此处是指明索引变量，不是定义*/
          10   item-num     PIC 9(x2).
          10   item-data     PIC X(x3).
```

（2）下标变量和索引变量类型不同。下标表是通过下标变量管理的，索引表是通过索引变量管理的。此二种变量类型的不同也是下标表和索引表的一个重要区别。

下标变量本身是一个整型数据变量。因此，同其他的整型数据变量一样，可对其使用MOVE语句进行操作和使用运算符进行操作。

例如，以下代码都是正确的：

```cobol
    MOVE subscript TO data-field.
    MOVE data-field TO subscript.
    ADD 3 TO subscript.
    COMPUTE subscript = (5+7) / 3.
    …
```

因此，可以看出下标变量除用于引用下标表中数据外，还可用于其他操作。可以将下标当作一个通常的整型数据变量进行处理。然而，前面已经讲到，是不能直接对索引变量使用MOVE语句和运算符进行操作的。索引变量是一种特殊的数据类型，由COBOL系统本身管理，其只能用于引用索引表中的数据。除此之外，索引变量不能用于其他任何操作。

（3）适用语句不同。对下标表进行操作，实际上通常是对其中的下标变量进行操作。适用语句通常有以下几条：

- MOVE语句
- PERFORM VARYING语句
- ADD语句
- SUBTRACT语句
- MULTIPLY语句
- DIVIDE语句
- COMPUTER语句

同样，适用于索引表的语句也可认为是适用于索引变量的语句。适用于索引表的语句有一些和适用于下标表的是一样的，但更多的则并不相同。通常，适用于索引表的语句有下面这几条：

<span id="text00013.html_pg186"></span>

- PERFORM VARYING语句
- SET语句
- SEARCH语句
- SEARCH ALL语句

（4）查找效率不同。索引表的查找效率通常要高于下标表的查找效率。这通常可以从两个方面体现出来。下面分别对此进行介绍。

一方面，索引表用来查找的索引变量访问效率要高于下标表中对应的下标。虽然下标变量可以通过在定义后面使用USAGE IS COMP子句来提高访问效率，如下：

```cobol
    05   sub   PIC 9(x1) USAGE IS COMP.
```

或者简写为：

```cobol
    05   sub   PIC 9(x1) COMP.
```

但即使是通过这种方式提高了访问效率，其效率仍然没有索引的高。由于索引变量直接由COBOL系统本身来管理，因此具有最高的访问效率。

#### 2．索引表和下标表的相似之处

索引表和下标表最大的相似之处是它们对数据的引用格式。二者都是通过在数据条目名称后加上相应的索引名或下标名，完成对具体数据项的引用的。对于下标表，引用数据的方式如下：

```text
    item-data   ( sub ).
```

对于索引表，引用数据的方式如下：

```text
    item-data  (index).
```

<a id="text00013.html_hh2-174"></a>

## 9.2　处理索引语句SET

如果要对索引变量进行操作，必须使用SET语句。使用SET语句对索引变量大体上可以进行两大类型的操作。其中一种类型的操作是对其进行赋值操作，另一种是对其进行算术运算操作。

下面结合一个实例分别对二者进行详细讲解。首先，以超市管理系统为基本模型。定义相应的索引表如下：

```cobol
    01  MARKET-TABLE.
        05    STORE-ITEM    OCCURS  10  TIMES
                               INDEXED BY  STORE-NDX.
              10   STORE-ITEM-NUM     PIC 9(9).
              10   STORE-ITEM-NAME   PIC X(10).
        05    SALE-ITEM    OCCURS  10  TIMES
                               INDEXED BY  SALE-NDX.
              10   SALE-ITEM-NUM     PIC 9(9).
              10   SALE-ITEM-NAME   PIC X(10).
```

这里有两类数据，分别为超市进货数据和超市售出商品数据。其中，以STORE开头的数据对应进货数据，以SALE开头的数据对应售出商品数据。此外，以NUM结尾的数据表示商品编号，以NAME结尾的数据表示商品名称。

<span id="text00013.html_pg187"></span>

该表中的索引变量相应也有两个，分别为STORE-NDX和SALE-NDX。以下将重点对这两个索引变量进行讨论。

<a id="text00013.html_hh3-175"></a>

### 9.2.1　使用SET语句对索引变量赋值

我们前面讲过，不能按照通常的方式，使用MOVE语句对索引变量赋值。对索引变量赋值，必须使用SET语句。下面结合几个小例子，具体谈谈如何使用SET语句进行赋值操作。

（1）求取索引变量为3对应的进货商品编号和名称。此处可以首先将索引变量STORE-NDX置为3。然后，再通过该索引变量引用所求数据，并将结果存入相应位置。代码如下：

```cobol
    SET  STORE-NDX  TO  3.                     /*这里使用 SET 语句对索引变量赋值*/
    MOVE  STORE-ITEM-NUM  (STORE-NDX)  TO RESULT-NUM.
    MOVE  STORE-ITEM-NAME  (STORE-NDX)  TO RESULT-NAME.
```

（2）求取索引为5时对应的进货商品编号以及售出商品编号。此处可以采用和例1中同样的方式，分别对STORE-NDX和SALE-NDX赋值。然后，再通过这两个索引变量引用各自对应的数据，完成操作。代码如下：

```cobol
    SET  STORE-NDX  TO  5.
    SET  SALE-NDX    TO  5.
    MOVE  STORE-ITEM-NUM  (STORE-NDX) TO RESULT-STORE-NUM.
    MOVE  SALE-ITEM-NUM  (SALE-NDX) TO RESULT-SALE-NUM.
```

然而，注意，这里对两个索引变量所赋的值是一样的，都为数字5。因此，还可以通过SET语句对这两个变量统一进行赋值。代码如下：

```cobol
    SET  STORE-NDX  SALE-NDX  TO  5.
    MOVE  STORE-ITEM-NUM  (STORE-NDX) TO RESULT-STORE-NUM.
    MOVE  SALE-ITEM-NUM  (SALE-NDX) TO RESULT-SALE-NUM.
```

（3）假设程序中另外存在两个整型数据变量，分别为INPUT-NUM和OUTPUT-NUM。并且，其中INPUT-NUM变量中已保存有相应数据。现需引用索引为INPUT-NUM的卖出商品名称。其后，再将此时的索引数值输出到OUTPUT-NUM变量中，以便观察。

对于本例而言，主要涉及索引变量和其他通常变量之间的赋值操作。仍然使用SET语句完成操作。代码如下：

```cobol
    SET  INPUT-NUM  TO  SALE-NDX.
    MOVE  SALE-ITEM-NAME  (SALE-NDX)  TO  RESULT-SALE-NAME.
    SET  SALE-NDX   TO  OUTPUT-NUM.
```

<a id="text00013.html_hh3-176"></a>

### 9.2.2　使用SET语句对索引变量进行算术运算

对索引变量进行算术运算操作，仍然需要使用SET语句。以下依然结合上面定义的超市管理系统的索引表，通过几个小例子进行讲解。

（1）假设STORE-NDX已存有数据。现要求以该索引变量为基准，其后偏移2位索引的进货商品编号。这里并不知道当前STORE-NDX中的数据为多少。因此，必须使用算术运算，直接将STORE-NDX加上2，再以此引用指定数据。代码如下：

```cobol
    SET  STORE-NDX  UP  BY  2.
    MOVE  STORE-ITEM-NUM   ( STORE-NDX)  TO RESULT-STORE-NUM.
```

<span id="text00013.html_pg188"></span>

（2）假设SALE-NDX中已存有数据。现要求以该索引变量为基准，往前偏移2位索引的进货商品名称。注意，这里是往前偏移，而不是往后偏移。因此，完成本例的代码如下：

```cobol
    SET   SALE-NDX  DOWN  BY  2.
    MOVE  SALE-ITEM-NAME   ( SALE-NDX)  TO  RESULT-SALE-NAME.
```

（3）假设STORE-NDX和SALE-NDX中均已存有数据。分别求取当前索引后偏移3位的进货商品名称和售出商品名称。这里涉及对两个不同索引变量进行相同的操作，即都增加3。因此，同样可以使用一条SET语句一并完成。代码如下：

```cobol
    SET   STORE-NDX  SALE-NDX  UP BY  3.
    MOVE  STORE-ITEM-NAME  (STORE-NDX)  TO RESULT-STORE-NAME.
    MOVE  SALE-ITEM-NAME  (SALE-NDX)  TO RESULT-SALE-NAME.
```

（4）假设程序中另外存在一个整型数据变量TEMP-DATA。现要求将STORE-NDX加上该变量中保存的数据，并将SALE-NDX减去此数据。本例主要是为了说明，使用SET语句进行算术运算时，同样可以包含普通变量。实现本例功能的代码如下：

```cobol
    SET   STORE-NDX  UP  BY  TEMP-DATA.
    SET   SALE-NDX    DOWN  BY  TEMP-DATA.
```

**注意：** *当使用SET语句时，语句中必须至少包含一个索引变量。例如，下面的几条SET语句都没有包含索引变量，都是错误的：*

```cobol
    SET  3  TO  TEST-DATA.
    SET  TEST-DATA  UP  BY  2.
    SET  TEST-DATA-1  DOWN  BY  TEST-DATA-2.
```

<a id="text00013.html_hh2-177"></a>

## 9.3　查找索引表语句SEARCH

SEARCH语句用于对索引表中数据进行查找。但是，SEARCH语句只能用于查找索引表，不能用于查找下标表。

<a id="text00013.html_hh3-178"></a>

### 9.3.1　SEARCH语句的格式

在SEARCH语句中，主要需要包含所要查找的索引表表名、判断条件以及满足条件后的处理过程。此处所说的判断条件通常为两个：其中一个是由用户指定的判断条件；另一个则对应数据查找结束时的情况。SEARCH语句最基本的格式如下：

```cobol
    SEARCH  indexed-table-entry
               AT   END
                     do  something
               WHEN     condition
                     do  something else
    END-SEARCH.
```

关于这段代码，有以下两点需要特别注意：

- 表中出现的do something实际上为一组操作语句。并且，该组操作语句通常最多只包含2～3条语句。

<span id="text00013.html_pg189"></span>

- 表中出现的condition为用户指定的判断条件。该判断条件表达式中必须包含以索引引用的表中关键数据项（通常为数据编号）。并且，该关键数据项应出现在判断表达式的左边，即应该作为判断表达式的第一个操作数。以下语句反映了这一要求：

```cobol
    WHEN   TEST-KEY  (TEST-NDX)  =  SAME-DATA
                       ↑
              通过索引变量 TEST-NDX 引用的关键数据项为第一个操作数
```

此外，在实际使用SEARCH语句时，一定要在之前对索引变量进行初始化。这样，SEARCH语句方能知道从哪一条数据开始“SEARCH”。因此，在实际使用中，完整的代码通常如下：

```cobol
    SET   index  TO  x.                   /*x 为任意自然数*/
    SEARCH  indexed-table-entry
               AT   END
                     do  something
               WHEN     condition
                     do  something else
    END-SEARCH.
```

最后，SEARCH语句中还可以同时包含多条WHEN子句，即可以进行多重条件判断。例如，以下几个条件：

- 当索引所引用的数据为1时，执行statement 1。
- 当索引所引用的数据为2时，执行statement 2。
- 当索引所引用的数据为3时，执行statement 3。

实现多重条件判断，SEARCH语句应如下所示：

```cobol
    SEARCH  indexed-table-entry
               AT   END
                     do  something
               WHEN     data  (index)  =  1
                     perform  statemen1
               WHEN     data  (index)  =  2
                     perform  statemen2
               WHEN     data  (index)  =  3
                     perform  statemen3
    END-SEARCH.
```

<a id="text00013.html_hh3-179"></a>

### 9.3.2　SEARCH语句的功能

SEARCH语句的功能实际上是实现对索引表中数据的顺序查找。SEARCH语句实现功能的步骤如下：

1\. SEARCH语句从指定的索引处开始查找。若WHEN子句后的条件没有得到满足，则将索引变量相应增加一个数据单位。查找索引表中的下一条数据。同时继续判断WHEN子句后所列条件。

2．一旦WHEN子句后所列条件满足，则停止查找。索引变量为当前满足条件的关键数据项所对应的索引值。

3．若直到该索引表中的最后一条数据仍然没有满足WHEN子句后所列条件，将停止查找。<span id="text00013.html_pg190"></span> 同时，AT END子句下面的语句将被执行。若没有写AT END子句，则直接执行SEARCH语句后面的下一条语句。

以下结合一个具体实例进行讲解。

首先，建立一张索引表，其中包含一组记录有相关人员姓名的数据。这里由于只有一种数据类型，因此人员姓名数据即为该表的关键数据项。定义并初始化该索引表的代码如下：

```cobol
    01   MEMBER-DATA.
         05  FILLER      PIC X(10)    VALUE  'ZHANG SAN'.
         05              PIC X(10)    VALUE  'LI  SI'.
         05              PIC X(10)    VALUE  'WANG  WU'.
         05              PIC X(10)    VALUE  'LIU  DA'.
         05              PIC X(10)    VALUE  'XU  CHAO'.
    01    MEMBER-TABLE  REDEFINES  MEMBER-DATA.
         05    MEMBERS          PIC  X(10)
                                OCCURS   5  TIMES
                                INDEXED BY  MEMBER-NDX.
```

这里不妨假设需要查找姓名为“WANG WU”的人员。若找到，则将变量FOUND-FLAG置为“Y”，否则将其置为“N”。

这里可以通过前面讲过的PERFORM VARYING语句实现该功能。使用PERFORM VARYING语句的代码如下：

```cobol
    MOVE   'N'   TO  FOUND-FLAG.
    PERFORM  100-FOUND-PROCESS
                VARYING  MEMBER-NDX  FROM  1  BY  1
                UNTIL   MEMBER-NDX  >  5  OR  FOUND-FLAG = 'Y'.
    …
    100-FOUND-PROCESS.
          IF  MEMEBERS  (MEMBER-NDX)  = 'WANG WU'
               MOVE  'Y'  TO  FOUND-FLAG
          END-IF.
    由于该表为索引表，故这里还可以通过 SEARCH 语句进行查找，代码如下：
    SET   MEMBER-NDX   TO  1.
    SEARCH   MEMBERS
          AT   END
               MOVE  'N'  TO  FOUND-FLAG
         WHEN   MEMBERS  (MEMBER-NDX)  =  'WANG WU'
               MOVE  'Y'  TO  FOUND-FLAG
    END-SEARCH.
```

由于该表为索引表，故这里还可以通过SEARCH语句进行查找，代码如下：

以上两段代码执行后，FOUND-FLAG中的值都将为'Y'。

由此可见，使用SEARCH语句和使用PERFORM VARYING语句进行查找的效果是等同的。但是，对于索引表而言，通常使用SEARCH语句。因为SEARCH语句除可以进行顺序查找外，还有以下两点好处：

- 只用指定起始查找位置，并且可含有多条条件判断语句（WHEN语句）。因此，该语句在<span id="text00013.html_pg191"></span> 功能结构上较为清晰。
- 相对于PERFORM VARYING语句而言，SEARCH语句的查找是自动执行的。因此，在编码上更为简便。

<a id="text00013.html_hh2-180"></a>

## 9.4　查找索引表语句SEARCH ALL

SEARCH ALL语句也是索引表所特有的数据查找语句。SEARCH ALL语句最大的特点在于其使用的是二分查找方式，因此查找效率较高。并且，这种查找方式是该语句所内嵌的，不用进行编码。

<a id="text00013.html_hh3-181"></a>

### 9.4.1　SEARCH ALL语句的格式要求

SEARCH ALL语句的语法格式同SEARCH语句比较类似。在SEARCH ALL语句中，仍然主要包含所要查找的索引表表名、判断条件以及满足条件后的处理过程。SEARCH ALL语句只是在系统内部处理过程上与SEARCH语句不同。SEARCH ALL语句的基本格式如下：

```cobol
    SEARCH  ALL  indexed-table-entry
               AT   END
                     do  something
               WHEN     condition
                     do  something else
    END-SEARCH.
```

与SEARCH语句类似，这里同样需要注意以下两点：

- 对于以do something表示的一组操作语句，通常该组语句内最多只有2～3条语句。
- 对于condition判断条件，必须包含以索引引用的具体数据项。并且该数据应该为判断表达式的第一个操作数。

此外，由于SEARCH ALL采用的是二分查找方式，因此相应的索引表中的数据必须有序。因此，能够使用SEARCH ALL语句的索引表，必须参照如下方式定义：

```cobol
    01   sample-indexed-table.
    05   sample-entry-list       OCCURS  x1  TIMES
                                INDEXED  BY  sample-index.
                                ASCENDING KEY sample-num.
        10    sample-num       PIC 9(x2).
        10    sample-data      PIC X(x3).
```

以上定义的能使用SEARCH ALL语句的索引表，为表示数据的顺序，需要定义数据编号。该段代码定义的数据编号即为sample-num。需要注意的是，这里通过ASCENDING KEY表明了该索引表中的数据为升序排列。

上面代码定义了一个其数据按升序排列的索引表。同样可以定义数据按降序排列的索引表。定义方式如下：

```cobol
    01   sample-indexed-table.
    05   sample-entry-list       OCCURS  x1  TIMES
                                INDEXED  BY  sample-index.
                                DESCENDING KEY sample-num.
          10    sample-num       PIC 9(x2).
          10    sample-data      PIC X(x3).
```

<span id="text00013.html_pg192"></span>

总之，SEARCH ALL语句只能用于查找已经排序好的索引表。这是由SEARCH ALL语句的查找方式——二分查找法的算法特点所决定的。对于此类索引表的定义，通常可分两种情况讨论。

- 对于升序排列的数据，通过ASCENDING KEY加上数据编号指明。
- 对于降序排列的数据，通过DESCENDING KEY加上数据编号指明。

最后需要注意的一点是，SEARCH ALL语句中只能有一条判断条件，即在SEARCH ALL语句中，WHEN子句只能出现一条。因此，下面的这段代码是错误的：

```cobol
    SEARCH  ALL  indexed-table-entry
               AT   END
                     do  something
               WHEN     sample-data  (sample-index)  =  1
                     perform  statemen1
               WHEN     sample-data  (sample-index)  =  2
                     perform  statemen2
               WHEN     sample-data  (sample-index)  =  3
                     perform  statemen3         ←错误的代码，WHEN 在 SEARCH ALL 语句中只
    能出现一条
    END-SEARCH.
```

<a id="text00013.html_hh3-182"></a>

### 9.4.2　SEARCH ALL语句的实际应用

此处以一个图书管理系统对于读者的管理为例，讲解SEARCH ALL语句在实际中的应用。读者数据主要应包含读者的借书证号和读者的姓名这两项数据。假设表中只包含4名读者，则定义并初始化相应的索引表的代码如下：

```cobol
    01  READERS-DATA.
        05   FILLER     PIC  9(4)    VALUE  1002.
        05              PIC  X(10)   VALUE 'XIAO MING'.
        05              PIC  9(4)    VALUE  1005.
        05              PIC  X(10)   VALUE 'XIAO HONG'.
        05              PIC  9(4)    VALUE  1023.
        05              PIC  X(10)   VALUE 'XIAO GANG'.
        05              PIC  9(4)    VALUE  1036.
        05              PIC  X(10)   VALUE 'XIAO WANG'.
    01  READERS-TABLE   REDEFINES  READERS-DATA.
        05   READERS         OCCURS  4 TIMES
                                INDEXED  BY  READER-NDX
                                ASCENDING  KEY  READER-CODE.
             10   READER-CODE     PIC 9(4).
             10   READER-NAME     PIC X(10).
```

假设这里要查找借书证号为“1023”的读者姓名。若找到，将该读者姓名存放在FOUND-NAME变量中，同时置FOUND-FLAG变量为“Y”。否则将FOUND-NAME置空，同时将FOUND-FLAG置为“N”。则使用SEARCH ALL语句进行查找的代码如下：

<span id="text00013.html_pg193"></span>

```cobol
    SEARCH  ALL  READERS-ENTRY
             AT END
                MOVE  SPACES  TO  FOUND-NAME
                MOVE  'N'   TO  FOUND-FLAG
             WHEN   READER-CODE  (READER-NDX) = 1023
                MOVE   READER-NAME  ( READER-NDX)  TO FOUND-NAME
                MOVE   'Y'  TO  FOUND-FLAG
    END-SEARCH.
```

该段代码执行后的结果如下所示：

- FOUND-FLAG变量中保存的值为“Y”。
- FOUND-NAME变量中保存的值为“XIAO GANG”。

最后需要注意的是，由于SEARCH ALL语句是对整张表进行查找的，因此不必指定索引值。

问题：SEARCH与SEARCH ALL语句的区别是什么？

<a id="text00013.html_hh2-183"></a>

## 9.5　定长表和变长表

定长表就是表中数据条目的重复次数在定义时，被指定为一个常量，数据项个数不可变。之前我们讲到的表都属于定长表。变长表是表中数据条目的重复次数在定义时，只指定一个范围，具体数值根据其他变量得到。变长表的数据项个数是可变的。

<a id="text00013.html_hh3-184"></a>

### 9.5.1　定长表

定长表简单地说就是表中数据项个数不可变的表。前面例子中用到的表都是定长表。这里对定长表进行讨论，也可以回顾一下前面所学知识。下面代码定义了一张最基本的定长表：

```cobol
    01  FIXED-TABLE-ONE.
        05    ENTRY-ONE    OCCURS  10  TIMES.
              10   NUM-ONE    PIC 9(5).
              10   DATA-ONE   PIC X(10).
        05    SUB-ONE         PIC 99  COMP.
```

该段代码定义了一张下标表，同时该表也是定长表。根据OCCURS语句得到该表共有10个数据条目，因此可认为该表长度为10。该表存储空间大小为10\*(5+10)=150。

同样，也可定义定长的索引表，定义方式如下：

```cobol
    01  FIXED-TABLE-TWO.
        05   ENTRY-TWO    OCCURS   10   TIMES
                          INDEXED   BY  TWO-NDX.
              10   NUM-TWO      PIC 9(5).
              10   DATA-TWO     PIC X(10).
```

以上定义的定长索引表的长度仍然为10，这个值同样是通过OCCURS语句后的重复次数得到的。该表既是定长表，也是索引表，这两个概念是并行的。

若要定义可用于二分查找的索引表，则还需使表中数据有序排列。若数据为升序排列，则使用ASCENDING KEY BY语句完成；降序则使用DESCENDING KEY BY语句。

<span id="text00013.html_pg194"></span>

升序排列的定长索引表定义方式如下：

```cobol
    01  FIXED-TABLE-THREE.
        05   ENTRY-THREE    OCCURS   10   TIMES
                              INDEXED   BY   THREE-NDX
                              ASCENDING  KEY  NUM-THREE.
              10   NUM-THREE      PIC 9(5).
              10   DATA-THREE     PIC X(10).
```

降序排列的定长索引表定义方式如下：

```cobol
    01  FIXED-TABLE-FOUR.
        05   ENTRY-FOUR     OCCURS   10   TIMES
                              INDEXED   BY   FOUR-NDX
                              DESCENDING  KEY  NUM-FOUR.
              10   NUM-FOUR      PIC 9(5).
              10   DATA-FOUR     PIC X(10).
```

定长表最根本的特征就是定义表语句OCCURS后的重复次数是一个确定的数字。

<a id="text00013.html_hh3-185"></a>

### 9.5.2　如何定义变长表

当表中数据数目不确定时，就要使用变长表。变长表中的数据数目根据程序执行的具体情况而确定。定义变长表主要通过在OCCURS语句后加上DEPENDING ON选项实现。另外，此时的OCCURS语句后通常不再是一个具体的数字，而是一个范围大小。定义变长表最关键的语句为：

```text
    X  OCCURS  x1 TO x2  TIMES  DEPENDING ON  Y.
```

完整的定义方式如下：

```cobol
    01   VARIABLE-TABLE-ONE.
         05   FIELD-ONE         OCCURS  1 TO 9  TIMES
                                   DEPENDING ON TABLE-LENGTH-ONE.
              10  VARI-NUM-ONE     PIC 9(5).
              10  VARI-DATA-ONE    PIC X(10).
         05   TABLE-LENGTH-ONE        PIC  9.
```

以上定义的变长表，表中数据条目最少为1条，最多为9条。具体的数据条目数通过整型变量TABLE-LENGTH指定。

此外，关于变长表的定义方式，还有以下几点需要特别注意。

#### 1．变长表的起始长度可以从0开始

当变长表的长度为0时，该表为空表，空表不包含任何数据。空表只是定义了一个表的结构，表中数据可在程序中根据实际情况添加。该情况下的定义语句如下：

```cobol
    01   VARIABLE-TABLE-TWO.
         05   FIELD-TWO         OCCURS  0 TO 9  TIMES
                                 DEPENDING ON TABLE-LENGTH-TWO.
              10  VARI-NUM-TWO     PIC 9(5).
              10  VARI-DATA-TWO    PIC X(10).
         05   TABLE-LENGTH-TWO        PIC  9.
```

<span id="text00013.html_pg195"></span>

#### 2．变长表的终止长度必须大于起始长度

也就是说OCCURS语句中第2个操作数必须大于第1个操作数。例如，下面这段代码就是错误的：

```cobol
    01   VARIABLE-TABLE-ERR1.
         05   FIELD-ERR1         OCCURS  5 TO 2  TIMES     ←错误。变长表的终止长度必须大
    于起始长度
                                   DEPENDING ON TABLE-LENGTH-ERR1.
              10  VARI-NUM-ERR1           PIC 9(5).
              10  VARI-DATA-ERR1           PIC X(10).
         05   TABLE-LENGTH-ERR1           PIC  9.
```

#### 3．变长表DEPENDION ON选项后变量的内容必须合法

这一点也是初学者在开发过程中常常容易忽视的。如果DEPEDNING ON选项后的变量非法，程序将非正常结束。例如以下代码就是错误的：

```cobol
    01   VARIABLE-TABLE-ERR2.
         05   FIELD-ERR2               OCCURS  1 TO 9  TIMES
                                      DEPENDING ON TABLE-LENGTH-ERR2.
              10  VARI-NUM-ERR2         PIC 9(5).
              10  VARI-DATA-ERR2         PIC X(10).
         05   TABLE-LENGTH-ERR2         PIC X   VALUE 'A'.   ←此处错误。
```

以上代码中的DEPENDING ON选项后的变量为TABLE-LENGTH-ERR2。该变量用于指定变长表的实际长度大小。然而该变量却被定义为字符型变量，内容为字符“A”，因此是错误的。

同样，下面这段代码虽然将控制变长表长度的变量定义为整型变量，但该变量所保存的内容超出了变长表长度的范围，仍然是错误的。代码如下：

```cobol
    01   VARIABLE-TABLE-ERR2.
         05   FIELD-ERR3               OCCURS  1 TO 5  TIMES
                                      DEPENDING ON TABLE-LENGTH-ERR3.
              10  VARI-NUM-ERR3         PIC 9(5).
              10  VARI-DATA-ERR3         PIC X(10).
         05   TABLE-LENGTH-ERR2         PIC 9   VALUE  9.    ←此处错误。
```

#### 4．OCCURS后也可只出现一个数字

该情况下的定义代码为：

```cobol
    01   VARIABLE-TABLE-TWO.
         05   FIELD-TWO           OCCURS   9  TIMES
                                 DEPENDING ON TABLE-LENGTH-TWO.
              10  VARI-NUM-TWO     PIC 9(5).
              10  VARI-DATA-TWO    PIC X(10).
         05   TABLE-LENGTH-TWO        PIC  9  VALUE 5.
```

由于变长表的实际长度是根据DEPENDING ON后面的变量指定的。因此，对于以上变长表，实际长度为5，而不是9。

<span id="text00013.html_pg196"></span>

<a id="text00013.html_hh3-186"></a>

### 9.5.3　变长表中数据的引用范围

引用变长表中的数据，通常先要对该数据初始化。变长表的初始化方式同普通表的初始化方式基本一样。这里只是需要说明，对于变长表，初始化后的数据并不总是能被引用的。

例如，下面这张初始化过的变长表：

```cobol
    01   VARI-TABLE        VALUE 'ABCDE3'.
         05   X             OCCURS 5 TIMES
                             DEPENDING ON  Y
                             PIC  X.
         05   Y               PIC  9.
```

通过在01级数据项后对整张表进行初始化后，表中各数据内容如下：

- X (1) : A
- X (2) : B
- X (3) : C
- X (4) : D
- X (5) : E

此外，变量Y中包含的值为数字3。

然而，由于变长表的实际长度是根据DEPENDING ON后面的变量指定的。对于以上代码，即通过变量Y指定。因此，以上变长表的实际长度为3，而不是5。故对于以上变长表，可引用的数据只有以下几个：

- X (1) : A
- X (2) : B
- X (3) : C

X(4）和X(5）这两项数据实际也是存在的，但不能被引用。若在后面的程序中变量Y的值被重置为5或者更大，则可对X(4）和X(5）这两项数据进行引用。

<a id="text00013.html_hh3-187"></a>

### 9.5.4　变长表应用举例

在实际应用中，通常需要对用于控制表的长度的变量进行操作。以下结合一个具体的例子，说明在实际中如何应用变长表。

设有一张旧表，包含了一组课程名称。表的定义及初始化数据如下：

```cobol
    01    COURSE-DATA.
          05    FILLER       PIC  X(5)    VALUE  'C'.
          05                 PIC  X(5)    VALUE  'C++'.
          05                 PIC  X(5)    VALUE  'JAVA'.
          05                 PIC  X(5)    VALUE  'COBOL'.
          05                 PIC  X(5)    VALUE  'JCL'.
          05                 PIC  X(5)    VALUE  'DB2'.
          05                 PIC  X(5)    VALUE  'CICS'.
    01    OLD-COURSE-TABLE       REDEFINES   COURSE-DATA.
          05    OLD-COURSES   PIC  X(5)     OCCURS 7 TIMES.
```

<span id="text00013.html_pg197"></span>

若目前只知道该旧表中的程序设计语言类课程是从第一条数据项开始连续排列的。并且，最后一门程序设计语言课程为COBOL。整张表共包含7门课程。现要建立一张新表，新表中只包含程序设计语言类课程。

由于这里并不知道新表的实际长度，因此需要将新表定义为变长表。该变长表的长度最小为1，最大为7。当长度为1时表示旧表中只含有COBOL这一门程序设计语言课程。当长度为7时，表示旧表中所有课程都为程序设计语言类课程。定义的代码如下：

```cobol
    01    NEW-COURSE-TABLE.
          05    NEW-COURSES    PIC  X(5)  OCCURS 0 TO 7 TIMES
                                            DEPENDING ON NEW-LENGTH.
          05    NEW-LENGTH      PIC  9.
```

完成定义后，再通过PERFORM VARYING语句将需要保存的数据依次放入新表中。此外，由于题目中已说明“COBOL”为最后一条记录。因此，当数据读到COBOL，或已经到达表中数据量最大值时，该语句应该停止。实现以上功能的代码如下：

```cobol
    MOVE    'N'   TO  END-FLAG.
    PERFORM   100-MOVE-STATE.
              VARYING   NEW-LENGTH   FROM  1  BY   1
              UNTIL      END-FLAG  =  'Y'
              OR         NEW-LENGTH > 7.
    …
    100-MOVE-STATE.
             MOVE  OLD-COURSES  (NEW-LENGTH)  TO  NEW-COURSES  (NEW-LENGTH).
             IF  NEW-COURSES  (NEW-LENGTH)  =  'COBOL'
                 MOVE  'Y'  TO END-FLAG.
             END-IF.
```

以上代码完成了题目的要求。代码执行后，生成的新表中的各数据内容如下：

- NEW-COURSES（1）：C
- NEW-COURSES（2）：C++
- NEW-COURSES（3）：JAVA
- NEW-COURSES（4）：COBOL

此外，NEW-LENGTH变量包含的值为数字4，表示该新表的长度。

<a id="text00013.html_hh2-188"></a>

## 9.6　嵌套表

嵌套表也叫多维表。嵌套表中含有多条OCCURS语句，各OCCURS语句是一种层次关系，而非并列关系。在COBOL-85标准中，最多允许嵌套7层。其实在最新的代码标准中，最好不要超过3层的嵌套。

<a id="text00013.html_hh3-189"></a>

### 9.6.1　如何定义嵌套表

首先从最基本的2层嵌套表开始学习。2层嵌套表也叫二维表，其中包含两条层次关系的OCCURS语句。以下代码定义了一个2层嵌套表：

<span id="text00013.html_pg198"></span>

```cobol
    01   NESTED-TABLE-2.
         05   TABLE-ROW   OCCURS  2  TIMES.
               10    TABLE-COLUMN  OCCURS   3  TIMES.
                      15   TABLE-ITEM-1         PIC X(1).
                      15   TABLE-ITEM-2         PIC X(2).
```

该表中的数据存储结构如图9.1所示。

<img src="images/Image00048.jpg" style="width:80.0%" alt="image" />

图9.1　2层嵌套表的存储结构

根据2层嵌套表的定义方式，可定义3层嵌套表如下：

```cobol
    01   NESTED-TABLE-3.
         05   TABLE-DEPTH   OCCURS  2  TIMES.
               10    TABLE-ROW-3  OCCURS   2  TIMES.
                      15   TABLE-COLUMN-3  OCCURS  3  TIMES.
                            20   TABLE-ITEM3-1         PIC X(1).
                            20   TABLE-ITEM3-2         PIC X(2).
```

对应于以上定义的3层嵌套表，表中数据存储结构如图9.2所示。

<img src="images/Image00049.jpg" style="width:80.0%" alt="image" />

图9.2　3层嵌套表的存储结构

<span id="text00013.html_pg199"></span>

依次类推，同样可以定义4层嵌套表直到7层嵌套表。（COBOL-85中最多只能嵌套7层。）表中数据的存储方式为依次在上一层嵌套的基础上加上一个“维度”。因此，相应的3层嵌套表也叫三维表，4层嵌套表也叫四维表等等。

<a id="text00013.html_hh3-190"></a>

### 9.6.2　嵌套下标表

嵌套下标表是将下标表进行嵌套生成的。上一小节中定义的两个嵌套表都是嵌套下标表。假设某一2层嵌套下标表的定义如下：

```cobol
    01   NESTED-TABLE-2.
         05   TABLE-ROW   OCCURS  2  TIMES.
               10    TABLE-COLUMN  OCCURS   3  TIMES.
                      15   TABLE-ITEM            PIC X.
```

对于该表，若要引用其中的具体数据，方式如下：

```text
    TABLE-ITEM  ( x1, x2 )
```

或者使用如下方式：

```text
    TABLE-ITEM  ( x1  x2 )
                      ↑
                  此处可没有“，”号，但至少要有一个空格。
```

其中括号中的x1和x2为该数据的两个下标。这两个下标分别对应TABLE-ROW和TABLE-COLUMN变量。因此，x1的取值范围为1～2；x2的取值范围为1～3。

同样，对于一个3层嵌套表，若其定义为：

```cobol
    01   NESTED-TABLE-3.
         05   TABLE-DEPTH   OCCURS  2  TIMES.
               10    TABLE-ROW-3  OCCURS   2  TIMES.
                      15   TABLE-COLUMN-3  OCCURS  3  TIMES.
                            20   TABLE-ITEM-3         PIC X.
```

则对其中具体数据的引用方式如下：

```text
    TABLE-ITEM-3  ( x1, x2, x3 ).
```

或者使用如下方式：

```text
    TABLE-ITEM-3  ( x1  x2  x3 ).
```

以上数据共有3个下标，即x1、x2、x3。这三个下标的对应关系及取值范围分别如下：

- x1对应TABLE-DEPTH，取值范围为1～2。
- x2对应TABLE-ROW-3，取值范围为1～2。
- x2对应TABLE-COLUMN-3，取值范围为1～3。

由此可见，引用嵌套下标表中的数据时，嵌套有几层，该数据相应的就有几个下标。第1个下标对应表中第1层嵌套，第*n* 个下标对应表中第*n* 层嵌套。多层嵌套的时候一定要注意下标。

<a id="text00013.html_hh3-191"></a>

### 9.6.3　嵌套索引表

嵌套索引表是将索引表嵌套而生成的表。嵌套索引表每层嵌套的都是一张索引表，因此有多<span id="text00013.html_pg200"></span> 少层嵌套就有多少个索引。下面定义一个3层嵌套索引表：

```cobol
    01  NESTED-INDEX-TABLE.
    05   TABLE-DEPTH   OCCURS  2  TIMES
                          INDEXED  BY  NDX-A.
          10    TABLE-ROW   OCCURS   4  TIMES
                                INDEXED  BY  NDX-B.
                 15    TABLE-COLUMN   OCCURS  5  TIMES
                                           INDEXED  BY  NDX-C
                                           PIC  X (10).
```

以上定义的嵌套索引表是3层嵌套的，因此也可被称为三维表。其中的每一维度相当于每一层嵌套的数据项。其中每层数据项所占存储空间大小如下：

- 第一层嵌套数据项TABLE-COLUMN所占空间大小为10个字节。并且该数据项重复出现5次。
- 第二层嵌套数据项TABLE-ROW所占空间大小为5个第一层嵌套数据项的总和。由于第一层嵌套数据项TABLE-COLUMN的大小为5个字节。因此，TABLE-ROW所占空间大小通过以下代数式得出：5字节（TABLE-COLUMN的大小）\* 10（TABLE-COLUMN的重复次数）= 50字节

```cobol
    5 字节（TABLE-COLUMN 的大小）* 10（TABLE-COLUMN 的重复次数）= 50 字节
```

- 对于第三层嵌套数据项TABLE-DEPTH，同样可得到其空间大小为：50字节（TABLE-ROW的大小）\* 4（TABLE-ROW的重复次数）= 200字节

```cobol
    50 字节（TABLE-ROW 的大小）* 4（TABLE-ROW 的重复次数）= 200 字节
```

计算以上嵌套索引表中各层嵌套数据的空间大小，主要是为了下面计算数据偏移量。结合前面所学知识，索引表中的索引在内存中存储的是所引用数据的偏移量。此偏移量的大小即索引在内存中所存储的真实数值。

下面，首先类似于嵌套下标表，对以上嵌套索引表任意引用一条数据如下：

```text
    TABLE-COLUMN   （2 ，3，1）
```

其中括号中各个数字对应的索引如下：

- 2对应索引变量NDX-A，即第三层嵌套索引变量。
- 3对应索引变量NDX-B。即第二层嵌套索引变量。
- 1对应索引变量NDX-C。即第一层嵌套索引变量。

结合前面计算得到的各层嵌套数据的空间大小：

- 第三层嵌套数据项TABLE-DEPTH每条大小为200字节。
- 第二层嵌套数据项TABLE-ROW每条大小为50字节。
- 第一层嵌套数据项TABLE-COLUMN每条大小为10字节。

得到该条数据的实际偏移量为。

```text
    TABLE-COLUMN（2 ，3，1）的偏移量 =（2 * 200 + 3 * 50 +1*10）字节 = 560 字节
```

其中，各个index变量在内存中的实际数值大小分别如下所示：

- NDX-A实际数值为2\*200=400。
- NDX-B实际数值为3\*50=150。

<span id="text00013.html_pg201"></span>

- NDX-C实际数值为1\*10=10。

此外，有时还常常对嵌套索引表中的数据以如下方式进行引用：

```text
    TABLE-COLUMN   （NDX-A+2 ，NDX-B+3，NDX-C-1）
```

此时计算该条数据偏移量大小的式子为：

```text
    TABLE-COLUMN   （NDX-A+2 ，NDX-B+3，NDX-C-1）的偏移量  =
                                  NDX-A 在内存中的实际数值大小 + 2 * 200
                               +  NDX-B 在内存中的实际数值大小 + 3 * 50
                               +  NDX-B 在内存中的实际数值大小 - 1 * 10
```

<a id="text00013.html_hh2-192"></a>

## 9.7　小结

本章首先讲解了索引表和其他相关的内容。学习这部分内容，需要理解索引表的概念及其特点；掌握如何使用SET语句对索引表中的索引进行相关操作；掌握如何使用SEARCH语句和SEARCH ALL语句对索引表进行查找。

接着对定长表、变长表以及嵌套表进行了介绍。学习这部分内容，需要理解定长表和变长表的概念；掌握如何定义和使用变长表；掌握如何定义和使用嵌套表。

<a id="text00013.html_hh3-193"></a>

### 习题

1．对于索引嵌套表要注意哪些方面？

2．SEARCH语句有什么特点？

</div>

<span id="text00014.html"></span>

<a id="text00014.html_chapter"></a>

<div class="chapter">

# 第10章　程序的调试与测试

我们知道，在编写完COBOL程序之后，必须要进行程序的调试与测试，要不然我们如何证明程序是否能实现功能并且没有基本的错误呢？事实上，在COBOL软件的生命周期中，大部分时间都是在做后期的维护。维护是建立在程序的调试与测试的基础之上的，因此本章讲解调试与测试的内容。

<a id="text00014.html_hh2-194"></a>

## 10.1　调试与测试

调试我们一般称为Debug，是针对程序源代码的查错与排错；而测试则通常被称为Test，主要是对软件产品性能进行分析。下面分别对二者的基本概念进行具体的介绍。

<a id="text00014.html_hh3-195"></a>

### 10.1.1　什么是程序的调试

程序的调试实际上属于程序开发的一部分。并且，一个人Debug能力的大小通常也反映了其开发能力的大小。程序的调试主要是指在开发过程中以及开发完成后对程序源代码的查错与排错。调试程序的目的是为了确定和修复造成程序不良功能的原因，为了保证程序的正确性。在程序的编写之中，任何人都难免会出现这样或那样的错误，此时便需要不断地对程序进行调试。例如，下面为一段COBOL中的小程序：

```cobol
    IDENTIFICATION   DIVISION.
    PROGRAM-ID.      ERROR-PROG.
    AUTHER.          XXX.
    *
    ENVIRONMENT   DIVISION.
    *
     DATA  DIVISION.
     01     OUTPUT-DATA  PIC X(20).
    *
     PROCEDURE   DIVISION.
     100-INIT-STATE.
           MOVE  'hello world'  TO  OUTPUT-DATA.
     200-OUTPUT-SATE /*此处的句点没有标注，错误*/
           DISPLAY  OUTPUT-DATA.
             STOP  RUN.
```

在编码中因处理过程或语句的句点没有标注而造成程序不能正确编译是时有发生的。此时必须要对程序进行调试。此外，有时程序虽然能够被编译运行，但却得不到所期望的运行结果。这<span id="text00014.html_pg203"></span> 时也需要对程序进行调试。

<a id="text00014.html_hh3-196"></a>

### 10.1.2　什么是程序的测试

程序的测试和程序的开发是两种不同的工作性质。然而，二者同时又是紧密相连的，在具体工作中需要经常联系和配合。

测试主要是针对由程序所形成的软件产品的性能而言的。用于进行测试的程序，都应该是通过调试之后，可以运行的程序。此外，测试也应该包括对程序算法设计质量的检测。通常而言，一个好的算法应该考虑达到以下4个目标：

- 正确性。此处所说的正确性不仅是指程序能够对于一组特定的输入数据得出正确的结果，而且对于精心选择的典型、苛刻而带有刁难性的几组输入数据也能得出正确的结果。
- 可读性。可读性好坏主要是指其逻辑结构是否清晰，代码注释是否到位等。一段可读性好的代码是利于其后期的维护以及基于此的二次开发的。
- 健壮性。健壮性是指当输入数据非法时，算法也能适当地做出反应或进行处理。而不至于产生莫名其妙的输出结果。
- 效率与低存储量需求。效率是指算法的执行时间，执行时间越短，效率越高。存储量需求指的是算法在执行过程中所需要的最大存储空间。对于实现同样功能的算法，通常存储量需求越低，该算法越好。

例如，下面为一段求两个数之和的程序。其中一个数字由程序给定，另一个数字由用户从键盘输入。该段程序完整的代码如下：

```cobol
    IDENTIFICATION   DIVISION.
    PROGRAM-ID.      SUM-PROG-ONE.
    AUTHER.          XXX.
    *
    ENVIRONMENT   DIVISION.
    *
    DATA  DIVISION.
     WORKING STORAGE SECTION.
     01   NUM1   PIC   99.
     01   NUM2   PIC   99.
     01   SUM    PIC  999.
    *
    PROCEDURE   DIVISION.
           MOVE   20   TO  NUM1.
           ACCEPT  NUM2.
           ADD NUM1 TO NUM2
                    GIVING SUM.
           DISPLAY  'THE SUM IS:'  SUM.
             STOP  RUN.
```

该段程序在输入正确数据的前提下是可以正常执行的。但是，假若此时用户输入数据是非法的，程序将会产生莫名其妙的输出结果。例如，用户输入的不是数字，而是字母，那么程序所产生的输出结果必将不会如预期的那样。

对于用户输入非数字字符的情况，可以通过如下方式进行处理。以此，便可增强程序的健壮<span id="text00014.html_pg204"></span> 性。修改后的代码如下：

```cobol
    IDENTIFICATION   DIVISION.
    PROGRAM-ID.      SUM-PROG-TWO.
    AUTHER.          XXX.
    *
    ENVIRONMENT   DIVISION.
    *
     DATA  DIVISION.
     WORKING STORAGE SECTION.
     01   NUM1   PIC   99.
     01   NUM2   PIC   99.
     01   SUM    PIC  999.
    *
    PROCEDURE   DIVISION.
          MOVE   20   TO  NUM1.
          ACCEPT  NUM2.
          IF  NUM2  IS  NOT  NUMERIC
               DISPLAY  'INPUT  DATA  ERROR !'
          ELSE
               ADD NUM1 TO NUM2
                         GIVING SUM
           DISPLAY  'THE SUM IS:'  SUM
           END-IF.
            STOP  RUN.
```

<a id="text00014.html_hh2-197"></a>

## 10.2　调试所需处理的错误类型

调试主要是为了查出错误和排除错误。通常而言，此处所说的错误可以分成两大类型：其中一种类型为语法错误；另一种类型为逻辑错误。下面分别对二者进行讲解。

<a id="text00014.html_hh3-198"></a>

### 10.2.1　语法错误

在编写程序时，难免会出现一些所谓的“笔误”。此处的“笔误”，实际上就是程序调试中所说的语法错误。

语法错误是最常见的一种错误，其造成的后果是程序不能正确地被编译和运行。语法错误是相对易于检查和排除的。在COBOL中，可以通过大型机TSO在SDSF里查看所提交程序的编译结果，从而得知程序中的语法错误。实际上，程序的语法错误都是可以通过编译器检测出来的。在COBOL程序中，语法错误主要有以下几种情况：

- 漏写或多写句点结束标志。
- 漏写或多写中画线连字符。
- 代码拼写错误。
- 漏写空格。
- 将字符变量当作数值变量进行处理。
- 错误地使用程序关键字。

<span id="text00014.html_pg205"></span>

- 语句格式错误。

关于第一种情况，在前面的例子中已经讲过。关于连字符和空格的错误同第一种情况下，句点的错误是类似的。将字符变量错当成数值变量处理的情况，在基本数据类型一章中已反复讲到过。关于错误地使用程序关键字的情况，通常在编写大型程序时，使变量名中至少包含一个连字符便可解决。因为COBOL程序中的关键字都是没有连字符的，这样便不会错将变量名命名为关键字了。

下面主要以拼写错误和语句格式错误为例进行讲解。例如，对于下面这段代码，就有两处代码拼写错误：

```cobol
    IDENTIFICATION   DIVISION.
    PROGRAM-ID.      SPELL-ERROR-PROG.
    AUTHER.          XXX.
    *
    ENVIRONMENT   DIVISION.
    *
    DATA  DIVISION.
    WORKING STORAGE SECTION.
     01   TEST-DATA    PIC  X(12).
    *
    PROCEDURE   DIVISION.
         MOVE  'hello world!'  TO  TEST-DATE. /*此处错误*/
         PRINTF  TEST-DATA.  /*此处错误*/
            STOP  RUN.
```

该段代码中的第一处语法错误是将变量名TEST-DATA错写成了TEST-DATE。变量名拼写错误是很容易出现的，尤其是在大型程序中。此外，该段代码中的第二处错误是将语句名DISPLAY写成了PRINTF。这种错误往往是初学者容易犯，随着开发经验增多，这种错误便会相对减少。

下面这段代码使用了EVALUATE语句进行多重条件判断。但在该语句的使用格式上出现了错误，代码如下：

```cobol
    IDENTIFICATION   DIVISION.
    PROGRAM-ID.      FORMAT-ERROR-PROG.
    AUTHER.          XXX.
    *
    ENVIRONMENT   DIVISION.
    *
    DATA  DIVISION.
    WORKING STORAGE SECTION.
     01   TEST-NUM    PIC  9.
    *
    PROCEDURE   DIVISION.
          ACCEPT  TEST-NUM.
          EVALUATE  /*此处错误*/
            WHEN  TEST-NUM = 1
               DISPLAY  'TEST NUM IS 1'
            WHEN  TEST-NUM = 2
               DISPLAY  'TEST NUM IS 2'
            WHEN  TEST-NUM = 3
               DISPLAY  'TEST NUM IS 3'
          END-EVALUATE.
            STOP  RUN.
```

<span id="text00014.html_pg206"></span>

该段代码使用了EVALUATE语句，但其使用格式是错误的。根据前面所讲的EVALUATE语句的正确使用格式，该段代码修正后应该如下：

```cobol
    IDENTIFICATION   DIVISION.
    PROGRAM-ID.      FORMAT-CORRECT-PROG.
    AUTHER.          XXX.
    *
    ENVIRONMENT   DIVISION.
    *
    DATA  DIVISION.
    WORKING STORAGE SECTION.
     01   TEST-NUM    PIC  9.
    *
    PROCEDURE   DIVISION.
         ACCEPT  TEST-NUM.
         EVALUATE TRUE
           WHEN  TEST-NUM = 1
               DISPLAY  'TEST NUM IS 1'
           WHEN  TEST-NUM = 2
               DISPLAY  'TEST NUM IS 2'
           WHEN  TEST-NUM = 3
               DISPLAY  'TEST NUM IS 3'
         END-EVALUATE.
          STOP  RUN.
```

此外，通过SDSF虽然可以看到COBOL程序在编译中的报错信息。但是，程序作为一个整体，是牵一发而动全身的。因此，在SDSF里看到的报错信息，问题常常并不出现在该处，而是由于此前的错误所造成的。这时，便需要根据调试经验和调试能力进行查错和排错了。

最后需要注意的是，单一的错误在编译中往往会造成多处报错，比如变量的定义错误等。因此，此时应最先修改数据部中的错误，这样便不会在其后的过程部中反复出现同类错误了。

<a id="text00014.html_hh3-199"></a>

### 10.2.2　逻辑错误

逻辑错误通常是指程序虽然可以被编译和运行，但其运行的结果却并不是所期望的。由于程序此时在编译中并不会报错，因此逻辑错误通常比语法错误更加难以发现和排除。而且逻辑错误，我们一定要跟自己的输入与输出比较才能得出。

例如，下面这段代码要实现的功能是依次判断FIRST-DOOR和SECOND-DOOR是否为Y。其中FIRST-DOOR相当于第一道门，SECOND-DOOR相当于第二道门。只有进入第一道门，方能进入第二道门。在这两个数据都为Y的情况下，表示其对应的门可以通过。代码如下：

```cobol
    IDENTIFICATION   DIVISION.
    PROGRAM-ID.      LOGICAL-ERROR-PROG.
    AUTHER.          XXX.
    *
    ENVIRONMENT   DIVISION.
    *
    DATA  DIVISION.
    WORKING STORAGE SECTION.
     01   FIRST-DOOR       PIC  X.
     01   SECOND-DOOR    PIC  X.
    *
    PROCEDURE   DIVISION.
           MOVE  'Y'  TO  FIRST-DOOR.
           MOVE  'N'  TO  SECOND-DOOR.
           IF  FIRST- = 'Y'
               DISPLAY 'PASSED THE FIRST DOOR'
               IF  DATA-TWO = 'Y'
                   DISPLAY 'PASSED THE SECOND DOOR'
           ELSE
               DISPLAY 'COULD NOT PASS'
           END-IF.
             STOP  RUN.
```

<span id="text00014.html_pg207"></span>

该段代码的本意是当FIRST-DOOR不为Y时，直接输出COULD NOT PASS。当FIRST-DOOR为Y时，则继续判断SECOND-DOOR的内容。但根据前面我们所学的嵌套IF语句知识，该代码中的ELSE将匹配第二个IF，于是将得到如下输出结果：

```text
    COULD NOT PASS
```

根据条件，FIRST-DOOR为Y，SECOND-DOOR为N，因此应该能够通过第一道门。然而该程序输出的结果却是COULD NOT PASS，表示连一道门都不能通过。此处便是出现了逻辑错误。该逻辑错误是由于错误地使用了嵌套IF语句的逻辑结构而造成的。为实现题中所指定的功能，正确的代码应该如下：

```cobol
    IDENTIFICATION   DIVISION.
    PROGRAM-ID.      LOGICAL-CORRECT-PROG.
    AUTHER.          XXX.
    *
     ENVIRONMENT   DIVISION.
    *
     DATA  DIVISION.
     WORKING STORAGE SECTION.
     01   FIRST-DOOR       PIC  X.
     01   SECOND-DOOR    PIC  X.
    *
    PROCEDURE   DIVISION.
          MOVE  'Y'  TO  FIRST-DOOR.
          MOVE  'N'  TO  SECOND-DOOR.
          IF  FIRST- = 'Y'
              DISPLAY 'PASSED THE FIRST DOOR'
              IF  DATA-TWO = 'Y'
                  DISPLAY 'PASSED THE SECOND DOOR'
              END-IF
          ELSE
              DISPLAY 'COULD NOT PASS'
          END-IF.
            STOP  RUN.
```

<span id="text00014.html_pg208"></span>

该段代码执行后，程序应该有如下输出结果：

```text
    PASSED THE FIRST DOOR
```

最后还需注意的是，有时在代码中并没有错误，但程序仍然不能正常地编译和运行。此时，错误是发生在系统上面的。例如，读入的文件已被删除，或者程序所在的数据集空间不够等。这时程序便会出现ABEND（ABnormal End of program），即非正常结束的错误信息。其中数据集空间不够在实际开发中会经常遇到。

此外需要补充的一点是，程序出现ABEND错误时也会相应地给出错误信息编号。例如，下面就为两则常见的错误编号及其对应的错误内容：

- S322。表示程序中存在死循环。此时通常需要检查PERFORM语句进行排错。
- S722。表示程序超出了可打印输出的行数。此时通常需要检查循环结构中的打印输出语句，或者检查多余的DISPLAY语句进行排错。

<a id="text00014.html_hh2-200"></a>

## 10.3　增殖式调试方法

调试程序往往比编写程序花费的时间要更多。通常，可以使用增殖式调试方法以提高整个调试和开发的效率。

所谓增殖式调试方法，简单地说就是先开发出整个程序的一部分，调试直至其无误后，再继续开发。并且，这是一个不断反复的过程，即开发一部分，调试，再开发下一部分，再调试……直到开发出整个程序为止。这样做能够保证程序开发的执行进度，使得程序最终能够如期完成。否则，如果等整个程序编写好之后再进行调试，其调试过程将变得非常复杂。并且很有可能发现程序在最开始便出现了严重的错误，这样造成的后果将不堪设想。这个只是个人喜好问题，大家可以自行选择。

例如，对于任何一款软件产品而言，实际上都可分为两大部分：其一是界面部分；其二是功能部分。使用COBOL在大型机上所编写的软件，界面部分通常是通过CICS实现的。关于CICS，将在后面的模拟项目中进行详细讲解。关于功能部分，通常MIS系统都必不可少地包含下面4大功能：

- 增加数据功能。能够通过文件或输入向系统中添加数据，并存放在指定位置中。
- 删除数据功能。能够对系统中已有数据进行删除，并且删除后保存原来系统中的数据结构不变。
- 修改数据功能。能够对系统中已有数据内容进行修改，修改过程中不得破坏其他数据内容。
- 查询数据功能。能够对系统中已有数据内容进行查询，查询得到的数据必须正确、完整。

下面不妨以银行账户管理系统模型为例来说明这4大功能的实现。通常，首先应该编写其功能主菜单的代码，完整的代码如下：

<span id="text00014.html_pg209"></span>

```cobol
    IDENTIFICATION   DIVISION.
    PROGRAM-ID.      MIS-TEST-PROG.
    AUTHER.          XXX.
    *
    ENVIRONMENT   DIVISION.
    *
    DATA  DIVISION.
    WORKING STORAGE SECTION.
     01   ADD-FUNC       PIC  X(10).
     01   DELETE-FUNC     PIC  X(10).
     01   MODIFY-FUNC    PIC  X(10).
     01   INQUIRE-FUNC   PIC  X(10).
     01   FUNC-CHOICE    PIC  X(10).
    *
    PROCEDURE   DIVISION.
    INITIAL-PROCESS.
          MOVE  'ADD'  TO  ADD-FUNC.
          MOVE  'DELETE'  TO  DELETE-FUNC.
          MOVE  'MODIFY'  TO  MODIFY-FUNC.
          MOVE  'INQUIRE'  TO  INQUIRE-FUNC.
    SELECT-PROCESS.
          ACCEPT  FUNC-CHOICE.
          EVALUATE  FUNC-CHOICE
             WHEN ADD-FUNC
              DISPLAY 'ADD FUNCTION ACTIVATE'
             WHEN DELETE-FUNC
              DISPLAY 'DELETE FUNCTION ACTIVATE'
            WHEN MODIFY-FUNC
              DISPLAY 'MODIFY FUNCTION ACTIVATE'
            WHEN INQUIRE-FUNC
              DISPLAY 'INQUIRE FUNCTION ACTIVATE'
          END-EVALUATE.
            STOP  RUN.
```

然后对以上程序进行调试。当调试无误后，继续进行编码。通常，将增加数据等具体功能模块作为一个单独的程序进行开发。待该功能模块调试无误后，再将其连接到功能主菜单中进行调试。由于调用外部程序目前还没讲到，因此作为一个系统模型，我们这里以程序中的处理过程取代程序模块。则在本次调试完成后，继续编码如下：

```cobol
    IDENTIFICATION   DIVISION.
    PROGRAM-ID.      MIS-TEST-PROG.
    AUTHER.           XXX.
    *
    ENVIRONMENT   DIVISION.
    *
    DATA  DIVISION.
    WORKING STORAGE SECTION.
     01   ADD-FUNC       PIC  X(10).
     01   DELETE-FUNC     PIC  X(10).
     01   MODIFY-FUNC    PIC  X(10).
     01   INQUIRE-FUNC   PIC  X(10).
     01   FUNC-CHOICE    PIC  X(10).
    *
    PROCEDURE   DIVISION.
    INITIAL-PROCESS.
          MOVE  'ADD'  TO  ADD-FUNC.
          MOVE  'DELETE'  TO  DELETE-FUNC.
          MOVE  'MODIFY'  TO  MODIFY-FUNC.
          MOVE  'INQUIRE'  TO  INQUIRE-FUNC.
    SELECT-PROCESS.
          ACCEPT  FUNC-CHOICE.
          EVALUATE  FUNC-CHOICE
             WHEN ADD-FUNC
              PERFORM 100-ADD-PROCESS
             WHEN DELETE-FUNC
              PERFORM 200-DELETE-PROCESS
             WHEN MODIFY-FUNC
              PERFORM 300-MODIFY-PROCESS
             WHEN INQUIRE-FUNC
              PERFORM 400-INQUIRE-PROCESS
          END-EVALUATE.
            STOP  RUN.
     100-ADD-PROCESS.
          …
     200-DELETE-PROCESS.
          …
     300-MODIFY-PROCESS.
          …
     400-INQUIRE-PROCESS.
          …
```

<span id="text00014.html_pg210"></span>

如此，便是通过增殖式调试方法完成程序开发及调试的大体步骤。需要注意的是，在实际开发中，这个系统要比以上代码复杂得多。例如在界面上就要用到CICS；数据存储上通常会用到VSAM文件；数据管理上一般要用到DB2数据库；模块之间要用到程序调用等。此处只是使用一个模型，主要用于介绍增殖式调试方法的基本思想。总之，增殖式调试方法的基本步骤如下：

1．编写程序的一部分代码（通常最初为主功能菜单），并进行调试。

2．编写程序的另一部分代码，并进行调试。

3．将该段代码连接到上一代码中进行调试。

4．继续编写下一段代码，重复以上步骤，直至整个程序编写完毕。

实际上，增殖式调试方法是将调试分散到各开发阶段之中，边开发，边调试。这样做的好处主要有以下两点：

- 使错误相对独立，不会使一个模块的错误影响到另一个模块的执行。
- 能够尽早发现错误并予以排除，不至于到了最后积重难返。

<span id="text00014.html_pg211"></span>

<a id="text00014.html_hh2-201"></a>

## 10.4　使用DISPLAY语句辅助调试

在程序的实际调试过程中，借助DISPLAY语句进行调试往往是一个不错的选择。在程序中使用DISPLAY语句主要是用来输出显示一些中间变量。通过中间变量的结果，可以更方便地知道数据流的走向，更方便地查找错误进而调式。此外，用于调试的DISPLAY语句和用于输出的DISPLAY语句是不同的。用于调试的DISPLAY语句根据情况而临时添加，在调试完成后应该删除它。

例如，下面这段程序根据数学中的等差数列求和公式计算1～100间的自然数总和。其中等差数列的求和公式为：

```text
     总和 =（首项 + 末项） *  项数  /  2
```

相应的代码如下：

```cobol
    …
    DATA  DIVISION.
    WORKING STORAGE SECTION.
     01   FIRST-ITEM        PIC     9.
     01   LAST-ITEM         PIC    99.
     01   ITEM-ACCT        PIC    99.
     01   ITEM-SUM         PIC  9999.
    *
    PROCEDURE   DIVISION.
           MOVE  1  TO  FIRST-ITEM.
           MOVE  100  TO  LAST-ITEM.
           MOVE  10   TO  ITEM-ACCT.
           COMPUTE  ITEM-SUM = ( FIRST-ITEM + LAST-ITEM)
                                     * ITEM-ACCT / 2
           DISPLAY  'THE SUM IS:         '  ITEM-SUM.
           DISPLAY  'THE FIRST ITEM IS:   '  FIRST-ITEM.
           DISPLAY  'THE LAST ITEM IS:    '   LAST-ITEM.
           DISPLAY  'THE ITEM ACCOUNT IS:'   ITEM-ACCT.
           STOP  RUN.
```

该段代码运行后的结果如下所示：

```text
    THE SUM IS:           505
    THE FIRST ITEM IS:    1
    THE LAST ITEM IS:     100
    THE ITEM ACCOUNT IS:10
```

通过DISPLAY语句显示的结果，可以看到此处的错误是由于项数写错引起的。项数应该为100，而此处则为10，少写了一个0。如此，通过DISPLAY语句，便很方便地知道了程序的错误所在。下面将该程序进行了修正。最后，当运行结果正确时，应该将用于辅助调试的DISPLAY语句删除掉。最终代码如下：

```cobol
    …
    DATA  DIVISION.
    WORKING STORAGE SECTION.
     01   FIRST-ITEM        PIC     9.
     01   LAST-ITEM         PIC    99.
     01   ITEM-ACCT        PIC    99.
     01   ITEM-SUM         PIC  9999.
    *
    PROCEDURE   DIVISION.
           MOVE  1  TO  FIRST-ITEM.
           MOVE  100  TO  LAST-ITEM.
           MOVE  100  TO  ITEM-ACCT.
           COMPUTE  ITEM-SUM = ( FIRST-ITEM + LAST-ITEM)
                                     * ITEM-ACCT / 2
           DISPLAY  'THE SUM IS: '  ITEM-SUM.
            STOP  RUN.
```

<span id="text00014.html_pg212"></span>

该段代码运行后，将得到如下正确的结果：

```text
    THE SUM IS:  5050
```

此外需要说明的是，本章前面所讨论的调试与测试是针对整个程序而言的。对于整个程序，有时也会在标志部和环境部出现错误。因此，前面的示例程序都将标志部和环境部的代码包含在其中。此处只讨论如何使用DISPLAY语句辅助调试，只和数据部与过程部有关。因此同前面章节一样，此处将标志部和环境部省略掉了。

<a id="text00014.html_hh2-202"></a>

## 10.5　测试基本类型

通常来说，测试大体上可以分为两种基本类型：其中一种类型称作黑盒测试，有的地方也叫黑箱子测试；另一种类型称作白盒测试，有的地方也叫白箱子测试。以下分别予以讲解。

<a id="text00014.html_hh3-203"></a>

### 10.5.1　黑盒测试

黑盒测试是将系统看成一个黑盒子进行测试，是指测试时不用考虑程序内部的逻辑，而只从程序外部对其进行测试。从程序外部进行测试，通常就是根据需求规格说明书的要求，来检查程序的功能是否符合它的功能说明。因此，黑盒测试在专业上，也可称作功能测试或数据驱动测试。

例如，某一程序的功能是根据用户任意输入的一个数字而产生相应的输出。其中若输入一个负数，则输出该负数的绝对值；若输入一个正数，则判断该数为奇数还是偶数，并产生相应输出信息；若输入的既非正数也非负数，同样也产生相应的提示信息。则实现以上功能的代码如下：

```cobol
    …
    DATA  DIVISION.
    WORKING STORAGE SECTION.
     01   TEST-NUM      PIC     S9.
     01   TEMP-QUOT    PIC       9.
     01   TEST-REMAIND  PIC       9.
    *
    PROCEDURE   DIVISION.
            ACCEPT   TEST-NUM.
            EVALUATE  TRUE
               WHEN  TEST-NUM < 0
                   DISPLAY  TEST-NUM
               WHEN  TEST-NUM > 0
                   PERFORM  PLUS-NUM-PROC
               WHEN  OTHER
                   DISPLAY  'NOT PLUS NOR MINUS NUMBER'
           END-EVALUATE.
             STOP  RUN.
    PLUS-NUM-PROC.
            DIVIDE  TEST-NUM  BY  2  GIVING  TEMP-QUOT
                      REMAINDER  TEST-REMAIND.
            IF  REMAINDER = 0
                   DISPLAY  ' PLUS AND EVEN NUMBER '
             ELSE
                   DISPLAY  ' PLUS AND ODD NUMBER'
              END-IF.
```

<span id="text00014.html_pg213"></span>

下面根据功能要求进行黑盒测试。若输入测试数据－9，则产生以下输出信息：

```cobol
    9
```

若输入测试数据9，则产生以下输出信息：

```text
    PLUS AND ODD NUMBER
```

若输入测试数据4，则产生以下输出信息：

```text
    PLUS AND EVEN NUMBER
```

若输入测试数据0，则产生以下输出信息：

```text
    NOT PLUS NOR MINUS NUMBER
```

通过以上测试，得到了程序所产生的全部输出信息。由此，便完成了黑盒测试。通过黑盒测试，可以证实该程序完成了题目所指定的要求。

<a id="text00014.html_hh3-204"></a>

### 10.5.2　白盒测试

白盒测试是基于系统内部逻辑结构而进行的测试。进行白盒测试时，测试人员必须了解程序内部结构。通常，此时不仅需要看需求规格说明书，还要看概要设计说明书、详细设计说明书以及程序源代码。白盒测试在专业上也叫结构测试或逻辑驱动测试。

由于白盒测试是建立在程序内部结构基础上的，因此根据内部结构覆盖标准不同有多种测试用例。以下分别予以介绍。在介绍之前，首先来看一个示例程序内部结构流程图，如图10.1所示。

根据以上程序内部结构，下面分别讲解各种基于不同覆盖标准的白盒测试用例。

#### 1．语句覆盖

语句覆盖就是选择足够的测试用例，使程序中的每条语句都能至少执行一遍。对于以上示例程序结构，由于其内部只有两条用于功能执行的语句，因此测试数据可以为以下两组：

```text
    a=0, b=1, c=1, d=1
    a=0, b=0/x, c=x/0, d=x
```

需要说明的是，此处为便于讨论，只假设各种数据仅存在1和0这两种取值情况。当取值为x时，表示既可取0也可取1。此处的等号表示该测试数据的取值，反斜杠表示对应的两种情况下<span id="text00014.html_pg214"></span> 任取一种。例如，上面第二组测试数据实际上为下面两组数据中的任意一组：

```text
    a=0, b=0, c=x, d=x
    a=0, b=x, c=0, d=x
```

语句覆盖实际上是一种最弱的覆盖。其覆盖标准仅能保证每条语句能够顺利执行，但无法发现逻辑运算的错误。

<img src="images/Image00050.jpg" style="width:80.0%" alt="image" />

图10.1　用于白盒测试的示例程序内部结构流程图

#### 2．判定覆盖

判定覆盖是指选择足够的测试用例，使程序中每个判定的所有可能结果都至少出现一次。对于以上示例程序结构，其中共有3处判定，每一个判定结果都有2种。因此，测试数据可以为以下6组：

```text
    a=1, b=x, c=x, d=x
    a=0, b=x, c=x, d=x
    a=0, b=0/x, c=x/0, d=x
    a=0, b=1, c=1, d=x
    a=0, b=1, c=1, d=1
    a=0, b=1, c=1, d=0
```

判定覆盖比语句覆盖要强，满足判定覆盖的测试用例一定也能够满足语句覆盖。但是，若程序中的判定是由几个条件联合构成的，它不一定能发现每个条件的错误。

此外需要说明的是，以上测试数据中第4组数据实际上已经涵盖了第5组数据和第6组数据。这里只是为了体现逻辑上的处理顺序，在实际中通常是可以去掉重复的测试数据的。

#### 3．条件覆盖

条件覆盖指选择足够的测试用例，使得判定中每个条件的所有可能结果至少出现一次。示例程序中，3个判定内分别有a、b、c、d共4个条件。因此，测试数据可以为以下5组：

<span id="text00014.html_pg215"></span>

```text
    a=1, b=x, c=x, d=x
    a=0, b=1, c=0, d=x
    a=0, b=0, c=1, d=x
    a=0, b=1, c=1, d=0
    a=0, b=1, c=1, d=1
```

条件覆盖同样也比语句覆盖要强，满足条件覆盖的测试用例也一定能够满足语句覆盖。但是，条件覆盖不一定能覆盖程序中的全部分支。

#### 4．判定／条件覆盖

判定／条件覆盖相当于判定覆盖和条件覆盖的综合。一方面，判定／条件覆盖要求判定中每个条件的所有可能结果至少出现一次。另一方面，判定／条件覆盖同时也要求判定本身的所有可能结果至少出现一次。对于以上示例程序，此时测试数据可以为以下几组：

```text
    a=1, b=x, c=x, d=x
    a=0, b=x, c=x, d=x
    a=0, b=0, c=1, d=x
    a=0, b=1, c=0, d=x
    a=0, b=1, c=1, d=x
    a=0, b=1, c=1, d=1
    a=0, b=1, c=1, d=0
```

判定／条件覆盖综合了判定覆盖和条件覆盖，因此是一种更强的覆盖。满足判定／条件覆盖的测试用例也一定能够满足条件覆盖、判定覆盖和语句覆盖。

#### 5．条件组合覆盖

条件组合覆盖使每个判定中条件结果的所有可能组合至少出现一次。注意，此处所说的结果组合和单纯的结果是不同的。例如，对于“b=1, c=1?”判定，通过两组数据便可满足其中条件的所有可能结果出现一次。但若要求满足结果的所有组合出现一次，则至少需要使用4组数据。对于以上示例程序，此时测试数据可以为以下几组：

```text
    a=1, b=x, c=x, d=x
    a=0, b=x, c=x, d=x
    a=0, b=0, c=0, d=x
    a=0, b=0, c=1, d=x
    a=0, b=1, c=0, d=x
    a=0, b=1, c=1, d=x
    a=0, b=1, c=1, d=0
    a=0, b=1, c=1, d=1
```

条件组合覆盖既可满足判定覆盖，也可满足条件覆盖。实际上，条件组合覆盖是除路径覆盖外最强的一种覆盖。

#### 6．路径覆盖

路径覆盖同前几种覆盖不同，它并不是基于判断和条件的覆盖。路径覆盖指的是程序中每条可能执行到的路径都至少执行一次。对于以上示例程序，此时测试数据可以为以下几组：

```text
    a=0, b=x, c=x, d=x
    a=0, b=1, c=1, d=0
    a=0, b=1, c=1, d=1
    a=0, b=0/x, c=x/0, d=x
```

<span id="text00014.html_pg216"></span>

路径覆盖也是一种比较强的覆盖。但是，路径覆盖并未考虑判定条件结果的组合，因此并不能代替条件覆盖和条件组合覆盖。

<a id="text00014.html_hh2-205"></a>

## 10.6　测试基本步骤

测试的基本步骤依次为单元测试、集成测试、确认测试、系统测试。下面以一个银行账户在线交易信息管理系统为例，分别对以上测试步骤进行讲解。

#### 1．单元测试（有名单体测试）

在实际开发的大型软件系统中，通常是将整个程序划分为几个模块分别进行开发的。模块可以说是软件设计中的最小独立单位。实际上，单元测试正是基于程序模块而进行的测试。如我们要讲的银行账户在线交易信息管理系统，通常可以划分为以下几个模块：

- 用户界面设计模块（在大型机平台上通常通过CICS完成）
- 增加新账户功能模块
- 删除账户功能模块
- 修改账户信息功能模块
- 查询账户信息功能模块
- 账户交易支出功能模块
- 账户交易收入功能模块
- 查询各种统计数据功能模块

单元测试的目的，是对以上各个功能模块进行测试，保证各个模块运行正常。单元测试通常以前面讲到的白盒测试类型为主，并辅之以黑盒测试，通过各种测试用例进行详细测试。单元测试是最基础、最底层的测试。

#### 2．集成测试

当程序各个模块通过单元测试正确无误后，便可将各模块拼装起来进行集成测试了。集成测试主要需要考虑两个问题：其中一个问题是各模块接口之间的数据是否能够正确传输，不被丢失；另一个问题是一个模块的功能在执行时，是否会影响到另一个模块的功能执行。集成测试实际上也是分为两种方式的，分别如下：

- 一次性集成方式
- 增殖式集成方式

对于示例的系统，若使用一次性集成方式，便是将其中总共8个模块全部拼装起来后进行测试。此时相当于是对整个完整的系统进行测试，测试次数仅为1次，但测试复杂度较高。

若使用增殖式集成方式，则是将一个个模块逐步拼装起来进行测试。例如，可以先将增加新账户功能模块和删除账户功能模块拼装起来进行测试。测试无误后，再将修改账户信息功能模块拼装进来进行测试。依次类推，直至将所有模块拼装并测试完毕。若按以上这种集成方式，则测试次数总共需要7次，但每次测试的复杂度相对较低。当程序模块较多时，推荐使用增殖式集成方式进行测试。

<span id="text00014.html_pg217"></span>

#### 3．确认测试

确认测试是在集成测试完成之后进行的。此时，主要是根据需求规格说明书进行测试。确认测试的目的是验证软件产品的功能及性能等是否满足用户的需求。确认测试主要是通过黑盒测试进行的。对于示例的系统，主要是将其作为一个软件产品进行测试，并在最后请用户进行验收。

#### 4．系统测试

系统测试是将软件产品放在实际运行环境中进行投入生产应用之前的最后一轮测试。此处所说的实际运行环境，包括实际运行的软硬件平台、接口、外设、支持软件、数据和人员等。最后需要说明的是，测试作为一门单独的行业，是具有一个完整的知识体系结构的。这里只是大致介绍了一下最基本的概念和方法。由于开发和测试是紧密相关的，因此了解一下测试的知识对于学习开发是有必要的。

<a id="text00014.html_hh2-206"></a>

## 10.7　数据合法性检测

数据合法性检测严格地说并不属于程序的测试，但其也是与本章内容相关的。通常，涉及输入数据很多时候并不是合乎要求的。这时便要进行数据合法性检测。数据合法性检测可以直接排除某些关于输入数据非法的错误。同时，数据合法性检测也是加强程序健壮性的一种重要方式。数据合法性检测可以分为几种不同的情况，下面分别作介绍。

<a id="text00014.html_hh3-207"></a>

### 10.7.1　数字与字母检测

有的输入数据只允许为数字，如果输入字母，则会产生相应的错误。此时，便可通过数据合法性检测，将输入为字母的数据排除在外，或进行相应处理。由此也可以加强程序的健壮性。例如，若要求某一系统中的用户编号必须为数字，则下面这段代码便通过限定其用户编号数据必须为数字而实现了数据合法性检测。代码如下：

```cobol
    …
    DATA  DIVISION.
    WORKING STORAGE SECTION.
     01   CUSTOMER-CODE    PIC   X(5).
     01   CUSTOMER-NAME    PIC   X(15).
     …
    *
    PROCEDURE   DIVISION.
          …
          IF  CUSTOMER-CODE   IS   NOT  NUMERIC
              PERFORM   NUMERIC-ERROR-PROC
          END-IF.
          …
     NUMERIC-ERROR-PROC.
           …
            STOP  RUN.
```

由此可见，检测一个数据中是否只包含数字，主要可通过下面两行代码进行：

```cobol
    IF   some-data   IS  NUMERIC …     /*当some-data数据中全部为数字时执行相应操作*/
    IF   some-data   IS  NOT  NUMERIC…  /*当some-data数据中不全为数字时执行相应操作*/
```

<span id="text00014.html_pg218"></span>

与检测数字类似，也可进行数据是否只包含字母的合法性检测。例如，下面这段代码检测其用户姓名是否全部为从A～Z的26个字母。代码如下：

```cobol
    …
    DATA  DIVISION.
    WORKING STORAGE SECTION.
     01   CUSTOMER-CODE    PIC   X(5).
     01   CUSTOMER-NAME    PIC   X(15).
     …
    *
    PROCEDURE   DIVISION.
          …
          IF  CUSTOMER-NAME   IS   NOT  ALPHABETIC
              PERFORM   ALPHABETIC-ERROR-PROC
          END-IF.
          …
     ALPHABETIC-ERROR-PROC.
           …
             STOP  RUN.
```

实际上，对于字母而言，不仅可检测某一数据是否全为字母，还可检测其是否全为大写或小写字母。关于字母的数据合法性检测主要有以下这几条：

```cobol
    IF some-data IS ALPHABETIC …            /*当some-data 数据全部为字母时执行相应操作*/
    IF some-data IS NOT ALPHABETIC …        /*当some-data 数据不全为字母时执行相应操作*/
    IF some-data IS ALPHABETIC-UPPER …      /*当some-data 数据全部为大写字母时执行相应操作*/
    IF some-data IS NOT ALPHABETIC-UPPER …  /*当some-data 数据不全为大写字母时执行相应操作*/
    IF some-data IS ALPHABETIC-LOWER …      /*当some-data 数据全部为小写字母时执行相应操作*/
    IF some-data IS NOT ALPHABETIC-LOWER …  /*当some-data 数据不全为小写字母时执行相应操作*/
```

<a id="text00014.html_hh3-208"></a>

### 10.7.2　数据正负性检测

数据正负性检测主要是针对数值型数据而言的。有时程序要求所输入的数值数据只能为正数、负数或者0。此时，便需要进行数据正负性检测了。

例如，对于某一超市收银系统，要求其售出商品价格的数据必须为正数。此时，通过对其数据进行正负的合法性检测，便可保证达到这一要求。相应代码如下：

```cobol
    …
    DATA  DIVISION.
    WORKING STORAGE SECTION.
     01   SALES-DATA    PIC   9(5).
     …
    *
    PROCEDURE   DIVISION.
          …
          IF  SALES-DATA   IS   NOT  POSITIVE
              PERFORM   SIGN-ERROR-PROC
          END-IF.
          …
     SIGN-ERROR-PROC.
          …
            STOP  RUN.
```

<span id="text00014.html_pg219"></span>

实际上，关于数据正负的合法性检测，主要有以下几条：

```cobol
    IF some-data IS POSITIVE …       /*当some-data数据为正数时执行相应操作*/
    IF some-data IS NOT POSITIVE …   /*当some-data数据不为正数时执行相应操作*/
    IF some-data IS NEGATIVE …       /*当some-data数据为负数时执行相应操作*/
    IF some-data IS NOT NEGATIVE …   /*当some-data数据不为负数时执行相应操作*/
    IF some-data IS ZERO …           /*当some-data数据为0时执行相应操作*/
    IF some-data IS NOT ZERO …       /*当some-data数据不为0时执行相应操作*/
```

<a id="text00014.html_hh3-209"></a>

### 10.7.3　数据范围检测

通常，很多数据都是有一定范围限制的。例如，表示月份的数据必须在1～12之间；表示某一天为星期几的数据必须在1～7之间等。

下面这段代码对一个表示月份的数据进行了范围检测。该数据名称为MONTH-NUM，保存1～12这12个数值数据，分别对应1～12这12个月份。代码如下：

```cobol
    …
    DATA  DIVISION.
    WORKING STORAGE SECTION.
     01   MONTH-NUM    PIC   99.
     …
    *
    PROCEDURE   DIVISION.
          …
          IF   MONTH-NUM < 1 OR > 12
              PERFORM   MONTH-ERROR-PROC
          END-IF.
          …
    MONTH-ERROR-PROC.
          …
            STOP  RUN.
```

此外，我们前面所学的COBOL中的表，其下标Subscript也是应该有一个范围的。下面这段代码便实现了对其范围的数据合法性检测。

```cobol
    …
    DATA  DIVISION.
    WORKING STORAGE SECTION.
     01   TEST-TABLE.
          05  TABLE-ITEMS      PIC X
                                  OCCURES  10  TIMES.
          05  TABLE-SUB        PIC 99   USAGE IS COMP.
     …
    *
    PROCEDURE   DIVISION.
          …
          IF   TABLE-SUB < 1 OR > 10
              PERFORM   SUB-ERROR-PROC
          END-IF.
          …
    SUB-ERROR-PROC.
          …
            STOP  RUN.
```

<span id="text00014.html_pg220"></span>

在该段代码中，所定义的表中应该有10个数据条目，对应10个Subscript。并且，Subscript的范围应该是从1～10这10个自然数。此处通过对其进行范围检测，排除了Subscript越界的潜在错误，增强了程序的健壮性。

<a id="text00014.html_hh3-210"></a>

### 10.7.4　数据顺序检测

有时候，输入数据要求有一定顺序。例如，对于一个公司的员工管理系统来说，新员工的编号数值就应该大于老员工的编号。关于该项要求的数据顺序检测代码如下：

```cobol
    …
    DATA  DIVISION.
    WORKING STORAGE SECTION.
     01   NEW-EMP-CODE    PIC   9(5).
     01   OLD-EMP-CODE    PIC    9(5).
     …
    *
    PROCEDURE   DIVISION.
          …
          IF   NEW-EMP-CODE < OLD-EMP-CODE
              PERFORM   SEQUENCE-ERROR-PROC
          END-IF.
          …
     SEQUENCE-ERROR-PROC.
          …
            STOP  RUN.
```

此外，对于索引文件，后一个索引往往应该比前一个索引的数值要大。此时，同样也需要进行关于数据顺序的检测。

<a id="text00014.html_hh3-211"></a>

### 10.7.5　数据存在检测

此处所说的数据存在检测，主要是指检测某一变量中是否存在有数据。当变量中不存在数据时，该变量中通常包含的是空格。因此，可以通过检测某一变量是否全部为空格，从而检测该变量中的数据是否存在。例如，下面这一段代码便进行了数据存在检测：

```cobol
    …
    DATA  DIVISION.
    WORKING STORAGE SECTION.
     01   TEST-DATA    PIC   X(5).
      …
    *
    PROCEDURE   DIVISION.
          …
          IF   TEST-DATA = SPACES
              PERFORM   EXIST-ERROR-PROC
          END-IF.
          …
    EXIST-ERROR-PROC.
           …
             STOP  RUN.
```

<span id="text00014.html_pg221"></span>

最后需要说明的是，数据合法性检测实际上并不只有以上5种。数据合法性检测主要是为了保证输入数据为合法数据。不同要求的输入数据有着不同方式的数据合法性检测。

<a id="text00014.html_hh2-212"></a>

## 10.8　错误信息列表

错误信息列表是将程序中所涉及的各种错误信息，集中在一起形成一个错误的数据集。错误信息列表在大型程序中经常会用到。需要说明的是，此处所说的错误并非编码中的语法错误和逻辑错误。此处的错误通常是指程序在实际使用中产生的错误，如用户输入数据错误、程序处理过程错误等。在我们的实际项目中，会对种种的错误进行分类，对于报错的消息会统一进行管理。

例如，为保证程序的健壮性，某一系统需要针对以下错误进行相应的输出提示：

- 非法的功能选择
- 输入数据为空
- 输入数据非法
- 在需要输入数字时，没有输入数字
- 在需要输入字母时，没有输入字母
- 程序在处理过程中出错

根据以上错误类型，可定义错误信息列表如下：

```cobol
    01  ERROR-MESSAGE-VALUES.
         05       PIC X(25)   VALUE  'INVALID OPTION SELECTED'
         05       PIC X(25)   VALUE  'INPUT DATA REQUIRED'
         05       PIC X(25)   VALUE  'INVALID INPUT DATA'
         05       PIC X(25)   VALUE  'DATA NOT NUMERIC'
         05       PIC X(25)   VALUE  'DATA NOT ALPHABETIC'
         05       PIC X(25)   VALUE  'PROCESSING ERROR'
    01  ERROR-MESSAGE-TABLE
         REDEFINES  ERROR-MESSAGE-VALUES.
         05       ERROR-MESSAGE   PIC X(25)   OCCURS 6 TIMES.
```

由此可见，错误信息列表实际上首先是将各条错误输出信息列在一起。在所有的错误输出信息列完后，再通过REDEFINES将其定义为一张表。错误信息列表在程序中的使用方式如下：

```cobol
    …
    DATA  DIVISION.
    WORKING STORAGE SECTION.
    01  ERROR-MESSAGE-VALUES.
         05       PIC X(25)   VALUE  'INVALID OPTION SELECTED'
         05       PIC X(25)   VALUE  'INPUT DATA REQUIRED'
         05       PIC X(25)   VALUE  'INVALID INPUT DATA'
         05       PIC X(25)   VALUE  'DATA NOT NUMERIC'
         05       PIC X(25)   VALUE  'DATA NOT ALPHABETIC'
         05       PIC X(25)   VALUE  'PROCESSING ERROR'
    01  ERROR-MESSAGE-TABLE
         REDEFINES  ERROR-MESSAGE-VALUES.
         05       ERROR-MESSAGE   PIC X(25)   OCCURS 6 TIMES.
    01  TEST-NUM   PIC X.
    01  PRINT-ERROR-MESSAGE   PIC X(25).
    …
    *
    PROCEDURE   DIVISION.
          …
          ACCEPT  TEST-NUM
          IF  TEST-NUM = SPACES
               MOVE  ERROR-MESSAGE  (2)  TO PRINT-ERROR-MESSAGE
          END-IF.
          …
          IF  TEST-NUM  IS  NOT  NUMERIC
               MOVE  ERROR-MESSAGE  (4)  TO PRINT-ERROR-MESSAGE
          END-IF.
          …
            STOP  RUN.
```

<span id="text00014.html_pg222"></span>

由此可见，使用错误信息列表后，在程序中可直接通过引用表中数据的方式得到相关的错误信息。实际上，使用错误信息列表主要有以下3点好处：

- 明确程序在运行中会产生哪些错误信息。
- 可对相应错误信息的内容进行统一修改。
- 当程序中有多处出现同类错误时，可以保证错误信息的一致性。

<a id="text00014.html_hh2-213"></a>

## 10.9　小结

本章首先介绍了程序调试与测试的基本概念。调试与测试在平时容易被混淆，实际上二者既有联系，也有区别，是两个不同的概念。

接下来针对程序调试进行了相应讲解。学习程序调试，需要理解语法错误和逻辑错误各自的特点；理解增殖式调试方法的思想原理；掌握如何使用DISPLAY语句辅助调试。调试只是单纯地看程序是否能够实现功能。

其次，本章讲解了测试的基本类型和步骤。测试基本类型主要分为黑盒测试和白盒测试两类。对于白盒测试，需要理解测试用例所对应的不同覆盖标准。其中包括语句覆盖、判定覆盖、条件覆盖、判定／条件覆盖、条件组合覆盖以及路径覆盖。测试基本步骤依次为单元测试、集成测试、确认测试、系统测试。学习程序测试，需要了解这4个测试步骤。

<span id="text00014.html_pg223"></span>

本章在最后介绍了数据合法性检测和错误信息列表。这两方面内容和程序的调试与测试是有一定关联的。并且，这两方面内容在COBOL实际开发中是会经常用到的。在大型的项目中，错误信息列表是十分重要的，而且我们在实际开发过程中，一定要注意对输入数据进行合法性检测。

<a id="text00014.html_hh3-214"></a>

### 习题

1．调式与测试有什么区别？

2．黑盒测试与白盒测试有什么区别？

3．我们如何进行全覆盖的测试？

</div>

<span id="text00015.html"></span>

<a id="text00015.html_chapter"></a>

<div class="chapter">

# 第11章　子程序的调用

我们知道在现代软件工程中，产品分为很多模块，不同的模块由多个程序组成，是梯次的结构。其中最顶层的程序为主程序，实现系统模块的主体框架，并调用其他程序完成系统其他功能。被调用的程序即为子程序，本章主要讲解子程序方面的知识。

<a id="text00015.html_hh2-215"></a>

## 11.1　子程序调用的作用

前面说过，现在软件都是梯次结构，为了提高开发进度，保证产品质量，增加程序的独立性，能够更好地将程序连接为一个整体，需要用到子程序的调用。子程序调用有以下几个作用。

<a id="text00015.html_hh3-216"></a>

### 11.1.1　提高代码可重用性

有的时候我们会发现有一些代码在多个程序中反复被利用，对于此部分代码，我们通常会将其写为独立的子程序，通过子程序的调用对其进行使用。

比如，下面这两段程序都要用到一个关于利率计算的功能段。假设利率为1.5，通过RATE变量表示，并假设第一段程序代码如下：

```cobol
    IDENTIFICATION   DIVISION.
    PROGRAM-ID      TEST-PROG-ONE.
    AUTHER          XXX.
    *
    ENVIRONMENT   DIVISION.
    *
    DATA  DIVISION.
    WORKING STORAGE SECTION.
     01  RATE                     PIC  S9V9.
     01  ORIGIN-DATA1             PIC  S9(5).
     01  NEW-DATA1                PIC  S9(5).
      …
    *
    PROCEDURE   DIVISION.
          …
          PERFORM  100-COMPUTE-RATE.
          …
          STOP RUN.
     …
    100-COMPUTE-RATE.
          MOVE 1.5 TO RATE.
    COMPUTE NEW-DATA1  = ORIGIN-DATA1 * RATE .
```

<span id="text00015.html_pg225"></span>

另一段程序代码如下：

```cobol
    IDENTIFICATION   DIVISION.
    PROGRAM-ID      TEST-PROG-TWO.
    AUTHER          XXX.
    *
    ENVIRONMENT   DIVISION.
    *
    DATA  DIVISION.
    WORKING STORAGE SECTION.
     01  RATE                    PIC  S9V9.
     01  ORIGIN-DATA2            PIC  S9(5).
     01  NEW-DATA2               PIC  S9(5).
      …
    *
    PROCEDURE   DIVISION.
          …
          PERFORM  100-COMPUTE-RATE.
          …
          STOP RUN.
    …
    100-COMPUTE-RATE.
          MOVE 1.5 TO RATE.
          COMPUTE NEW-DATA2  = ORIGIN-DATA2 * RATE.
```

通过比较以上两段程序可以发现，两段程序中利率的计算基本上是一致的，虽然有独立的处理过程，但是从整体来看，属于重复编写。考虑使用子程序，就可以将利率计算写为一个小程序。这样可以提高代码的利用率。

```cobol
    IDENTIFICATION   DIVISION.
    PROGRAM-ID      SUBPROG.
    AUTHER          XXX.
    *
    ENVIRONMENT   DIVISION.
    *
    DATA  DIVISION.
    WORKING STORAGE SECTION.
     01  RATE                   PIC  S9V9.
     LINKAGE SECTION.
     77  ORIGIN-DATA            PIC   S9(5).
     77  NEW-DATA               PIC   S9(5).
    *
    PROCEDURE   DIVISION  USING  ORIGIN-DATA  NEW-DATA.
          MOVE 1.5 TO RATE.
          COMPUTE NEW-DATA  = ORIGIN-DATA * RATE .
            GOBACK.
```

<span id="text00015.html_pg226"></span>

此时，之前的两段代码通过子程序调用同样能够实现利率计算的功能。根据以上子程序，可将之前的第一段程序改写如下：

```cobol
    IDENTIFICATION   DIVISION.
    PROGRAM-ID      TEST-PROG-ONE.
    AUTHER          XXX.
    *
    ENVIRONMENT   DIVISION.
    *
    DATA  DIVISION.
    WORKING STORAGE SECTION.
     77  ORIGIN-DATA1          PIC  S9(5).
     77  NEW-DATA1             PIC  S9(5).
    …
    *
    PROCEDURE   DIVISION.
          …
          CALL  'SUBPROG'   USING  ORIGIN-DATA1
          NEW-DATA1.
          …
          STOP RUN.
```

第二段程序相应的改写如下：

```cobol
    IDENTIFICATION   DIVISION.
    PROGRAM-ID      TEST-PROG-TWO.
    AUTHER          XXX.
    *
    ENVIRONMENT   DIVISION.
    *
    DATA  DIVISION.
    WORKING STORAGE SECTION.
     77  ORIGIN-DATA2          PIC  S9(5).
     77  NEW-DATA2             PIC  S9(5).
     …
    *
    PROCEDURE   DIVISION.
          …
          CALL  'SUBPROG'   USING  ORIGIN-DATA2
                                    NEW-DATA2.
          …
          STOP RUN.
```

通过子程序的调用，可以将重复代码进行一次编写，多次利用，从而提高代码的利用率。当然，调用同一段代码的程序越多，这种效率就越明显。

**问题：** *我们为什么要编写子程序？*

<a id="text00015.html_hh3-217"></a>

### 11.1.2　提高部分功能段执行效率

COBOL可调用的子程序并不一定要求用COBOL语言编写。为了提高程序的执行效率，子程序同样能够用其他的语言编写。比如在某些功能中，使用其他的语言往往执行效率会更高。通常<span id="text00015.html_pg227"></span> 我们可以用COBOL写主程序，其他的部分功能使用其他的编程语言来写。

例如，下面这段COBOL程序便调用了汇编程序。其中所调用的程序名为ASMPGM，传递的参数依次为DATA1、DATA2、DATA3。该COBOL程序代码如下：

```cobol
    IDENTIFICATION   DIVISION.
    PROGRAM-ID      CALL-ASM-PROG.
    AUTHER          XXX.
    *
    ENVIRONMENT   DIVISION.
    *
    DATA  DIVISION.
    WORKING STORAGE SECTION.
     77  DATA1          PIC  X.
     77  DATA2          PIC  X.
     77  DATA3          PIC  X.
       …
    *
    PROCEDURE   DIVISION.
           …
           CALL  'ASMPGM'   USING  DATA1
                                   DATA2
                                   DATA3.
           …
           STOP RUN.
```

汇编程序通常可以如下编写：

```cobol
    ASMPGM  CSECT
           STM  R14,R12,12(R13)
           BALR  R12,R0
           USING  *,R12
           LM  R2,R4,0(R1)
           …
           BCR  B'1111',14
           DC  A(PARM1)
           DC  A(PARM2)
           DC  X'80',AL3(LASTPARM)
           END  ASMPGM
```

在该汇编程序中，R2、R3、R4这3个寄存器将分别与COBOL中的3个参数相对应。其中R2与DATA1相对应，R3与DATA2相对应，R4与DATA3相对应。这样做就是为了提高程序的整体执行效率。

<a id="text00015.html_hh3-218"></a>

### 11.1.3　防止数据意外丢失或被更改

COBOL程序数据变量一般为全局变量。当程序较大，数据较多时，为了防止某些数据运行中意外丢失或者更改，这个时候最好使用子程序。使用子程序，只需要将数据传递下去，子程序就能进行处理。例如，下面这段程序中便用到了较多的数据，代码如下：

```cobol
    IDENTIFICATION   DIVISION.
```

<span id="text00015.html_pg228"></span>  

```cobol


    PROGRAM-ID      TEST-PROG.
    AUTHER          XXX.
    *
    ENVIRONMENT   DIVISION.
    *
    DATA  DIVISION.
    WORKING STORAGE SECTION.
    01  TEST-DATA.
        05   TEST-DATA-1   PIC X.
        05   TEST-DATA-2   PIC X.
        05   TEST-DATA-3   PIC X.
        …
        05   TEST-DATA-N   PIC X.
    *
    PROCEDURE   DIVISION.
          process TEST-DATA-1.
          process TEST-DATA-2.
          process TEST-DATA-3.
          …
          process TEST-DATA-N.
            STOP RUN.
```

在同一程序中同时处理过多的数据，当需要对它们修改时，容易出现失误，这不利于维护。如果将部分数据处理独立为子程序，就只需要进行子程序的修改，这样更为方便。同时也增强了数据之间的独立性。使用子程序调用方式后的主程序代码如下：

```cobol
    IDENTIFICATION   DIVISION.
    PROGRAM-ID      TEST-PROG.
    AUTHER          XXX.
    *
    ENVIRONMENT   DIVISION.
    *
    DATA  DIVISION.
    WORKING STORAGE SECTION.
    01  TEST-DATA.
        05   TEST-DATA-1   PIC X.
        05   TEST-DATA-2   PIC X.
        05   TEST-DATA-3   PIC X.
        …
        05   TEST-DATA-N   PIC X.
    *
    PROCEDURE   DIVISION.
          CALL  'SUBPGM1'   USING   TEST-DATA-1
                                    TEST-DATA-2
                                    TEST-DATA-3.
          CALL  'SUBPGM2'   USING   TEST-DATA-4
                                    TEST-DATA-5.
          …
          process TEST-DATA-N.
            STOP RUN.
```

<span id="text00015.html_pg229"></span>

**问题：** *为什么我们在处理大数据的时候要使用子程序调用？*

<a id="text00015.html_hh2-219"></a>

## 11.2　子程序调用的特点

本节讨论子程序调用的基本特点以及注意事项，包括子程序的命名规则、调用顺序以及终止方式。

<a id="text00015.html_hh3-220"></a>

### 11.2.1　子程序的命名规则

子程序的命名通常和普通程序的命名方式相同。但是需要注意的是，对于子程序，由于有些是系统的关键字，不可将其前缀命名为以下几个名字：

```text
    AFB    AFH   CBC   CEE   EDC
    IBM    IFY   IGY   IGZ   ILB
```

例如，以下这种子程序调用便是错误的。其中子程序代码如下：

```cobol
    IDENTIFICATION   DIVISION.
    PROGRAM-ID      EDC-SUB-PROG.
    AUTHER          XXX.
    *
    ENVIRONMENT   DIVISION.
    *
    DATA  DIVISION.
    WORKING STORAGE SECTION.
          …
    LINKAGE SECTION.
          define some parameters
          …
    *
    PROCEDURE   DIVISION  USING  some parameters.
          …
          GOBACK.
```

主程序代码如下：

```cobol
    IDENTIFICATION   DIVISION.
    PROGRAM-ID      TEST-MAIN-PROG.
    AUTHER          XXX.
    *
    ENVIRONMENT   DIVISION.
    *
    DATA  DIVISION.
    WORKING STORAGE SECTION.
     77   PARM-DATA   PIC X.
          …
    *
    PROCEDURE   DIVISION.
          …
          CALL 'EDC-SUB-PROG'  USING  PARM-DATA.
          …
          STOP RUN.
```

<span id="text00015.html_pg230"></span>

以上被调用的子程序名字为“EDC-SUB-PROG”。由于其前缀为“EDC”，属于IBM的系统关键字，因此该子程序不能被调用。

<a id="text00015.html_hh3-221"></a>

### 11.2.2　子程序的调用顺序

子程序也是普通的程序，在被其他的程序调用时，该程序被调用他的程序称为子程序。当然任何程序都可以作为子程序。

当多个程序都对其进行调用时，便存在一个调用顺序的问题。关于子程序的调用顺序，通常提倡线性调用。一般不提倡交叉调用。

例如，对于初学者提倡以下这种调用顺序：

- 程序A调用程序B
- 程序B调用程序C
- 程序C调用程序D

而对于初学者以下这种调用顺序则是不被提倡的：

- 程序A调用程序B
- 程序B调用程序C
- 程序C调用程序A

上面的调用方式为递归调用，虽然也存在这种调用，但是一般为了避免出现问题，最好不要实现递归调用。

<a id="text00015.html_hh3-222"></a>

### 11.2.3　子程序的终止方式

当某一子程序被调用运行时，该程序通常有以下3种发展方向：

- 调用另一个子程序。（GOBACK）
- 终止本子程序，并返回上一层主调用程序。（EXIT PROGRAM）
- 终止本子程序，同时退出整个系统。（STOP RUN）

#### 1．GOBACK语句

GOBACK语句作为程序的结束标志，可以在子程序中使用，也可以在主程序中使用，各自的区别如下：

- 对于子程序，使用GOBACK语句的作用是表示该子程序终止后，将把控制权返回给主程序或是上一层子程序。
- 对于主程序，GOBACK语句的作用通常是返回到操作系统。此时，包含该程序的作业将结束运行。实际上，在主程序中使用GOBACK语句和使用STOP RUN语句是等效的。

#### 2．EXIT PROGRAM语句

当在子程序中使用EXIT PROGRAM语句时，表示直接返回到主程序或上一层子程序中。在<span id="text00015.html_pg231"></span> 主程序中使用EXIT PROGRAM语句时，不会产生任何动作。因此，通常不在主程序中使用EXIT PROGRAM语句。

#### 3．STOP RUN语句

在子程序中使用STOP RUN语句时，通常将直接返回到操作系统中。并且，此时相应的作业也将结束运行。当在主程序中使用STOP RUN语句时，通常也是直接返回到操作系统。并且，STOP RUN语句将终止整个运行单元。同时，该语句还将把所有动态调用的子程序以及相应的编译连接程序从运行单元中移除掉。但需要注意的是，该语句并不删除主程序。

<a id="text00015.html_hh2-223"></a>

## 11.3　主调用程序

由上述内容我们可以知道，子程序可调用其他子程序，也可以被其他程序调用。所以我们从调用的角度来分可将子程序分为主调用程序和被调用程序。本节内容主要讲主调用程序。

<a id="text00015.html_hh3-224"></a>

### 11.3.1　主调用程序中参数的定义

- 对于子程序的调用，我们可以将其当作一般其他高级语言的函数调用来看，一般调用的时候都会由接口来传递参数。同样，接口需要定义参数的各种属性。通常，这些参数可以在主调用程序的数据部的以下几个节中进行定义。文件节：在FD语句下面进行定义，数据内容通过读取相关文件得到。工作存储节：在该节内可直接进行定义，数据内容通过在程序的处理过程中得到。连接节：在该节内的定义方式同在工作存储节类似，但数据内容通过其他程序所传递的参数得到。并且，这些数据将作为该主调用程序的参数再次传递给其所调用的程序。

下面首先来看一个主调用程序的示例，重点看里面的参数定义，代码如下：

```cobol
        IDENTIFICATION   DIVISION.
        PROGRAM-ID      CALLING-PROG.
        AUTHER          XXX.
        *
        ENVIRONMENT   DIVISION.
        *
        DATA  DIVISION.
        WORKING STORAGE SECTION.
        01   PARM-GROUP.
             05   PARM1   PIC  X.
             05   PARM2   PIC  X(7).
             05   PARM3    PIC  99.
        77   PARM-NUMBER    PIC 9(5).
             …
        *
        PROCEDURE   DIVISION.
             …
               STOP RUN.
```

- 调用子程序的接口参数都是在工作单元节中进行定义的，关于调用其他程序的参数，需要注意，用于传递的主参数通常必须定义在01层或77层。例如，以上程序中的参数<span id="text00015.html_pg232"></span> PARM-GROUP就定义在01层，而参数PARM-NUMBER则定义在77层。
- 在主程序中定义的参数与该参数所定义的位置和顺序是有关系的。例如，以上程序中参数PARM-GROUP是在参数PARM-NUMBER前面进行定义的。这种顺序通常不可更改。
- 参数是在主调用程序中被分配存储空间的，而并不在被调用程序中进行分配。例如，以上程序中共分配10个字节大小的存储空间给第一个参数。而第二个参数则被分配5个字节大小的存储空间。同样在被调用的子程序中，link section中也需要定义同样的参数结构，用来传递。
- 在程序调用的参数传递过程中，默认情况下传递的是参数的地址，而并不是参数的内容。因此，可以通过被调用程序改变该参数的实际内容。
- COBOL程序将自动把最后一个参数的高位置为1，作为参数传递的结束标志。以此，COBOL程序便可支持变长参数队列的传递。

<a id="text00015.html_hh3-225"></a>

### 11.3.2　主调用程序中的调用过程

在主调用程序中进行子程序调用，可通过CALL关键字实现，主要方式为：CALL子程序名USING接口参数变量。代码如下：

```cobol
    IDENTIFICATION   DIVISION.
    PROGRAM-ID      MAIN-CALLING-PGM.
    AUTHER          XXX.
    *
    ENVIRONMENT   DIVISION.
    *
    DATA  DIVISION.
    WORKING STORAGE SECTION.
    01   PM-LIST.
         05   PM-SIGN   PIC  X.
         05   PM-DATA   PIC  X(5).
     77   PM-NUM    PIC 99.
         …
    *
    PROCEDURE   DIVISION.
         …
         CALL  'SUB-CALLED-PGM'  USING  PM-LIST
                                             PM-NUM.
         …
           STOP RUN.
```

其中主调用程序名为MAIN-CALLING-PGM，被调用程序名为SUB-CALLED-PGM。在调用中所传递的参数依次为PM-LIST和PM-NUM。

实际上，关于在主调用程序中使用CALL语句进行程序调用，主要有以下几点需要注意：

- CALL短语是CALL语句的主体部分，用以指明被调用的程序。
- USING短语通常也是CALL语句的必备短语，用以指明传递给被调用程序的参数。
- 被调用程序名通常在CALL短语后使用单引号括起来。若被调用的程序是COBOL程序，则程序名在该程序中通过PROGRAM-ID指明。若被调用的程序是ASM汇编程序，则程序名通过CSECT指明。

<span id="text00015.html_pg233"></span>

此外，在CALL语句中也可加上ON OVERFLOW短语。该短语通常只用于动态调用。当程序在运行时，如果被调用程序不能被动态地载入，则ON OVERFLOW短语后的语句将被执行。包含有ON OVERFLOW短语的CALL语句示例如下：

```cobol
    CALL  'subprogram name'   USING  parm 1
                                        parm 2
                                        …
                                        parm n
                       ON OVERFLOW  imperative statement.
```

<a id="text00015.html_hh2-226"></a>

## 11.4　被调用程序

讲完主调程序，现在我们讲解被调用程序，同样我们也从3个方面来介绍被调用程序。

<a id="text00015.html_hh3-227"></a>

### 11.4.1　被调用程序中参数的定义

被调用程序的参数我们都是在连接节中定义，子程序作为被调用程序，连接节中的参数数据必须存在。连接节在程序代码中对应为LINKAGE SECTION。

被调用程序中的连接节主要用于描述传递给该程序的各项参数。需要注意的是，在连接节中所定义的参数数据是不被分配存储空间的。通常，在子程序调用中所传递的参数都是在主调用程序中被分配存储空间的。

例如，下面为一段被调用程序的代码，重点看里面连接节内的参数数据定义。代码如下：

```cobol
    IDENTIFICATION    DIVISION.
    PROGRAM-ID        CALLED-PROG.
    AUTHER            XXX.
    *
    ENVIRONMENT   DIVISION.
    *
    DATA  DIVISION.
    WORKING STORAGE SECTION.
    …
    LINKAGE SECTION.
    77   PARM-NUM   PIC 9(5).
    01   PARM-LIST.
         05   PM1     PIC  X(8).
         05   PM2     PIC  XX.
    *
    PROCEDURE   DIVISION  USING  PARM-LIST  PARM-NUM.
         …
           GOBACK.
```

被调用程序和主调用程序都是成对出现的，二者构成一个整体，不可分割。在讨论被调用程序时，必须结合相应的主调用程序进行讲解。下面就是一个两种程序之间调用的示例：

```cobol
    IDENTIFICATION   DIVISION.
    PROGRAM-ID      CALLING-PROG.
    AUTHER          XXX.
    *
    ENVIRONMENT   DIVISION.
    *
    DATA  DIVISION.
    WORKING STORAGE SECTION.
    01   PARM-GROUP.
         05   PARM1    PIC  X.
         05   PARM2    PIC  X(7).
         05   PARM3    PIC  99.
    77   PARM-NUM     PIC 9(5).
         …
    *
    PROCEDURE   DIVISION.
         …
         CALL   'CALLED-PROG'   USING   PARM-GROUP
                                        PARM-NUM.
         …
           STOP RUN.
```

<span id="text00015.html_pg234"></span>

结合以上主调用程序，关于被调用程序的参数定义主要有以下几点需要注意：

#### 1．被调用程序和主调用程序中对应的参数命名可以不相同

例如，以上程序调用中共有两个参数被传递。其中被调用程序中的参数PARM-NUM对应主调用程序中的参数PARM-NUM。此时二者命名是相同的。

被调用程序中的另一个参数PARM-LIST对应主调用程序中的参数PARM-GROUP。此时二者的命名则是不同的。

#### 2．被调用程序和主调用程序中对应的参数可定义为不同的数据类型

例如，以上被调用程序中，参数PARM-LIST的最后两个字节被定义为字符类型数据。该字符类型数据通过变量PM2引用，定义方式如下：

```cobol
      05   PM2     PIC  XX.
```

该部分所对应的为主调用程序中参数PARM-GROUP的最后两个字节内容。在主调用程序中的这部分内容通过变量PARM3引用，并且被定义为一个整型数据。定义方式如下：

```cobol
         05   PARM3    PIC  99.
```

因此，以上二者中一个被定义为字符类型数据，另一个被定义为整型数据。虽然数据类型不同，但所占存储空间大小是一致的，都为2个字节。因此，这种情况是允许的。

#### 3．被调用程序和主调用程序中对应的参数可定义为不同的结构

例如，以上被调用程序中，参数PARM-LIST是由两个字符型数据所组成的。该参数的组织形式定义如下：

```cobol
    01   PARM-LIST.
         05   PM1     PIC  X(8).
         05   PM2     PIC  XX.
```

而在主调用程序中，与之对应的是参数PARM-GROUP。该参数是由两个字符型数据和一个整<span id="text00015.html_pg235"></span> 型数据所组成的，其组织形式定义如下：

```cobol
    01   PARM-GROUP.
         05   PARM1    PIC  X.
         05   PARM2    PIC  X(7).
         05   PARM3    PIC  99.
```

由以上定义形式看出，这两个对应的参数在各自的程序中组织形式并不相同。但是，这两个参数的总长度都是一样的，都为10个字节。因此，这种情况是允许的。此时，被调用程序中的PM1参数变量对应于主调用程序中的PARM1和PARM2。而被调用程序中的PM2参数变量，则对应于主调用程序中的PARM3。

此外，不仅可使PM1参数变量同时对应两个变量，甚至还可将PM1定义为表的形式。例如，以下这种定义方式也是允许的：

```cobol
    01   PARM-LIST.
         05   PM1     PIC  X
                          OCCURS 8 TIMES.
         05   PM2     PIC  XX.
```

最后我们要注意的是数据的长度要保持一致，其他的可以按照不同的处理形式来。最后定义参数的顺序可以不用一致：

```cobol
    77   PARM-NUM   PIC 9(5).
    01   PARM-LIST.
         05   PM1     PIC  X(8)
         05   PM2     PIC  XX.
```

另一种定义方式如下：

```cobol
    01   PARM-LIST.
         05   PM1     PIC  X(8).
         05   PM2     PIC  XX.
    77   PARM-NUM       PIC 9(5).
```

<a id="text00015.html_hh3-228"></a>

### 11.4.2　被调用程序中参数的引用

其实我们参照之前的例子可以发现，被调用程序是在过程部PROCEDURE DIVISION USING中实现的。本节我们重点关注参数的引用。

```cobol
    IDENTIFICATION   DIVISION.
    PROGRAM-ID      CALLED-PROG.
    AUTHER          XXX.
    *
    ENVIRONMENT   DIVISION.
    *
    DATA  DIVISION.
    WORKING STORAGE SECTION.
    …
    LINKAGE SECTION.
    77   PARM-NUM   PIC 9(5).
    01   PARM-LIST.
         05   PM1     PIC  X(8).
         05   PM2     PIC  XX.
    *
    PROCEDURE   DIVISION  USING  PARM-LIST  PARM-NUM.
           ……
            GOBACK.
```

<span id="text00015.html_pg236"></span>

关于以上被调用程序中的参数引用，主要有以下两点需要注意。

#### 1．参数引用的顺序必须和主调用程序中相应参数的定义一致

在被调用程序中，参数与主调用程序对应的参数空间大小定义一致，其他命名等可以不相同。因此，为将两程序间的参数相对应起来，必须通过被调用程序中参数的引用顺序来实现。对于以上被调用程序，由于其主程序中的参数是按如下顺序定义的：

```cobol
    01   PARM-GROUP.
         05   PARM1    PIC  X.
         05   PARM2    PIC  X(7).
         05   PARM3    PIC  99.
    77   PARM-NUM     PIC 9(5).
```

其中参数PARM-GROUP在前，参数PARM-NUM在后。而在被调用程序中，参数PARM-LIST是和PARM-GROUP对应的，参数PARM-NUM和PARM-NUM对应。因此，在引用时，应该根据顺序，将PARM-LIST放在前面，PARM-NUM放在后面。如此，便实现了被调用程序和主调用程序间参数的一一对应。

#### 2．引用的参数名为被调用程序中的参数名，但内容则为主调用程序中的参数

对于以上被调用程序，所引用的参数名PARM-LIST和PARM-NUM都是在连接节内定义的。然而，前面曾提到，参数在被调用程序中是不被分配存储空间的。因此，以上引用的参数名虽然在被调用程序中定义，但实际内容则为主调用程序中的参数内容。

被调用程序可以被多个主调用程序调用，我们看看新的主调用程序的代码：

```cobol
    IDENTIFICATION   DIVISION.
    PROGRAM-ID      NEW-CALLING-PROG.
    AUTHER          XXX.
    *
    ENVIRONMENT   DIVISION.
    *
    DATA  DIVISION.
    WORKING STORAGE SECTION.
    01   NEW-GROUP.
         05   NEW1    PIC  9(9).
         05   NEW3    PIC  X.
    77   NEW-NUM     PIC  X(5).
         …
    *
    PROCEDURE   DIVISION.
         …
         CALL   'CALLED-PROG'   USING   NEW-LIST
                                         PARM-NUM.
         …
           STOP RUN.
```

<span id="text00015.html_pg237"></span>

这里被调用程序中所引用的参数和主调用程序中的不一样，但只要能够按照结构一一对应，就可以实现被调用程序多次被调用。

<a id="text00015.html_hh3-229"></a>

### 11.4.3　被调用程序中的入口地址

使用COBOL语言编写的程序调用通常只需提供被调用程序的程序名以及所传递的参数。然而，真正在系统内部实现的程序调用，则按以下步骤执行：

1．保护现场。

2．访问被调用程序的入口地址。

3．进入并执行被调用程序。

4．退出被调用程序。

5．恢复现场。

由此可见，被调用程序的入口地址在程序调用中是十分重要的。该入口地址决定了在何处能够访问到被调用程序。在COBOL语言中，入口地址是通过程序名反映的。例如，下面为一段被调用程序代码：

```cobol
    IDENTIFICATION   DIVISION.
    PROGRAM-ID      CALLED-PGM.
    AUTHER          XXX.
    *
    ENVIRONMENT   DIVISION.
    *
    DATA  DIVISION.
    WORKING STORAGE SECTION.
          …
     LINKAGE SECTION.
     77  CALLED-PARM    PIC  X.
    *
    PROCEDURE   DIVISION  USING  CALLED-PARM.
          …
          GOBACK.
```

以上程序的入口地址直接通过编译后的程序名反映出来。该程序名为CALLED-PGM。因此，在主调用程序中使用CALL语句对其调用的方式如下：

```cobol
    CALL  'CALLED-PGM'  USING  CALLING-PARM.
```

除此之外，还可在被调用程序中通过ENTRY语句指定选择性入口地址。主调用程序同样可以通过该选择性入口地址实现程序的调用。当在被调用程序中通过ENTRY语句指定选择性入口地址时，程序代码应如下：

```cobol
    IDENTIFICATION    DIVISION.
    PROGRAM-ID        CALLED-PGM.
    AUTHER            XXX.
    *
    ENVIRONMENT   DIVISION.
    *
    DATA  DIVISION.
    WORKING STORAGE SECTION.
          …
     LINKAGE SECTION.
     77  CALLED-PARM    PIC  X.
    *
    PROCEDURE   DIVISION  USING  CALLED-PARM.
          …
            GOBACK.
          ENTRY  'ALTENTRY'   USING  CALLED-PARM.
          …
            GOBACK.
```

<span id="text00015.html_pg238"></span>

此时，在主调用程序中，便可通过使用ENTRY语句定义的选择性入口地址实现程序调用。调用方式如下：

```cobol
       CALL  'ALTENTRY'   USING  CALLING-PARM.
```

<a id="text00015.html_hh2-230"></a>

## 11.5　静态调用

关于子程序调用，我们一般分为两种不用的调用方式：一种为静态调用；一种为动态调用。我们先来讲解静态调用。

<a id="text00015.html_hh3-231"></a>

### 11.5.1　静态调用的基本概念

静态调用需要两个条件：一是使用CALL Literal；二是程序编译时使用NODYNAM和NODLL选项，子程序与主程序一起连接，存放于同一个LOAD中，实际上就是子程序在被调用之前，已经编译好存于内存中了。基于这一点，在静态调用中，主要有以下几个方面需要注意：

- 当某一程序被多次静态调用时，该程序每次的状态可能并不相同。这种状态主要表现在该程序的程序状态字及其内部数据上。因此，若要使该程序每次被调用时，内部数据都相同，则需要在每次调用前都对其进行初始化。
- 静态调用所占的存储空间通常相对比较大。关于这一点，主要是因为在调用程序后，不能将其从内存中移除掉以释放存储空间。而对于在后面要讲解的动态调用中，调用结束后是可以通过CANCEL语句，将其从内存中移除掉的。
- 静态调用的效率相对比较高。这是因为在静态调用时，子程序已存在于内存中了，不用反复读写内存，因此提高了效率。

<a id="text00015.html_hh3-232"></a>

### 11.5.2　静态调用程序示例

下面通过具体的程序示例，来更好地说明静态调用的特点及用法。首先，假设在静态调用中，某一主程序代码如下：

```cobol
    IDENTIFICATION   DIVISION.
    PROGRAM-ID      STATIC-MAIN.
    AUTHER          XXX.
```

<span id="text00015.html_pg239"></span>  

```cobol


    *
    ENVIRONMENT   DIVISION.
    *
    DATA  DIVISION.
    WORKING STORAGE SECTION.
    77   TEST-NUM     PIC  99.
    *
    PROCEDURE   DIVISION.
          PERFORM  INIT-TEST-NUM.
          CALL   'STATIC-SUB'   USING    TEST-NUM.
          DISPLAY 'TEST-NUM AFTER THE FIRST CALL: '  TEST-NUM.
          PERFORM  INIT-TEST-NUM.
          CALL   'STATIC-ENTRY'   USING  TEST-NUM.
          DISPLAY 'TEST-NUM AFTER THE SECOND CALL: '  TEST-NUM.
            STOP RUN.
    INIT-TEST-NUM.
          MOVE  10  TO  TEST-NUM.
```

与之所对应的被调用程序STATIC-SUB的代码如下：

```cobol
    IDENTIFICATION   DIVISION.
    PROGRAM-ID      STATIC-SUB.
    AUTHER          XXX.
    *
    ENVIRONMENT   DIVISION.
    *
    DATA  DIVISION.
    WORKING STORAGE SECTION.
    01   PLUS-NUM     PIC  99   VALUE  15.
     LINKAGE SECTION.
     77   MAIN-NUM     PIC  99.
    *
    PROCEDURE   DIVISION   USING  MAIN-NUM.
          ADD   MAIN-NUM  TO  PLUS-NUM.
          MOVE  PLUS-NUM  TO  MAIN-NUM.
            GOBACK.
          ENTRY  'STATIC-ENTRY'   USING  MAIN-NUM.
          ADD   MAIN-NUM  TO  PLUS-NUM.
          MOVE  PLUS-NUM  TO  MAIN-NUM.
            GOBACK.
```

以上程序运行后，将有如下输出结果：

```text
    TEST-NUM AFTER THE FIRST CALL: 25
    TEST-NUM AFTER THE SECOND CALL: 35
```

这是因为，在第一次调用前，子程序中的变量PLUS-NUM通过VALUE语句初始化为15。将该变量中的15和主程序中所传递的参数TEST-NUM中的10相加后，结果将为25。并且，此时子程序中的变量PLUS-NUM在相加运算结束后已由15变成了25。

当进行第二次调用时，子程序为第一次调用结束后的状态。此时，子程序中的变量PLUS-NUM<span id="text00015.html_pg240"></span> 为25，而并非如第一次调用前的15。虽然第二次实际上仍然是对子程序STATIC-SUB的调用，但此时该程序中的数据已不同了。第二次调用是将PLUS-NUM中的25和TEST-NUM中的10相加，因此最终结果为35。

如果希望调用子程序的时候状态都一致，就需要在子程序中对接口进行相应的初始化。进行初始化的子程序如下：

```cobol
    IDENTIFICATION   DIVISION.
    PROGRAM-ID      STATIC-SUB.
    AUTHER          XXX.
    *
    ENVIRONMENT   DIVISION.
    *
    DATA  DIVISION.
    WORKING STORAGE SECTION.
    01   PLUS-NUM     PIC  99   VALUE  15.
     LINKAGE SECTION.
     77   MAIN-NUM     PIC  99.
    *
    PROCEDURE   DIVISION   USING  MAIN-NUM.
          PERFORM  INIT-PLUS-NUM.
          ADD   MAIN-NUM  TO  PLUS-NUM.
          MOVE  PLUS-NUM  TO  MAIN-NUM.
            GOBACK.
          ENTRY  'STATIC-ENTRY'   USING  MAIN-NUM.
          PERFORM  INIT-PLUS-NUM.
          ADD   MAIN-NUM  TO  PLUS-NUM.
          MOVE  PLUS-NUM  TO  MAIN-NUM.
            GOBACK.
    INIT-PLUS-NUM.
          MOVE  15  TO  PLUS-NUM.
```

仍然采用前面的主程序对以上子程序进行调用，则运行后的结果将如下：

```text
    TEST-NUM AFTER THE FIRST CALL: 25
    TEST-NUM AFTER THE SECOND CALL: 25
```

这里的重点是，被静态调用的程序每次被调用前都为其上一次被调用后的状态。这一点是关于静态调用最需注意的地方，一定要牢记。

<a id="text00015.html_hh2-233"></a>

## 11.6　动态调用

本节将对动态调用进行讲解。

<a id="text00015.html_hh3-234"></a>

### 11.6.1　动态调用的基本概念

动态调用有两种情况：其中一种情况是使用CALL literal，并且程序被编译时使用DYNAM和NODLL选项；另一种情况是使用CALL identifier，并且程序被编译时使用NODLL选项。并且，当使用CALL identifier时，即使使用了NODYNAM选项，仍然是动态调用。

<span id="text00015.html_pg241"></span>

动态调用最基本的特征是主程序与子程序并不在同一加载模块中。用于动态调用的子程序是在被调用时，才被读入内存的。关于程序的动态调用，主要有以下几点需要注意。

- 当多次进行动态调用时同静态调用是类似的。但是，在动态调用中，可以通过CANCEL语句从内存中移除掉被调用程序。此时被调用程序仍然是存在的，只是其被分配的内存存储空间被释放掉了。因此，当下一次再调用该程序时，该程序将为最初的状态。
- 动态调用所占的存储空间相对较小。这一点实际上是使用动态调用最主要的原因。比如，假设某一主程序根据执行情况，将调用10～100个子程序。按照静态调用方式，将会把100个子程序全部存放到内存中。如果该程序实际上仅调用了10个子程序，则这种方式显然是对内存空间的一种浪费。因此，这时通常应该使用动态调用方式，调用什么程序，就加载什么程序，动态地进行调用。
- 动态调用执行效率相对较低。这是因为每次进行调用时，都要读写内存，所以增加了调用执行的时间。

<a id="text00015.html_hh3-235"></a>

### 11.6.2　动态调用程序示例

下面通过具体的程序示例，来更好地说明动态调用的特点及用法。首先，假设在动态调用中，某一主程序代码如下：

```cobol
    IDENTIFICATION   DIVISION.
    PROGRAM-ID      DYNAMIC-MAIN.
    AUTHER          XXX.
    *
    ENVIRONMENT   DIVISION.
    *
    DATA  DIVISION.
    WORKING STORAGE SECTION.
    01   IDENTIF       PIC  X(10).
    77   TEST-NUM     PIC  99.
    *
    PROCEDURE   DIVISION.
          PERFORM  INIT-TEST-NUM.
          MOVE   'DYNAMIC-SUB'  TO  IDENTIF.
          CALL   IDENTIF   USING    TEST-NUM.
          DISPLAY 'TEST-NUM AFTER THE FIRST CALL: '  TEST-NUM.
          PERFORM  INIT-TEST-NUM.
          CANCEL  IDENTIF.   /*此处将第一次调用后的子程序从内存中移除*/
          MOVE   'DYNAMIC-ENTRY' TO  IDENTIF.
          CALL    IDENTIF  USING  TEST-NUM.
          DISPLAY 'TEST-NUM AFTER THE SECOND CALL: '  TEST-NUM.
            STOP RUN.
    INIT-TEST-NUM.
          MOVE  10  TO  TEST-NUM.
```

假设子程序DYNAMIC-SUB的代码如下：

```cobol
    IDENTIFICATION   DIVISION.
    PROGRAM-ID      DYNAMIC-SUB.
    AUTHER          XXX.
    *
    ENVIRONMENT   DIVISION.
    *
    DATA  DIVISION.
    WORKING STORAGE SECTION.
    01   PLUS-NUM     PIC  99   VALUE  15.
    LINKAGE SECTION.
    77   MAIN-NUM     PIC  99.
    *
    PROCEDURE   DIVISION   USING  MAIN-NUM.
          ADD   MAIN-NUM  TO  PLUS-NUM.
          MOVE  PLUS-NUM  TO  MAIN-NUM.
            GOBACK.
        ENTRY  'DYNAMIC-ENTRY'   USING  MAIN-NUM.
          ADD   MAIN-NUM  TO  PLUS-NUM.
          MOVE  PLUS-NUM  TO  MAIN-NUM.
            GOBACK.
```

<span id="text00015.html_pg242"></span>

以上程序执行后，将产生如下输出结果：

```text
    TEST-NUM AFTER THE FIRST CALL: 25
    TEST-NUM AFTER THE SECOND CALL: 25
```

可以看到，以上这两段程序实际上和静态调用中的两段示例程序是类似的。不过，虽然没有对子程序手工进行初始化，但每次调用时其仍为最初始的状态。原因是在主程序中，第一次调用该子程序后使用了CANCEL语句将其从内存中移除掉了。这样，在第二次调用时，该子程序将被重新读入内存，其状态和第一次调用时是一样的。

最后，动态调用与其所对应的静态调用总结如下：

- 在COBOL程序中，静态调用通常使用CALL literal语句实现。CALL literal语句实际上就是将所调用的程序名或选择性入口地址名作为直接数进行调用。静态调用的子程序每次被调用时的状态，为其上一次被调用之后的状态。
- 动态调用通常使用CALL identifier语句实现。CALL identifier语句实际上就是将所调用的程序名或选择性入口地址名MOVE到变量中调用。并且，凡是使用CALL identifier语句进行的调用都为动态调用。在动态调用中，可以通过CANCEL identifier语句，将调用后的子程序从内存中移除掉。这样，便可使得下一次调用时该子程序为最初始的状态。

**问题：** *动态与静态调用有什么区别呢？*

<a id="text00015.html_hh2-236"></a>

## 11.7　嵌套子程序

所谓的嵌套子程序，就是在程序中嵌套调用很多子程序。但是如果嵌套的子程序写在代码内部，我们就称之为内部子程序。本节将介绍嵌套子程序的结构以及调用权限等内容。

<span id="text00015.html_pg243"></span>

<a id="text00015.html_hh3-237"></a>

### 11.7.1　嵌套子程序的结构

在COBOL中的嵌套子程序，存在两种包含关系：其中一种为直接包含；另一种为间接包含。直接包含对应于一层嵌套，间接包含对应于多层嵌套。下面，首先看一段嵌套子程序的代码示例：

```cobol
    IDENTIFICATION  DIVISION.
    PROGRAM-ID  PGM-A.
    PROCEDURE DIVISION.
          DISPLAY  'THIS IS PROGRAM A'.
          CALL  'PGM-B'.
          CALL  'PGM-C'.
            STOP RUN.
    IDENTIFICATION  DIVISION.
    PROGRAM-ID  PGM-B.
    PROCEDURE DIVISION.
          DISPLAY  'THIS IS PROGRAM B'.
          EXIT PROGRAM.
    END PROGRAM B.
    IDENTIFICATION  DIVISION.
    PROGRAM-ID  PGM-C.
    PROCEDURE DIVISION.
          DISPLAY  'THIS IS PROGRAM C'.
           CALL  'PGM-C1'.
           CALL  'PGM-C2'.
          EXIT  PROGRAM.
    IDENTIFICATION  DIVISION.
    PROGRAM-ID  PGM-C1.
    PROCEDURE DIVISION.
          DISPLAY  'THIS IS PROGRAM C1'.
          EXIT PROGRAM.
    END PROGRAM C1.
    IDENTIFICATION  DIVISION.
    PROGRAM-ID  PGM-C2.
    PROCEDURE DIVISION.
          DISPLAY  'THIS IS PROGRAM C2'.
          EXIT PROGRAM.
    END PROGRAM C2.
    END PROGRAM C.
    END PROGRAM A.
```

通过以上代码可看到，在嵌套子程序中通常是根据END PROGRAM语句表示程序结束的。实际上，对于以上嵌套子程序，分别有以下直接和间接包含关系：

- PGM-A为其中的主程序。该程序直接包含的程序有PGM-B和PGM-C。间接包含的程序有PGM-C1和PGM-C2。
- PGM-C直接包含的程序为PGM-C1和PGM-C2。该程序没有间接包含的程序。
- PGM-B以及PGM-C1和PGM-C2都既没有直接包含的程序，也没有间接包含的程序。

通过以上各程序间的包含（嵌套）关系，可以得出该嵌套子程序的内部结构。实际上，以上<span id="text00015.html_pg244"></span> 嵌套子程序中连同主程序在内共有5个程序。并且，里面嵌套层数最多为2层。

总之，了解嵌套子程序的结构，关键是要找准其中每一个程序的起始和结束标志。其中程序的起始标志是通过标志部字段IDENTIFICATION DIVISION表示的。而程序的结束标志在此处则是通过END PROGRAM语句表示的。

<a id="text00015.html_hh3-238"></a>

### 11.7.2　嵌套子程序的调用权限

在嵌套子程序中，通常只能调用直接包含的子程序。若要调用其他子程序，必须在该子程序的标志部定义的程序名后面加上COMMON选项，该结构如下：

```cobol
    PROGRAM-ID.  P.
       PROGRAM-ID.  P1  IS  COMMON.
       END PROGRAM  P1.
       PROGRAM-ID.  P2  IS  COMMON.
       END PROGRAM  P2.
       PROGRAM-ID.  P3.
          PROGRAM-ID.  P31 IS COMMON.
          END PROGRAM P31.
          PROGRAM-ID.  P32.
            PROGRAM-ID.  P321.
            END PROGRAM  P321.
          END PROGRAM  P32.
       END PROGRAM  P3.
    END PROGRAM P.
```

以上各调用程序及被调用程序的权限分别如下：

- 程序P可以调用程序P1、P2、P3，但其不能被任何程序所调用。
- 程序P1可以调用程序P2。并且，该程序能被程序P、P2、P3、P31、P32、P321所调用。
- 程序P2可以调用程序P1。并且，该程序能被程序P、P1、P3、P31、P32、P321所调用。
- 程序P3可以调用程序P1、P2、P31、P32。该程序只能被程序P所调用。
- 程序P31可以调用程序P1、P2。并且，该程序能被程序P3、P32、P321所调用。
- 程序P32可以调用程序P1、P2、P31、P321。该程序只能被程序P3所调用。
- 程序P321可以调用程序P1、P2、P31。该程序只能被程序P32所调用。

实际上，使用COMMON标注的程序是可以被同一嵌套层的其他程序所调用的。例如，P3可以调用P2，因为二者都被嵌套在程序P之后的同一层，并且P2被标注为COMMON。而P2则不可以反过来调用P3，因为P3并不被P2包含在内，并且P3也没标注为COMMON。

<a id="text00015.html_hh2-239"></a>

## 11.8　小结

本章在学习完COBOL程序的基础上，介绍了多个程序之间调用的概念和方法。详细介绍了子程序调用的基本作用和特点，主要从三个方面对子程序的调用进行讲解。一从调用关系上分为两类，其中，一类为主调用程序；另一类为被调用程序。关于主调用程序和被调用程序，需要掌握各自程序中参数的定义、传递及引用；掌握如何使用CALL语句在主调用程序中进行程序调用；<span id="text00015.html_pg245"></span> 掌握如何使用ENTRY语句在被调用程序中编写选择性入口地址。

第二个方面根据调用方式，可分为静态调用和动态调用两种。关于静态调用和动态调用，需要理解各自的联系及区别；掌握使用CALL literal语句和CALL identifier语句的区别；掌握如何在动态调用中使用CANCEL语句，将调用后的程序从内存中移除。

第三个方面介绍了嵌套子程序的相关概念。关于嵌套子程序，需要掌握如何划分其内部结构，并明确其中各程序的调用权限。对于这部分大家了解一下就行。

最后，在现行的开发过程中，需要注意的就是动态与静态的调用方式。这些是最常用的。

<a id="text00015.html_hh3-240"></a>

### 习题

大家写一个程序与子程序，分别进行静态与动态调用。

</div>

<span id="text00016.html"></span>

<a id="text00016.html_chapter"></a>

<div class="chapter">

# 第12章　面向对象开发

COBOL语言与C语言一样是面向过程的语言。但是在fujitsu的COBOL97出来之后，为了适应新的发展，也开始有了面向对象的内容。本章就来了解下面向对象的相关概念和定义。

<a id="text00016.html_hh2-241"></a>

## 12.1　面向对象的基本概念

我们都知道很多传统的语言都是面向过程的，而面向过程的编程方式也叫做结构化编程，这个叫法是基于程序的执行步骤、具体结构而来的。而面向对象，像是从世界的角度来思考问题。与Java一样，关于面向对象我们需要涉及几个基本概念。

<a id="text00016.html_hh3-242"></a>

### 12.1.1　对象

从世界的角度出发，世界上很多独立的事物都可以被视作对象，例如，以下就为3个现实对象：

- 一个人
- 一辆车
- 一只狗

需要注意的是，现实世界中的对象都有两个性质：对象的状态和对象的属性。例如，对于以上3个对象，其各自的属性可以如下：

- 这个人的姓名、年龄、当前心情的好坏等。
- 这辆车的型号、价格、新旧程度等。
- 这只狗的品种、颜色、是否饿了等。

而这3个对象各自的行为则可以如下：

- 工作、娱乐、学习COBOL等。
- 启动、刹车、加速等。
- 叫、抓东西、摇尾巴等。

以上列举的是现实对象，当将其应用到程序中时，则称之为软件对象。软件对象同样也是有属性和行为的。软件对象中的属性是通过其中的变量表示的，而软件对象中的行为则是通过其中的方法实现的。方法在面向对象技术中通常是指一个与对象相关联的函数。在COBOL中，方法需要单独定义。COBOL中的方法相当于一系列处理过程。这里的方法可以与C+＋中的函数比较。

从某种意义上讲对象是变量和相关方法的软件组合。其中特定的对象被称为实例。此外，将<span id="text00016.html_pg247"></span> 对象的变量置于它的方法的保护之下，这种技术也被称为封装。

<a id="text00016.html_hh3-243"></a>

### 12.1.2　类

在现实世界中，从相同类型的对象中提取出一个抽象的概念，便形成了类。例如，对于前面提到的3个对象，实际上分别属于以下这3个类：

- 人
- 车
- 狗

实际上，前面所说的一个人这个对象也就是人这个类的一个实例。人是有一些共性的，在面向对象中称之为共同的属性和行为。这些共同的属性和行为便是在类中进行定义的。

因此，严格地说，类是个大图，它定义了所有某种类的对象的共有的变量和方法。类变量包含由此类的所有实例共享的信息，所有实例共享此变量。类方法可以直接从类进行调用，而实例方法则必须在一个特定的实例上被调用。

**问题：** *对象、类以及实例它们之间有什么关系？*

<a id="text00016.html_hh3-244"></a>

### 12.1.3　继承的概念

关于继承，首先需要了解父类和子类的概念。例如，若将前面所说的3个类作为父类，则下面这些类分别可以作为与其相对应的子类：

- 男人、女人、老人、好人等等
- 公交车、小轿车、卡车、自行车等等
- 家犬、警犬、猎犬、牧羊犬等等

一般子类对象分为单继续与多继承。

当子类对象只有一个父类对象时，称为单继承。例如，对于一个男人这个对象，它是从一个人这个上级类对象继承而来，故是单继承。

当子类对象有两个或多个父类对象时，则称为多继承。例如，可以将上面的男人类和好人类同时作为父类，生成一个好男人的子类。则对于一个好男人这样一个对象，是分别从其上级类对象一个男人和一个好人继承而来的。这种情况便属于多继承。COBOL语言是支持多继承的。

从状态和行为的角度来看，继承可以分为取代继承、包含继承、受限继承和异化继承。下面分别予以介绍：

- 取代继承。子类对象完整地继承了所有父类的所有状态和行为。并且，子类没有修改原有的状态和行为或者增加新的状态和行为。
- 包含继承。子类对象完整地继承了所有父类的所有状态和行为。同时，子类还增加了新的状态和行为。
- 受限继承。子类对象部分地继承了父类的状态和行为，并且没有增加新的状态和行为。
- 异化继承。子类对象继承了父类的状态和行为，并且对原有的状态和行为进行了修改。

<span id="text00016.html_pg248"></span>

<a id="text00016.html_hh3-245"></a>

### 12.1.4　消息

消息用于软件对象之间交互和通信。例如，当一个对象希望另一个对象执行一个方法时，该对象需要发送一个消息给另一个对象。例如，对于前面的例子，在以下的过程执行中将传递相应的消息。

传递需要的接口，也就是实现这个消息的方法或者途径。

- 一个人向另一个人打招呼。
- 一个人将一辆车启动。
- 一个人给一只狗喂食。

通常，消息是由以下这3个部分组成的：

- 消息被发送到的对象
- 要执行的方法的名称
- 需要由此方法传递的任何参数

<a id="text00016.html_hh3-246"></a>

### 12.1.5　多态

多态可以分为编译时多态和运行时多态两种类别。其中编译时多态通常也称作重载。默认情况下，多态一般指的是运行时多态。

多态通常是根据消息而来的。例如，在课堂上老师给学生上课时，老师可以作为一个对象，而各位学生则为另一些对象。当老师讲述了一个知识点，可以认为是老师这个对象向不同的学生对象发送了一条消息。这时，有的学生将其记在了笔记上，有的学生仅仅是暂时记在了脑中，还有的学生可能在打瞌睡。这种现象便是所谓的多态性。

对于上面的例子，可以认为共有3种不同的学生类。对于老师这个对象在讲课时所发送的一条消息，这3个类都有一个同名的方法用以执行，即听课。其中一类学生听课的作用是记笔记；另一类学生听课的作用是记在脑中；还有一类学生听课的作用是打瞌睡。

<a id="text00016.html_hh3-247"></a>

### 12.1.6　接口

接口是无关对象用来进行彼此交互的设备。每个对象都有接口，并且一个对象可以实现多个接口。在接口中的所有方法都是抽象方法。并且在COBOL中，类通常都有两个接口：其中一个接口称为工厂接口；另一个接口称为对象接口或者实例接口。

例如，大型的宠物商店可以通过进销存系统来管理其中的一只狗。此时，进销存系统可以不关心它管理的项目的类，只需每个项目提供某些信息，如价格和条形码等。该系统并不在无关的项目上实施类关系，而是建立一个通信协议。该协议采用的形式便是接口中包含的一组常量和方法定义。

通常，接口主要有以下几点用处：

- 获得无关类之间的相似之处，而不必在无关项目上实施类关系。
- 声明一个或多个类可能要实现的方法。
- 显示对象的编程接口，而不必显示它的类。

<span id="text00016.html_pg249"></span>

<a id="text00016.html_hh2-248"></a>

## 12.2　定义类

在COBOL中，定义类同编写完整的COBOL程序一样，通常也是需要依次编写4个部的代码。下面分别予以介绍。

<a id="text00016.html_hh3-249"></a>

### 12.2.1　标志部中的定义

标志部是在定义COBOL中的类时要求必须具有的一个部。在标志部中主要说明类的名称以及该类的继承关系。当标志部用来定义类时，该部通常含有以下几个代码段：

- CLASS-ID代码段
- AUTHOR代码段
- INSTALLATION代码段
- DATE-WRITTEN代码段
- DATE-COMPILED代码段

对于以上这几个代码段，只有CLASS-ID代码段是必须具备的。该代码段用于指明类的名称及其继承关系。其余几个代码段可以省略。

例如，以下为一段标志部中类的定义代码：

```cobol
    IDENTIFICATION  DIVISION.
    CLASS-ID.  HUMANCLS   INHERITS  BASECLS.
    …
```

以上代码指定了类的名称和其继承关系。其中类的名称是通过CLASS-ID字段指定的，该类的名称为“HUMANCLS”。类的继承关系是通过INHERITS字段指定的。以上所定义的类是从名称为“BASECLS”的类继承而来的。

此外，由于COBOL是支持多继承的，因此在标志部中也可指定多个继承的类。指定多个继承类的方式如下：

```cobol
    IDENTIFICATION  DIVISION.
    CLASS-ID.  HUMANCLS   INHERITS  BASECLS-1
                                    BASECLS-2
                                    …
                                    BASECLS-N.
    …
```

最后需要注意的是，该类所继承的类通常是需要在后面环境部中的REPOSITORY代码段中进行指定的。而该类本身在REPOSITORY代码段中的指定通常是可选的。

<a id="text00016.html_hh3-250"></a>

### 12.2.2　环境部中的定义

环境部也是在定义COBOL中的类时必须要具备的一个部。环境部主要用于指明程序中的类和程序外部环境中的类之间的对应关系。当环境部用来定义类时，该部通常含有配置节中的以下字段：

- REPOSITORY字段
- SOURCE-COMPUTER字段

<span id="text00016.html_pg250"></span>

- OBJECT-COMPUTER字段
- SPECIAL-NAMES字段

对于以上字段，只有REPOSITORY字段是必须具备的。其中，REPOSITORY字段用于指定程序中的类和程序外部环境中的类的对应关系。这种指定方式类似于在普通COBOL程序环境部文件节FILE-CONTROL字段中对文件的指定。此外，在实际编写代码时，不要忘记注明配置节的标识符“CONFIGURATION SECTION”。

例如，下面为一段环境部中类的定义代码。此处的类的定义是紧接着以上标志部中的定义而来的。该段代码如下：

```cobol
    …
    ENVIRONMENT  DIVISION.
    CONFIGURATION  SECTION.
    REPOSITORY.
          CLASS  BASECLS  IS  'BASECLS'
          CLASS  HUMANCLS   IS  'HUMANCLS'.
    …
```

以上程序外部环境中的类是用引号引起来的。程序外部环境中的类的名字既可以和程序中类的名字相同，也可以不同。此外，有的书上也将此处的“IS”写为“AS”，这两者实际上是等效的。

下面给出普通程序中环境部中的通常格式。通过对比，可以发现在环境部中定义类的格式和在普通程序中定义的格式类似。该段代码如下：

```cobol
    …
    ENVIRONMENT  DIVISION.
    INPUT-OUTPUT  SECTION.
    FILE-CONTROL.
          SELECT  FILE-IN  ASSIGN  TO  S-SYSIN
          SELECT  FILE-OUT  ASSIGN  TO  S-SYSOUT.
    …
```

二者在格式上主要有以下几点类似之处：

- 定义类中的CONFIGURATION SECTION对应于普通程序中的INPUT-OUTPUT SECTION。
- 定义类中的REPOSITORY对应于普通程序中的FILE-CONTROL。
- 定义类中的CLASS…IS对应于普通程序中的SELECT…ASSIGN TO。
- 定义类中的BASECLS和HUMANCLS分别对应于普通程序中的FILE-IN和FILE-OUT。
- 定义类中的'BASECLS'和'HUMANCLS'分别对应于普通程序中的S-SYSIN和S-SYSOUT。

<a id="text00016.html_hh3-251"></a>

### 12.2.3　数据部中的定义

数据部主要用于定义一些类中用到的变量。这些变量属于类变量，通过该类所产生的对象将共享这些变量。根据前面所讲，对象中的这些变量是用来指定该对象的软件状态的。

数据部中只有WORKING-STORAGE SECTION（工作存储节）这一个节。该节是可选的，并且，在类的定义中，数据部本身也是可选的。

例如，接着前面HUMANCLS类的定义，该类在数据部中的代码可以如下：

<span id="text00016.html_pg251"></span>

```cobol
    …
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01   NAME    PIC  X(10).
    01   AGE      PIC  999.
    01   MOOD    PIC  X(5).
    …
```

以上定义的3个类变量在该类的实例被创建时作为该实例的数据，被静态地分配存储空间。有多少个实例被创建，也就相应地分配多个存储空间。并且，这些数据直到该实例被删除时才释放其存储空间。

默认情况下，这些实例中的数据对于该实例中的方法而言是全局数据。但是，实例中的数据同时又具有私有属性。也就是说，任何其他的类，包括该类的子类都无法直接对这些数据进行访问。

工作存储节在定义类的格式要求上和在普通程序中的大体类似。如01层、05层数据的写法，PIC语句的使用等。不过，该节在定义类时也有一些特别的要求，分别如下：

- 不可使用VALUE语句对类中的变量进行初始化。不过，对88层数据则是可以使用VALUE语句的。
- 不可使用外部属性。
- 可以使用全局属性，不过通常没什么实际效果。

<a id="text00016.html_hh3-252"></a>

### 12.2.4　类的完整定义

前面依次讲到了类在标志部、环境部、数据部中相应的定义方法。最后，还剩一个过程部中的定义。过程部主要用于定义类中的方法。如前面所讲，这些方法构成了类的软件行为。过程部在类的定义上也是可选的。

前面例子中HUMANCLS类的完整定义结构如下：

```cobol
    IDENTIFICATION  DIVISION.
    CLASS-ID.  HUMANCLS   INHERITS  BASECLS.
    *
    ENVIRONMENT  DIVISION.
    CONFIGURATION  SECTION.
    REPOSITORY.
        CLASS  BASECLS  IS  'BASECLS'
        CLASS  HUMANCLS   IS  'HUMANCLS'.
    *
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01   NAME    PIC  X(10).
    01   AGE      PIC  999.
    01   MOOD    PIC  X(5).
    *
    PROCEDURE  DIVISION.
            …
    END CLASS  HUMANCLS.
```

<span id="text00016.html_pg252"></span>

通过以上代码可以看到，当定义完一个类时，需要用END CLASS加上类名表示定义结束。此外，由于在定义类时数据部和过程部并不是必须的，因此下面的定义也是正确的：

```cobol
    IDENTIFICATION  DIVISION.
    CLASS-ID.  HUMANCLS   INHERITS  BASECLS.
    *
    ENVIRONMENT  DIVISION.
    CONFIGURATION  SECTION.
    REPOSITORY.
    CLASS  BASECLS  IS  'BASECLS'
    CLASS  HUMANCLS   IS  'HUMANCLS'.
    …
     END CLASS  HUMANCLS.
```

通过后面的学习可以知道，类的完整定义结构是类似于前面章节所讲的嵌套子程序的。类本身为最外层的嵌套，而对象和方法等则嵌套于其中。此处的省略号正是表示省略了类中所嵌套的其他内容。

<a id="text00016.html_hh2-253"></a>

## 12.3　定义方法

COBOL中的方法构成了COBOL中对象的软件行为。方法也是需要单独定义的。方法的定义通常是在类或者对象的过程部中完成的。COBOL中的方法可以被看作是一系列处理过程。

<a id="text00016.html_hh3-254"></a>

### 12.3.1　方法的定义

同定义类一样，方法定义也是分别由标志部、环境部、数据部和过程部中的定义所组成的。不过定义方法时只有标志部是必须具备的，其他3个部都是可选的。此外，当方法定义完成后，同样也使用END METHOD语句表明结束。

在标志部中，通过METHOD-ID来指定方法的名称。其他方法或程序通过此处所指定的名称来调用该方法。

在环境部中，此处仅有INPUT-OUT SECTION（输入输出节）。该节的用法和普通程序中的类似。这点和类的定义是不同的。

定义方法的数据部相对要复杂一些。当数据部用于定义方法时，该部的内容通常可以由以下这几个节所组成：

- FILE SECTION（文件节）。用于指定该方法中需要用到的文件。指定方式同在普通程序中的类似，不过此处仅能指定外部文件。
- LOCAL-STORAGE SECTION（本地存储节）。用于定义该方法所用到的本地临时数据。当方法执行完毕返回时，这些数据的存储空间也相应地被释放。
- WORKING-STORAGE SECTION（工作存储节）。用于定义该方法所用到的静态数据。这些数据在每一次调用该方法时，都为最近一次调用后的状态。
- LINGKAGE SECTION（连接节）。用于定义该方法需要用到的一些参数。其使用方式和普通程序中的类似。

<span id="text00016.html_pg253"></span>

根据前面的例子，以下3个方法分别表示人的工作、娱乐和学习COBOL这3个行为。其中表示人工作行为的方法定义如下：

```cobol
    IDENTIFICATION  DIVISION.
    METHOD-ID.  WORKING.
    *
     PROCEDURE DIVISION.
          DISPLAY  'I AM WORKING'.
    END METHOD  WORKING.
```

表示娱乐行为的方法定义如下：

```cobol
    IDENTIFICATION  DIVISION.
    METHOD-ID.  PLAYING.
    *
     PROCEDURE DIVISION.
          DISPLAY  'I AM PLAYING'.
    END METHOD  PLAYING.
```

表示学习COBOL的方法定义如下：

```cobol
    IDENTIFICATION  DIVISION.
    METHOD-ID.  LEARNING.
    *
     PROCEDURE DIVISION.
          DISPLAY  'I AM LEARNING COBOL'.
    END METHOD  LEARNING.
```

以上只是分别使用了DISPLAY语句用以简单地象征各方法的执行过程。COBOL中的方法实际上可以包含几乎任何COBOL中的常用语句。不过，对于以下这两条语句，在方法的定义中则是不可以出现的：

- ENTRY语句
- EXIT PROGRAM语句

此外还有一些语句，如ALTER语句、SEGMENTATION语句，等等。由于这些语句在ANSI COBOL-85中已经废除掉了，因此通常不必考虑它们。

<a id="text00016.html_hh3-255"></a>

### 12.3.2　嵌套在类与对象中的方法

方法既可以嵌套在类中，也可以嵌套在对象中。嵌套在类中的方法称为类的方法，嵌套在对象中的方法称为实例方法。

#### 1．嵌套在类中的方法

以下为将上一小节中定义的3个方法嵌套在MENCLS类中所形成的完整的类结构。该结构的代码如下：

```cobol
    IDENTIFICATION  DIVISION.
    CLASS-ID.  HUMANCLS   INHERITS  BASECLS.
    *
    ENVIRONMENT  DIVISION.
    CONFIGURATION  SECTION.
    REPOSITORY.
        CLASS  BASECLS  IS  'BASECLS'
        CLASS  HUMANCLS   IS  'HUMANCLS'.
    *
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01   NAME    PIC  X(10).
    01   AGE      PIC  999.
    01   MOOD    PIC  X(5).
    *
    PROCEDURE  DIVISION.
    *
    IDENTIFICATION  DIVISION.
    METHOD-ID.  WORKING.
    PROCEDURE DIVISION.
           DISPLAY  'I AM WORKING'.
    END METHOD  WORKING.
    *
    IDENTIFICATION  DIVISION.
    METHOD-ID.  PLAYING.
     PROCEDURE DIVISION.
           DISPLAY  'I AM PLAYING'.
    END METHOD  PLAYING.
    *
    IDENTIFICATION  DIVISION.
    METHOD-ID.  LEARNING.
     PROCEDURE DIVISION.
           DISPLAY  'I AM LEARNING COBOL'.
    END METHOD  LEARNING.
    END CLASS  HUMANCLS.
```

<span id="text00016.html_pg254"></span>

可以看到，以上依次将3个方法嵌套在MENCLS类的过程部中进行了定义。如此，便形成了一个完整的、具有一定功能的类。

#### 2．嵌套在对象中的方法

以下代码在MENCLS中定义了一个对象。并且，此处还将MENCLS中原有的类变量定义为了该对象的实例变量。代码如下：

```cobol
    IDENTIFICATION  DIVISION.
    CLASS-ID.  HUMANCLS   INHERITS  BASECLS.
    *
    ENVIRONMENT  DIVISION.
    CONFIGURATION  SECTION.
    REPOSITORY.
        CLASS  BASECLS  IS  'BASECLS'
        CLASS  HUMANCLS   IS  'HUMANCLS'.
    *
     IDENTIFICATION  DIVISION.
     OBJECT.
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01   NAME    PIC  X(10).
    01   AGE      PIC  999.
    01   MOOD    PIC  X(5).
    PROCEDURE  DIVISION.
           …
    END OBJECT.
    END CLASS  MENCLS.
```

<span id="text00016.html_pg255"></span>

以上便实现了类中对象的定义。嵌套在对象中的方法直接在对象的过程部中进行定义。此处相当于一个二层嵌套。将以上3个方法在对象中定义为实例方法的完整代码如下：

```cobol
    IDENTIFICATION  DIVISION.
    CLASS-ID.  HUMANCLS   INHERITS  BASECLS.
    *
    ENVIRONMENT  DIVISION.
    CONFIGURATION  SECTION.
    REPOSITORY.
        CLASS  BASECLS  IS  'BASECLS'
        CLASS  HUMANCLS   IS  'HUMANCLS'.
    *
     IDENTIFICATION  DIVISION.
     OBJECT.
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01   NAME    PIC  X(10).
    01   AGE      PIC  999.
    01   MOOD    PIC  X(5).
     PROCEDURE  DIVISION.
    *
    IDENTIFICATION  DIVISION.
    METHOD-ID.  WORKING.
    PROCEDURE DIVISION.
            DISPLAY  'I AM WORKING'.
    END METHOD  WORKING.
    *
    IDENTIFICATION  DIVISION.
    METHOD-ID.  PLAYING.
    PROCEDURE DIVISION.
            DISPLAY  'I AM PLAYING'.
    END METHOD  PLAYING.
    *
    IDENTIFICATION  DIVISION.
    METHOD-ID.  LEARNING.
    PROCEDURE DIVISION.
            DISPLAY  'I AM LEARNING COBOL'.
    END METHOD  LEARNING.
    END OBJECT.
    END CLASS  MENCLS.
```

<span id="text00016.html_pg256"></span>

以上代码表示在类HUMANCLS中的对象里有3个软件状态及3个软件行为。其中，3个软件状态分别使用以下3个实例变量来表示：

- NAME
- AGE
- MOOD

该对象中的3个软件行为则分别通过其中的3个实例方法来表示。这3个实例方法的名称依次如下：

- WORKING
- PLAYING
- LEARNING

<a id="text00016.html_hh2-256"></a>

## 12.4　定义客户程序

用来对方法进行调用的程序称为客户程序。类只是对变量和方法进行了定义，是一个静态的概念。而客户程序则可以执行类中定义的方法，它是一个动态的概念。

<a id="text00016.html_hh3-257"></a>

### 12.4.1　客户程序的定义

客户程序也是依次由标志部、环境部、数据部和过程部所组成。其中标志部和环境部是必须具备的，而数据部和过程部则是可选的。下面依次对其进行介绍。

#### 1．标志部中的定义

标志部主要用来定义客户程序的程序名。客户程序在标志部中的定义方式同普通程序的类似。下面为一段客户程序在标志部中的定义代码：

```cobol
    IDENTIFICATION  DIVISION.
    PROGRAM-ID.  CLIENT.
    …
```

#### 2．环境部中的定义

环境部主要用来指明客户程序中所用到的类和外部环境类之间的关系。在环境部中必须具有以下这两个字段：

- CONFIGURATION SECTION
- REPOSITORY

接着上面在标志部中定义的客户程序，其在环境部中的定义可以如下：

```cobol
    …
    ENVIRONMENT  DIVISION.
    CONFIGURATION  SECTION.
    REPOSITORY.
        CLASS  HUMANCLS   IS  'HUMANCLS'.
    …
```

<span id="text00016.html_pg257"></span>

#### 3．数据部中的定义

数据部用来定义客户程序中需要用到的一些数据。这些数据通常用来指向一个类。接着上面在环境部中定义的客户程序，其在数据部中的定义如下：

```cobol
    …
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01  M   USAGE  OBJECT  REFERENCE  HUMANCLS.
    …
```

以上代码中，M为在该客户程序中所定义的数据。该数据通过USAGE OBJECT REFERENCE指向HUMANCLS类。

#### 4．过程部中的定义

过程部主要用来创建或释放类的实例，操作实例中的变量，调用实例中的方法。过程部通常使用STOP RUN或EXIT PROGRAM表示客户程序的结束。此外，在程序结束标志后，还应使用END PROGRAM表示整个程序代码的结束。客户程序在过程部中的定义可以如下：

```cobol
    …
    PROCEDURE  DIVISION.
        INVOKE  HUMANCLS  'NEW'  RETURNING  M.
        INVOKE  M  'LEARNING'.
        EXIT  PROGRAM.
    END PROGRAM  CLIENT.
```

通过以上代码可以看出，在过程部中实际上是通过INVOKE语句实现实例的创建和方法的调用的。该段代码创建了一个HUMANCLS的实例，并且通过数据M引用该实例。此后，该段代码再通过数据M调用了该实例的一个方法LEARNING。最后，代码通过EXIT PROGRAM语句结束程序，并通过END PROGRAM CLIENT表示CLIENT程序代码段的结束。

<a id="text00016.html_hh3-258"></a>

### 12.4.2　通过客户程序调用方法

客户程序主要是为了调用实例中的方法，从而实现实例的软件行为。以前面定义的HUMANCLS类为例，下面这段客户程序分别调用了其中的3个方法。代码如下：

```cobol
    IDENTIFICATION  DIVISION.
    PROGRAM-ID.  CLIENT.
    *
    ENVIRONMENT  DIVISION.
    CONFIGURATION  SECTION.
    REPOSITORY.
        CLASS  HUMANCLS   IS  'HUMANCLS'.
    *
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01  M   USAGE  OBJECT  REFERENCE  HUMANCLS.
    *
    PROCEDURE  DIVISION.
            INVOKE  HUMANCLS  'NEW'  RETURNING  M.
            INVOKE  M  'WORKING'.
            INVOKE  M  'PLAYING'.
            INVOKE  M  'LEARNING'.
            EXIT  PROGRAM.
    END PROGRAM  CLIENT.
```

<span id="text00016.html_pg258"></span>

以上客户程序执行后，将有如下输出信息：

```text
    I AM WORKING
    I AM PLAYING
    I AM LEARNING COBOL
```

该段客户程序实际上首先创建了一个基于HUMANCLS类的实例。并且，该程序使用数据部中定义的数据M来引用该实例。其后，该程序通过数据M实现了HUMANCLS类的实例中3个方法的调用。关于HUMANCLS类的原型，同前面章节中的一致。

<a id="text00016.html_hh3-259"></a>

### 12.4.3　包含实例变量的方法调用

上一小节仅是使用客户程序实现了最基本的方法调用。在所调用的方法中，只包含了一条输出语句，而并未涉及实例中的变量。本节将在此基础上，讨论如何通过客户程序实现包含有实例变量的方法调用。

例如，在HUMANCLS类中有3个实例变量，可分别表示姓名、年龄和心情状态。此处要求通过客户程序，分别调用包含有以上3个实例变量的方法。其中要实现的功能是能够对实例状态进行设置，并得到该状态的输出信息。

为实现以上功能，首先需要重写HUMANCLS类。不妨将重写后的HUMANCLS类命名为HUMANCLS2。重写后的HUMANCLS2类需要包含6个方法。设置姓名、年龄和心情状态使用其中的3个方法。输出姓名、年龄和心情状态信息使用另外的3个方法。HUMANCLS2类的代码如下：

```cobol
    IDENTIFICATION  DIVISION.
    CLASS-ID.  HUMANCLS2   INHERITS  BASECLS.
    *
    ENVIRONMENT  DIVISION.
    CONFIGURATION  SECTION.
    REPOSITORY.
        CLASS  BASECLS  IS  'BASECLS'
        CLASS  HUMANCLS   IS  'HUMANCLS'.
    *
    IDENTIFICATION  DIVISION.
    OBJECT.
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01   NAME    PIC  X(10).
    01   AGE      PIC  999.
    01   MOOD    PIC  X(5).
     PROCEDURE  DIVISION.
    *
    IDENTIFICATION  DIVISION.
    METHOD-ID.  SETNAME.
    DATA  DIVISION.
    LINKAGE  SECTION.
    01   PASS-NAME   PIC  X(10).
    PROCEDURE DIVISION  USING  PASS-NAME.
           MOVE  PASS-NAME  TO  NAME.
    END METHOD  SETNAME.
    *
    IDENTIFICATION  DIVISION.
    METHOD-ID.  SETAGE.
    DATA  DIVISION.
    LINKAGE  SECTION.
    01   PASS-AGE   PIC  999.
    PROCEDURE DIVISION  USING  PASS-AGE.
           MOVE  PASS-AGE  TO  AGE.
    END METHOD  SETAGE.
    *
    IDENTIFICATION  DIVISION.
    METHOD-ID.  SETMOOD.
    DATA  DIVISION.
    LINKAGE  SECTION.
    01   PASS-MOOD   PIC  X(5).
    PROCEDURE DIVISION  USING  PASS-MOOD.
           MOVE  PASS-MOOD  TO  MOOD.
    END METHOD  SETMOOD.
    *
    IDENTIFICATION  DIVISION.
    METHOD-ID.  TELLNAME.
    PROCEDURE DIVISION.
           DISPLAY  'NAME IS: '  NAME.
    END METHOD  TELLNAME.
    *
    IDENTIFICATION  DIVISION.
    METHOD-ID.  TELLAGE.
    PROCEDURE DIVISION.
           DISPLAY  'AGE IS: '  AGE.
    END METHOD  TELLAGE.
    *
    IDENTIFICATION  DIVISION.
    METHOD-ID.  TELLMOOD.
    PROCEDURE DIVISION.
           DISPLAY  'MOOD IS: '  MOOD.
    END METHOD  TELLMOOD.
    *
     END OBJECT.
     END CLASS  MENCLS.
```

<span id="text00016.html_pg259"></span>

基于以上重写的HUMANCLS类，实现指定功能的客户程序代码如下：

```cobol
    IDENTIFICATION  DIVISION.
    PROGRAM-ID.  CLIENT.
    *
    ENVIRONMENT  DIVISION.
    CONFIGURATION  SECTION.
    REPOSITORY.
        CLASS  HUMANCLS   IS  'HUMANCLS'.
    *
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01  M   USAGE  OBJECT  REFERENCE  HUMANCLS.
    *
    PROCEDURE  DIVISION.
           INVOKE  HUMANCLS  'NEW'  RETURNING  M.
           INVOKE  M  'SETNAME'  USING  BY  CONTENT  'ROBIN'.
           INVOKE  M  'TELLNAME'.
           INVOKE  M  'SETAGE'  USING  BY  CONTENT  23.
           INVOKE  M  'TELLAGE'.
           INVOKE  M  'SETMOOD'  USING  BY  CONTENT  'GOOD'.
           INVOKE  M  'TELLMOOD'.
           EXIT  PROGRAM.
    END PROGRAM  CLIENT.
```

<span id="text00016.html_pg260"></span>

该段客户程序执行后，将有以下输出信息：

```text
    NAME IS: ROBIN
    AGE IS: 23
    MOOD IS: GOOD
```

最后需要注意的是，以上客户程序在调用设置实例变量的方法时，用到了参数传递，并通过所传递的参数对实例变量进行设置。在调用方法时实现参数传递的语法格式如下：

```text
    INVOKE  data  'method'  USING  BY  CONTENT  'parameter'.
```

<a id="text00016.html_hh2-260"></a>

## 12.5　定义子类

实际上，此前使用的HUMANCLS类以及HUMANCLS2类都属于BASECLS的子类。本节将重点从子类的角度出发，讨论面向对象中基于子类的继承技术。

<a id="text00016.html_hh3-261"></a>

### 12.5.1　子类的定义

子类的定义方式和前面章节中所讲到的类的定义方式大体相同。例如，以下为一个类名为TESTCLS的子类定义代码：

```cobol
    IDENTIFICATION  DIVISION.
    CLASS-ID.  TESTCLS   INHERITS  HUMANCLS  HUMANCLS2.
    *
    ENVIRONMENT  DIVISION.
    CONFIGURATION  SECTION.
    REPOSITORY.
        CLASS  HUMANCLS   IS  'HUMANCLS'.
        CLASS  HUMANCLS2   IS  'HUMANCLS2'.
    *
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01   TEST-NAME    PIC  X(10).
    01   TEST-AGE      PIC  999.
    01   TEST-MOOD    PIC  X(5).
    *
    PROCEDURE  DIVISION.
    *
    IDENTIFICATION  DIVISION.
    METHOD-ID.  TESTMETHOD.
    PROCEDURE DIVISION.
           DISPLAY  'THIS IS A SUBCLASS FOR TEST'.
           INVOKE  SELF  'LEARNING'.
    END METHOD  TESTMETHOD.
    *
    END CLASS  TESTCLS.
```

<span id="text00016.html_pg261"></span>

对于以上定义的子类，有以下两点需要特别注意：

- 该子类有两个上级类，分别为HUMANCLS和HUMANCLS2。因此，该子类实现了多继承。对应的代码为以下这条：

```text
        CLASS-ID.  TESTCLS   INHERITS  HUMANCLS  HUMANCLS2.
```

- 该子类中定义了一个方法，方法名为TESTCLS。并且，在该方法中，调用了其上级类的方法LEARNING。对应的代码为以下这条：

```text
        INVOKE  SELF  'LEARNING'.
```

<a id="text00016.html_hh3-262"></a>

### 12.5.2　子类的应用

在面向对象技术中，使用子类主要体现了继承的概念和作用。具体而言，在程序中应用子类通常有以下几个目的：

- 增强代码可重用性。这点主要体现在通过子类可以直接调用其上级类中已定义的方法，而不必再次进行定义。
- 使类更加具体、精确。例如，男人这个类作为人这个类的子类，就比人这个类所指的范围更加精确。在软件实现上主要是通过在子类中增加新的变量或方法，从而生成更加具体的实例。这一点实际上对应于前面所讲的包含继承。
- 可以重载从上级类中继承的方法，从而实现类的多样性，并可使由类生成的对象具有多态性。这一点实际上对应于前面所讲的异化继承。

下面结合具体的例子，以便更好地说明子类在实际程序中的应用。首先需要定义一个子类。不妨设该子类的类名为MANCLS，其上级类为HUMANCLS。并且，该类中包含一个对象的定义，在对象中可通过VALUE语句实现一些变量的初始化。定义代码如下：

```cobol
    IDENTIFICATION  DIVISION.
    CLASS-ID.  MANCLS   INHERITS  HUMANCLS.
    *
    ENVIRONMENT  DIVISION.
    CONFIGURATION  SECTION.
    REPOSITORY.
        CLASS  HUMANCLS   IS  'HUMANCLS'.
    *
     IDENTIFICATION  DIVISION.
     OBJECT.
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01   WORK-CODE     PIC  9.
         88  COBOL        VALUE 1.
         88  JAVA         VALUE 2.
         88  DELPHI       VALUE 3.
         88  VALID        VALUES  4
    THRU  8.
    01   WORK-VALUES
        05  FILLER     PIC X(30)   VALUE  'PROGRAMING WITH COBOL'.
        05             PIC X(30)   VALUE  'PROGRAMING WITH JAVA'.
        05             PIC X(30)   VALUE  'PROGRAMING WITH DELPHI'.
        05             PIC X(30)   VALUE  'OTHER WORK'.
        05             PIC X(30)   VALUE  'INVALID WORK CODE'.
    01   WORK-TABLE  REDEFINES  WORK-VALUES.
        05   WORKS  PIC X(30)   OCCURS  5  TIMES.
    01   WORK-SUB    PIC 9.
    *
    PROCEDURE  DIVISION.
    *
    IDENTIFICATION  DIVISION.
    METHOD-ID.  WORKMETHOD.
    DATA  DIVISION.
    LINKAGE  SECTION.
    01   IN-CODE   PIC  9.
    PROCEDURE DIVISION  USING  IN-CODE.
           EVALUATE  TRUE
            WHEN   COBOL
                 MOVE  1  TO  WORK-SUB
            WHEN   JAVA
                 MOVE  2  TO  WORK-SUB
            WHEN   DELPHI
                 MOVE  3  TO  WORK-SUB
            WHEN  VALID
                 MOVE  4  TO  WORK-SUB
            WHEN   OTHER
                 MOVE  5  TO  WORK-SUB
           END-EVALUATE.
           DISPLAY  WORKS  (WORK-SUB).
    END METHOD  WORKMETHOD.
    *
    END OBJECT.
    END CLASS  TESTCLS.
```

<span id="text00016.html_pg263"></span>

以上完成了HUMANCLS类的子类MANCLS的定义。下面通过一段客户程序对该子类进行操作，客户程序的代码如下：

```cobol
    IDENTIFICATION  DIVISION.
    PROGRAM-ID.  CLIENT.
    *
    ENVIRONMENT  DIVISION.
    CONFIGURATION  SECTION.
    REPOSITORY.
    CLASS  MANCLS   IS  'MANCLS'.
    *
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01  M   USAGE  OBJECT  REFERENCE  MANCLS.
    *
    PROCEDURE  DIVISION.
           INVOKE  MANCLS  'NEW'  RETURNING  M.
           INVOKE  M  'WORKING'.
           INVOKE  M  'WORKMETHOD'  USING  1.'.
           EXIT  PROGRAM.
    END PROGRAM  CLIENT.
```

以上客户程序执行后，将有如下输出信息：

```text
    I AM WORKING
    PROGRAMING WITH COBOL
```

对于以上代码需要注意的是，在客户程序中是可以直接调用在上级类中定义的方法的。例如，在该段代码里，WORKING为M所引用的对象在其上级类HUMANCLS中定义的方法。虽然该方法在对象所在的MANCLS子类中没有定义，但仍然是可以调用的。这一点体现了面向对象技术中继承的概念。

<a id="text00016.html_hh2-263"></a>

## 12.6　定义工厂对象

工厂对象是包含在类中的一个特殊的对象。每个类只能有一个工厂对象。在工厂对象中定义的变量和方法可以被该类的所有对象中的方法访问到。

<a id="text00016.html_hh3-264"></a>

### 12.6.1　工厂对象的定义

工厂对象是嵌套在类中进行定义的。与对象不同，工厂对象在定义时使用的标识符是FACTORY，而不是OBJECT。例如，以下为一段工厂对象的定义代码：

```cobol
    IDENTIFICATION  DIVISION.
    CLASS-ID.  FATRYCLS   INHERITS  TESTCLS.
    *
    ENVIRONMENT  DIVISION.
    CONFIGURATION  SECTION.
    REPOSITORY.
        CLASS  TESTCLS   IS  'TESTCLS'.
    *
    IDENTIFICATION  DIVISION.
     FACTORY.
     DATA  DIVISION.
     WORKING-STORAGE SECTION.
     01  FATRY-DATA   PIC  X(10).
     PROCEDURE  DIVISION.
    *
    IDENTIFICATION  DIVISION.
     METHOD-ID.  FATRYMETHOD.
     DATA  DIVISION.
     LINKAGE  SECTION.
     01  IN-OBJ   USAGE OBJECT REFERENCE SELF.
     PROCEDURE DIVISION  RETURNING  IN-OBJ.
            INVOKE SELF  'NEW'  RETURNING  IN-OBJ.
            INVOKE  IN-OBJ  'some method'.
     END METHOD FATRYMETHOD.
     END FACTORY.
    *
    IDENTIFICATION  DIVISION.
     OBJECT.
     …
     END OBJECT.
    END CLASS  FATRYCLS.
```

<span id="text00016.html_pg264"></span>

以上代码表示了在类中如何定义工厂对象。该工厂对象中定义了一个工厂变量和一个工厂方法，分别为FATRY-DATA和FATRYMETHOD。在FATRYMETHOD中，需要注意以下这段代码：

```text
    INVOKE SELF  'NEW'  RETURNING  IN-OBJ.
    INVOKE  IN-OBJ  'some method'.
```

该段代码表示通过NEW构造出了FATRYCLS类的一个对象，并且使用数据IN-OBJ对其引用。此后，直接通过数据IN-OBJ调用该对象中定义的一些方法。这一过程在工厂对象的方法中较常用。

<a id="text00016.html_hh3-265"></a>

### 12.6.2　工厂对象的应用

下面结合一个具体的例子，以便更好地理解工厂对象在实际中的应用。首先，定义一个名为HUMANCLS3的类，该类包含有一个工厂对象。其中该工厂对象中没有定义工厂变量，但定义了一个工厂方法。完整的定义代码如下：

```cobol
    IDENTIFICATION  DIVISION.
    CLASS-ID.  HUMANCLS3   INHERITS  BASECLS.
    *
    ENVIRONMENT  DIVISION.
    CONFIGURATION  SECTION.
    REPOSITORY.
        CLASS  BASECLS   IS  'BASECLS'.
    *
    IDENTIFICATION  DIVISION.
     FACTORY.
    PROCEDURE  DIVISION.
    *
    IDENTIFICATION  DIVISION.
     METHOD-ID.  CREATENM.
     DATA  DIVISION.
     LINKAGE  SECTION.
     01  IN-NAME  PIC  X(10).
     01  IN-OBJ   USAGE OBJECT REFERENCE SELF.
     PROCEDURE DIVISION  USING IN-NAME  RETURNING  IN-OBJ.
            INVOKE SELF  'NEW'  RETURNING  IN-OBJ.
            INVOKE  IN-OBJ  'SETNAME'  USING  IN-NAME.
     END METHOD  CREATENM.
     END FACTORY.
    *
    IDENTIFICATION  DIVISION.
     OBJECT.
     DATA DIVISION.
     WORKING-STORAGE SECTION.
     01  NAME  PIC X(10).
     PROCEDURE  DIVISION.
    *
     IDENTIFICATION  DIVISION.
     METHOD-ID.  SETNAME.
     DATA  DIVISION.
     LINKAGE  SECTION.
     01  PASS-NAME  PIC  X(10).
     PROCEDURE  DIVISION  USING  PASS-NAME.
            MOVE  PASS-NAME TO NAME.
     END METHOD  SETNAME.
    *
     IDENTIFICATION  DIVISION.
     METHOD-ID.  TELLNAME.
     PROCEDURE  DIVISION.
            DISPLAY  'NAME IS: '  NAME.
     END METHOD  TELLNAME.
    *
     END OBJECT.
    END CLASS  HUMANCLS3.
```

<span id="text00016.html_pg265"></span>

以上完成了包含有工厂对象的类的定义。根据该类的定义，下面为一段相应的客户程序，以实现对其中方法的调用。该程序代码如下：

```cobol
    IDENTIFICATION  DIVISION.
    PROGRAM-ID.  CLIENT.
    *
    ENVIRONMENT  DIVISION.
    CONFIGURATION  SECTION.
    REPOSITORY.
        CLASS  HUMANCLS3   IS  'HUMANCLS3'.
    *
    DATA  DIVISION.
    WORKING-STORAGE  SECTION.
    01  A   USAGE  OBJECT  REFERENCE  HUMANCLS3.
    01  B   USAGE  OBJECT  REFERENCE  HUMANCLS3.
    01  C   USAGE  OBJECT  REFERENCE  HUMANCLS3.
    *
    PROCEDURE  DIVISION.
        INVOKE  HUMANCLS3  'CREATENM'
             USING  BY  CONTENT  'ALEX'  RETURNING  A.
        INVOKE  HUMANCLS3  'CREATENM'
             USING  BY  CONTENT  'PETER'  RETURNING  B.
        INVOKE  HUMANCLS3  'CREATENM'
             USING  BY  CONTENT  'TOM'  RETURNING  C.
        INVOKE  A  'TELLNAME'
        INVOKE  B  'TELLNAME'
        INVOKE  C  'TELLNAME'
        EXIT  PROGRAM.
    END PROGRAM  CLIENT.
```

<span id="text00016.html_pg266"></span>

以上客户程序执行后，将有以下输出信息：

```text
    NAME IS: ALEX
    NAME IS: PETER
    NAME IS: TOM
```

以上代码所实现的功能顺序分别如下：

- 依次调用HUMANCLS3类中工厂对象的方法CREATENM生成3个该类的对象。这3个对象分别通过数据A、B、C引用。
- 在生成对象的同时，通过参数传递依次设置这些对象中的变量。其中设置变量的方法是在工厂对象的方法中进行调用的。
- 依次调用3个对象中的方法，显示每个对象中被设置后的变量。

<a id="text00016.html_hh2-266"></a>

## 12.7　异常处理

所谓异常，是指在程序执行期间中断指令的正常流程的事件。异常处理可以代替程序的错误处理过程，从而使程序的处理流程更加简明和清晰。

任何面向对象的程序设计语言都有其特定的异常处理方式。在COBOL中，异常指令是通过USE语句表示的。该语句的格式如下：

```text
    USE  AFTER  EXCEPTION  exception-name.
```

<span id="text00016.html_pg267"></span>

在以上语句格式中，exception-name表示相关异常的名称。在面向对象的COBOL中，通常有以下几种异常的名称：

- EC-OO
- EC-OO-CONFORMANCE
- EC-OO-EXCEPTION
- EC-OO-METHOD
- EC-OO-NULL
- EC-OO-RESOURCE
- EC-OO-UNIVERSAL
- EC-OO-IMP

这些异常的名称实际上是具有一定的意义的。例如，EC-OO-METHOD通常表示和方法相关的异常，而EC-OO-RESOURCE则通常表示和资源相关的异常，等等。

以上这些名称只是表示具体的异常种类。当对异常进行处理时，还需要使用相关的异常处理函数实现处理过程。例如，以下为一段常见的异常处理语句代码：

```cobol
    …
    USE  AFTER  EXCEPTION  EC-OO- UNIVERSAL.
    …
    DISPLAY  FUNCTION  function-name  FUNCTION function-name …
    …
```

以上代码段中的function-name表示相关的异常处理函数名。在COBOL中，通常有以下这几种异常处理函数名：

- EXCEPTION-STATUS
- EXCEPTION-STATEMENT
- EXCEPTION-LOCATION
- EXCEPTION-OBJECT

在系统内部，异常处理过程通常是通过以下几步完成的：

1．当程序在运行中产生一个异常时，会创建一个描述异常的对象。该对象称作异常对象。创建异常对象并将其交给系统称作抛出异常。

2．当抛出异常后，系统会首先在抛出异常的函数内部寻找异常处理过程。如果没有找到，则继续在调用该函数的函数内寻找。

3．在系统中通常会存在一些可以处理异常的代码块，这些代码块被称作异常处理器。选择合适的异常处理器并将异常传递给它，称作捕获异常。系统最终要么捕获异常，要么直接中断。

<a id="text00016.html_hh2-267"></a>

## 12.8　小结

本章主要讲解了在COBOL语言中是如何实现面向对象的编程技术的。在具体讲解COBOL中的面向对象技术之前，首先简单介绍了面向对象的一些基本概念，如对象、实例、封装、类、<span id="text00016.html_pg268"></span> 继承、消息、多态、重载和接口等。学习面向对象技术，必须理解以上这些概念。

在介绍完面向对象的基本概念之后，接下来详细讲解了COBOL中的类和方法。由于方法通常也是存在于对象中的，本章也讲解了类的对象的定义。类和方法构成了COBOL中面向对象技术的基本框架。

然后重点介绍了COBOL中的客户程序。在COBOL中实现面向对象的编程，通常都需要用到两种类型的代码。其中一种类型的代码用来表示类，另一种类型的代码则对应于客户程序。

本章最后分别介绍了子类、工厂对象和异常处理的概念及应用。其中子类主要体现了面向对象技术中继承的特点及用途。工厂对象是COBOL的一个特点，其类似于其他面向对象语言中的构造函数。异常处理是几乎任何面向对象语言都具备的，这里只要求对其有一个大致的了解。

<a id="text00016.html_hh3-268"></a>

### 习题

1．在面向对象的技术中，我们要注意哪些方面？

2\. COBOL语言中的面向对象与Java语言中的有什么不同？

</div>

<span id="text00017.html"></span>

<a id="text00017.html_chapter"></a>

<div class="chapter">

# 第13章　VSAM文件

VSAM文件用于把用户的逻辑数据（应用处理程序）与辅助存储器中的物理数据相连接，从而为程序员管理数据提供方便，程序员可根据不同的需要选择不同的数据组织。本章将主要介绍VSAM文件的基本概念，以及在COBOL程序中如何处理VSAM文件。

<a id="text00017.html_hh2-269"></a>

## 13.1　VSAM文件的概念

VSAM文件对于数据的存储及管理具有很强的灵活性及高效性，常用来组织和存放数据。COBOL程序中对文件的访问，实际上是对VSAM文件进行调用实现逻辑数据与物理数据的连接。关于VSAM文件的基本概念，需要了解以下几点，下面分别予以介绍。

<a id="text00017.html_hh3-270"></a>

### 13.1.1　分类及作用

VSAM文件的分类，相当于对应的VSAM数据集的分类。VSAM数据集通常分为以下几类：

- LDS。线性数据集（Linear Data Set）
- ESDS。进入顺序数据集（Entry Sequenced Data Set）
- RRDS。相对记录数据集（Relative Record Data Set）
- KSDS。索引顺序数据集（Key Sequenced Data Set）
- VRRDS。变长相对记录数据集（Variable-length Relative Record Data Set）

以上5类数据集都属于VSAM数据集。这些是VSAM最基本的概念，其中以KSDS为最常用。关于这5类VSAM数据集各自的概念及特征，将在后面的章节中详细讲解。

VSAM文件对于数据的组织和管理有多方面性。VSAM文件区别于普通文件的作用主要如下：

- 提供存储设备的独立性。
- 保障数据资料的安全性。
- 对数据具有高度的存取效率。
- 便于数据资料的转换。
- 便于数据资料的复原。
- 可以进行集中管理。
- 可适用于不同类型的作业处理方式。
- 更加容易使用与管理

<span id="text00017.html_pg270"></span>

<a id="text00017.html_hh3-271"></a>

### 13.1.2　管理方式

系统对VSAM文件的管理方式主要分为两方面：一方面为编目管理，为核心部分；另一方面为记录管理。

所有VSAM文件所在的数据集都必须要被编目，而编目管理主要用于对VSAM文件所在的数据集进行编目。编目管理主要通过综合编目设备ICF（Integrated Catalog Facility）进行。关于ICF在VSAM中的作用，主要包含以下两条：

- 定位VSAM数据集。
- 记录VSAM数据集的结构及状态信息。

系统中的编目主要分为两类：其中一类为主编目（Master Catalog）；另一类为用户编目（User Catalog）。主编目是在初始程序加载IPL（Initial Program Load）时建立的，其中主编目必须要有，而且只能建立唯一一个。

主编目是整个系统的中心所在，主编目中包含有系统信息以及用户编目的信息。一个主编目中可以包含多个用户编目。同时，主编目中也可包含VSAM文件的信息。用户编目只是用来记录和用户相关的信息，是可选的。用户编目中主要包含用户创建的一些程序及文件，同时也包含有用户创建的VSAM文件。用户编目自身的信息包含在主编目中，但是用户编目不能包含其他的子用户编目，其有唯一性。用户编目的作用主要有以下3点：

- 提高编目搜索的效率。
- 增强数据资料的完整性。
- 提供数据资料的可携带性。

系统中以VSAM文件为主的组织结构如图13.1所示。

<img src="images/Image00051.jpg" style="width:80.0%" alt="image" />

图13.1　文件组织结构图

VSAM文件根据文件中数据记录的格式，以提供对其多种的访问方式。这些访问方式包括直接访问、顺序访问以及混合访问。同时，这些VSAM数据集存在于直接访问存储设备DASD（Direct Access Storage Device）上。对VSAM文件的记录管理，能够顺序或直接存取磁盘中定长或不定长的记录。但是，COBOL程序只能实现对文件的读写操作。至于VASM文件的修改等方面，只能<span id="text00017.html_pg271"></span> 通过JCL来实现。

**问题：** *主编目与用户编目有什么区别？*

<a id="text00017.html_hh3-272"></a>

### 13.1.3　组织结构

VSAM文件内部的组织结构主要涉及CI和CA的概念。关于VSAM文件中数据记录的组织编号，还需要了解RBA的概念。以下分别对这3种概念进行讲解。

#### 1．CI的概念

CI是Control Interval的简称，VSAM中每次存取都是以CI为基本单位的。也就是说每一次进行I/O操作数据的转移量就是一个CI。也就是说，VSAM中数据的每次存取是以CI为基本单位的。CI中不仅记录了VSAM文件中的数据，也包含有与数据相关的一些信息。例如，图13.2所示为一个CI的结构。

<img src="images/Image00052.jpg" style="width:100.0%" alt="image" />

图13.2　CI结构示例

关于图13.2中CI的各项内容，分别介绍如下：

- CI中的记录实际上为逻辑记录，通常简称为LR（Logical Record）。VSAM文件是以CI为单位进行数据存取的，而COBOL程序则是以LR为单位进行记录读写的。
- CI中的Free Space可在创建VSAM文件时进行定义，以要求VSAM预留一定比率的空白区。该空白区的大小通过FREESPACE参数指定。但是通常只在KSDS和VRRDS中存在Free Space。
- CI中的RDF（Record Definition Field）用于描述CI中的记录。此处需要注意RDF与所描述记录的对应方式。图13.2中相同编号的RDF与记录相对应。当CI中有更多的记录时，也是通过这种首尾对应的方式进行匹配的。每一个RDF的大小为3个字节。RDF的数量则根据CI中记录的数量以及记录长度是否相同而定。当记录长度都相同时，只需要2个RDF。
- CI中最右边的CIDF（Control Interval Data Field）则用于记录Free Space的大小及其位置。CIDF的长度为4个字节。

CI的大小最少为512个字节，最多为32KB. CI的大小在创建时通过CISZ参数指定，并且必须为512的整倍数。

在COBOL程序对VSAM文件的数据进行访问时，首先会将整个CI读入地址空间。在这个时候可能一个CI中包括多条逻辑记录，程序只需要访问其中所需要的一条，并将其读入到程序的工作区域。如果逻辑记录长度超过一个CI的大小，便需要使用Spanned Record技术。Spanned Record技术是将超过一个CI大小的逻辑记录进行切分，并将它们存放到多个CI中。这一技术通常只适用于KSDS和ESDS。

<span id="text00017.html_pg272"></span>

#### 2．CA的概念

CA（Control Area），由多个CI所组成。在同一个VSAM数据集中，每一个CA都包含有相同数目的CI。关于CA，需要注意以下几点：

- CA的大小最小为1个磁道，最大为一个柱面。
- CA由VSAM基于unit of allocation（分配单元）参数进行选择。
- 所有的分配空间必须为CA的整倍数。

由于CI有多种样式，因此CA中所包含的CI可以为多种样式。这些CI既可存储变长逻辑记录，也可存储定长逻辑记录，还可以不存储任何逻辑记录。图13.3所示为CA通常的结构。

<img src="images/Image00053.jpg" style="width:100.0%" alt="image" />

图13.3　CA结构示例

**问题：** *CA与CI的区别是什么？*

#### 3．RBA的概念

RBA（Relative Byte Address），即相对字节位置的意思。VSAM文件中每一个逻辑记录都有一个相应的RBA。其中第一个记录的RBA为0，第二个记录的RBA为相对于第一个记录的偏移量。每一个记录的RBA都为其前面所有数据大小的总和。注意，首位从0开始。

例如，对于前面示例中的CI，其中所包含的3个逻辑记录的RBA分别如下：

- 记录1，RBA为0。
- 记录2，RBA为120。
- 记录3，RBA为200。

通过以上RBA的定义方式，可以知道RBA与CI在内存中的物理位置是无关的。当程序访问VSAM文件中的数据时，实际上是根据数据记录的RBA进行存取的。因此，通过对每一个记录进行RBA编号，VSAM文件提供了对于存储设备的独立性。这点可以跟C语言的指针进行对比。

<a id="text00017.html_hh3-273"></a>

### 13.1.4　设计步骤

一般VSAM文件的设计有两种：一种为在系统中进行完整的设计；另一种指通过使用JCL中的IDCAMS实用程序创建VSAM文件。下面我们讲解在系统中设计VSAM文件，这种方式需要遵循严格的步骤。其步骤依次如下：

1．定义主编目是使用VSAM文件的第一步。此处可通过AMS中的DEFINE MASTERCATALOG命令来定义主编目。

2．定义用户编目。当主编目建立好后，可根据实际需要定义用户编目。用户编目可以通过AMS中的DEFINE USERCATALOG命令建立。

3．定义空间。定义好目录之后，需要在磁盘中预留一块空间以存放VSAM文件。此时，可<span id="text00017.html_pg273"></span> 使用ASM中的DEFINE SPACE命令定义空间。

4．定义文件（Cluster）。当编目与空间都设置好后，便可定义VSAM文件了。此处所说的文件是从结构上的角度而言的，而非数据上的角度。因此，这里使用Cluster而非File来描述文件。定义Cluster，可通过AMS中的DEFINE CLUSTER命令进行。

5．载入文件（File）。以上所定义的VSAM文件是空的，此时需要载入数据到其中。载入数据也称为Data Set Loading，是VSAM文件设计的最后一步。此时既可通过AMS中的REPRO命令进行载入，也可使用应用程序进行载入。

当VSAM文件建立完毕，便可编写COBOL程序或使用AMS命令存取其中的数据了。图13.4从直观上反映了以上VSAM文件的设计步骤。

<img src="images/Image00054.jpg" style="width:70.0%" alt="image" />

图13.4 VSAM文件设计步骤

<a id="text00017.html_hh2-274"></a>

## 13.2　LDS

LDS即线性数据集（Linear Data Set）。其为最简单的一类VSAM数据集，其中只包含有数据，而不含任何控制信息。LDS通常仅用于保存和备份数据。

<a id="text00017.html_hh3-275"></a>

### 13.2.1　LDS的结构及特征

LDS中仅包含有数据部分，并且这些数据是纯粹的数据，没有形成逻辑记录。LDS区别于其他VSAM数据集最大的特点就是在LDS的CI中是没有RDF及ICDF控制信息的。在其他方面，LDS同其他VSAM数据集一样。图13.5为LDS的基本结构示意图。

<img src="images/Image00055.jpg" style="width:80.0%" alt="image" />

图13.5　LDS基本结构图

由于LDS中仅含有数据，并且这些数据是线性的。故LDS的特征分别如下：

- LDS仅由ICF进行编目管理，而没有记录管理。

<span id="text00017.html_pg274"></span>

- LDS中仅含有数据部分，而没有索引部分。
- 在LDS中不能定义次索引（Alternate Index）。
- 在LDS中不能使用Spanned Record技术。
- LDS中CI的大小最小为4KB，最大为32KB。
- LDS中的CI不含控制信息RDF以及CIDF。
- COBOL应用程序必须清楚LDS中各段数据所表示的意义。

<a id="text00017.html_hh3-276"></a>

### 13.2.2　计算LDS的空间大小

计算LDS的空间大小与其他类别的VSAM数据集一样，一般按照以下5个步骤进行：

1．计算每一CI中数据记录的数量。对于LDS而言，该数量为1。

2．计算所需要的CI数量。对于LDS而言，该数量通常直接给出。

3．计算每一CA中所包含CI的数量，计算公式如下：

```text
        每一 CA 中所含 CI 数量 = 每一磁道上的 CI 数量 * 每一 CA 所包含的磁道数量
```

4．计算所需要的CA数量，计算公式如下：

```text
        所需 CA 数量 = 所需 CI 数量 / (每一 CA 中所含 CI 数量 * (1- CA 中的自由空间))
```

实际上，由于在LDS中并不能指定Free Space，因此上式中“CA中的自由空间”这一项通常为0。以上公式只是为了统一反映VSAM数据集空间大小的计算。同时，当通过该公式得到的运算结果包含小数时，需要对小数部分向上取整。

5．计算所需要的柱面或磁道数量，计算公式如下：所需柱面或磁道数量= CA的大小＊所需CA的数量

```text
        所需柱面或磁道数量 = CA 的大小 * 所需 CA 的数量
```

需要注意的是，当CA的大小为一个柱面时，使用柱面单位；当CA的大小小于一个柱面时，使用磁道单位。如此，便可得到LDS的空间大小。由于空间是以柱面或磁道为单位进行分配的，因此该空间大小也是以柱面或磁道为数量单位的。

以上计算步骤中涉及到的CI所需的数量以及CA的大小是直接给出的。CA的大小以柱面或磁道为单位，并且每一柱面包含15个磁道。因此，通过CA的大小也可得到每一CA所包含的磁道数量。其余一些数据，如所需CA数量等，则是通过前面的步骤计算得到的。

至于以上第3个步骤中所涉及到的每一磁道上的CI数量，则需要根据查表得到。表格中主要<span id="text00017.html_pg275"></span> 包含CI的大小、物理记录的大小以及每一磁道上物理记录的数量这3个数据量。并且，这3个数据量的单位都是字节。相应表如表13.1所示。

**表13.1　物理记录对应表（1）**

|  |  |  |
|----|----|----|
| **CI大小** | **物理记录大小** | **每一磁道上所包含的物理记录数量** |
| 512 | 512 | 49 |
| 1024 | 1024 | 33 |
| 1536 | 1536 | 26 |
| 2048 | 2048 | 21 |
| 2560 | 2560 | 17 |
| 3072 | 3072 | 15 |
| 3584 | 3584 | 13 |
| 4096 | 4096 | 12 |
| 4608 | 4608 | 10 |
| 5120 | 5120 | 9 |
| 5632 | 5632 | 9 |
| 6144 | 6144 | 8 |
| 6656 | 6656 | 7 |
| 7168 | 7168 | 7 |
| 7680 | 7680 | 6 |
| 8192 | 8192 | 6 |

表13.1中CI的大小都是512字节的整倍数。同时，表中CI的大小和物理记录的大小是相等的。下面一张表中的数据则反映了CI的大小为2048字节的整倍数的情况。注意，该表中CI的大小和物理记录的大小不一定相等。相应表格如表13.2所示。

**表13.2　物理记录对应表（2）**

|  |  |  |
|----|----|----|
| **CI大小** | **物理记录大小** | **每一磁道上所包含的物理记录数量** |
| 10240 | 10240 | 5 |
| 12288 | 12288 | 4 |
| 14336 | 7168 | 7 |
| 16384 | 16384 | 3 |
| 18432 | 18432 | 3 |
| 20480 | 10240 | 5 |
| 22528 | 5632 | 9 |
| 24576 | 24576 | 2 |
| 26624 | 26624 | 2 |
| 28672 | 7168 | 7 |
| 30720 | 10240 | 6 |
| 32768 | 16384 | 3 |

实际上，CI中所包含的逻辑记录最终还是由磁道上的物理记录所体现出来的。CI、物理记录以及磁道这3者之间的关系如图13.6所示。

<span id="text00017.html_pg276"></span>

<img src="images/Image00056.jpg" style="width:80.0%" alt="image" />

图13.6　CI、物理记录与磁道示例关系图

下面通过一个具体的例子说明LDS的空间大小实际是如何计算的。不妨假设所需计算的LDS有如下要求及属性：

- 该LDS需要500个CI，并且每个CI的大小为4KB。
- 该LDS中每个CA的大小为一个柱面。
- 该LDS存储在磁盘设备上，并且设备型号为3390。

则根据以上信息，计算该LDS的空间大小步骤如下：

1．计算每一CI中数据记录的数量。由于该VSAM数据集为LDS，因此这一数量为1。

2．计算所需的CI数量。由所提供的信息，该数量为500。

3．计算每一CA中所包含CI的数量。注意，此处CI的大小为4KB，即4096个字节。根据CI的大小查表得对应的物理记录大小也为4096字节，并且每一磁道上包含12个物理记录。因此，可得到每一磁道上所包含的CI数量也为12。同时，由于此时CA的大小为一个柱面，故每一CA包含15个磁道。有了这2个数据量，便可通过以上公式计算结果如下：

```text
        每一 CA 中所含 CI 数量 = 12 * 15 = 180
```

4．计算所需要的CA数量。通过第2个步骤可得到所需CI数量为500。通过第3个步骤可得到每一CA中所含CI数量为180。并且，由于该VSAM数据集为LDS，因此CA中的自由空间为0。有了以上这3个数据量，便可通过公式计算结果如下：

```text
        所需 CA 数量 = 500 / (180 * (1- 0)) = 3（注意：实际运算结果为2.77…7，通过向上
        取整得到所求结果为3）
```

5．计算所需要的柱面或磁道数量。由于给定了CA的大小为一个柱面，并且通过以上第4个步骤得到所需CA数量为3。因此，可通过公式计算结果如下，同时得到LDS空间大小为3个柱面：

```text
        所需柱面数量 = 1 * 3 = 3
```

<a id="text00017.html_hh2-277"></a>

## 13.3　ESDS

ESDS是进入顺序数据集（Entry Sequenced Data Set）。ESDS中数据的存放必须依照先后顺序进行，并且新增的数据必须在原数据的末尾添加。

<a id="text00017.html_hh3-278"></a>

### 13.3.1　ESDS的结构及特征

ESDS仅有数据部分，但是数据并非线性的。ESDS中的数据有其独特的逻辑结构，且每一记录主要通过相对字节位置RBA进行识别。在ESDS中包含有RDF和CIDF控制信息。图13.7所示为一个ESDS的基本结构。

<span id="text00017.html_pg277"></span>

<img src="images/Image00057.jpg" style="width:100.0%" alt="image" />

图13.7　ESDS基本结构图

ESDS是一种以先后顺序存放数据记录的VSAM数据集，有其一定的特征。这些特征分别如下：

- ESDS中仅含有数据部分，并且数据形成了逻辑记录。
- 逻辑记录既可为定长记录，也可为变长记录。
- 逻辑记录不可删除，不过可以进行逻辑隐藏。
- 新的数据只可在原数据的末尾进行添加。
- 对逻辑记录既可进行顺序访问，也可进行直接访问。
- 当对逻辑记录进行顺序访问时，访问顺序为记录插入的顺序。
- 当对逻辑记录进行直接访问时，根据记录的RBA进行访问。
- 支持Spanned Record技术。
- 在创建时不能预留Free Space。
- 可以更新数据记录的内容，但不能改变原有记录的长度。
- 不能改变资料记录的RBA。

<a id="text00017.html_hh3-279"></a>

### 13.3.2　ESDS的访问方式

ESDS与LDS不同，其可以用于在程序中进行处理和访问。可以存取ESDS文件中数据的程序设计语言通常有以下几种：

- COBOL
- ASSEMBLER（大型机汇编语言）
- PL/1
- RPG
- VS FORTRAN

ESDS的访问方式主要有顺序访问和直接访问这两种。

#### 1．顺序访问方式

顺序访问方式是对ESDS文件进行访问的最常用的一种方式。顺序访问就是根据记录的存放顺序自动查找获得。例如，对于上一小节所列出的ESDS文件，图中根据其逻辑记录LR的存放顺序进行了人为的编号。其中LR 1为存放的第一条逻辑记录，LR 2为存放的第二条逻辑记录，其<span id="text00017.html_pg278"></span> 余依次类推。这些逻辑记录既可在VSAM文件设计时通过载入文件的方式进行存放，也可通过此后的应用程序进行写入。

这里不妨假设需要访问该ESDS文件中的逻辑记录LR 10。如果通过顺序访问方式，则其访问过程依次如下：

1．从包含有逻辑记录LR 1、LR 2、LR 3、LR 4的CI开始访问。由于LR 10并不在该条CI内，因此继续访问下一条CI。

2．访问包含有逻辑记录LR 5、LR 6、LR 7、LR 8的CI。由于该条CI中也没有LR 10，因此继续访问下一条CI。

3．访问包含有逻辑记录LR 9、LR 10、LR 11的CI。该条CI中包含有LR 10，因此将该CI读入地址空间，并将其中的逻辑记录LR 10读入程序工作区域。

#### 2．直接访问方式

直接访问方式是通过ESDS文件中逻辑记录的RBA进行访问的。有以下几点需要注意的地方：

- 当对ESDS文件中的逻辑记录进行直接访问时，必须要提供该记录的RBA。
- 逻辑记录的RBA只和该记录在ESDS文件中所在的位置有关。当一条新的记录被添加到ESDS文件中时，其RBA便同时得到确定。
- 第一条逻辑记录的RBA为0。
- 除第一条逻辑记录外，其余逻辑记录的RBA为相对于第一条逻辑记录的偏移量。
- 可通过建立次索引的方式跟踪RBA的变化轨迹。
- RBA总是为全字二进制整数（关于全字的概念，将在大型机汇编语言扩展一章中详细讲解）。

这里不妨假设上一小节中所列出的ESDS文件中每条CI的大小为4KB。则以上各条CI中第一个逻辑记录的RBA分别如下：

- 第一条CI中的第一个逻辑记录为LR 1，其RBA数值为0。
- 第二条CI中的第一个逻辑记录为LR 5，其RBA数值为4096。
- 第三条CI中的第一个逻辑记录为LR 9，其RBA数值为8192。
- 第四条CI中没有逻辑记录，因此不存在RBA数值。

同时，如果第三条CI中的逻辑记录LR 9的长度为200个字节，则可得到LR 10的RBA为8392。由于LR 10是紧接着LR 9存放的，因此可直接用LR 9的RBA8192加上LR 9的长度200得到。但对于LR 9而言，由于其和LR 8之间还有未使用空间及控制信息，因此不能如此计算。当通过直接访问方式访问LR 10时，便可直接通过其RBA值8392进行访问了。

最后，关于ESDS文件中数据的访问及其相关操作，主要有以下几点需要特别注意：

- ESDS文件提供两种访问方式，分别为顺序访问方式和直接访问方式。其中直接访问方式是根据逻辑记录的RBA进行访问的。
- ESDS中可访问的逻辑记录包括定长记录、变长记录以及Spanned Record。
- 对ESDS文件添加新的数据时，只可在该文件中原有数据的末尾进行添加。在原有数据的开头或中间进行添加都是不允许的；这一点同时也保证了ESDS文件中的数据均为顺序存放的，体现了ESDS的特征。
- ESDS文件中逻辑记录的内容可以被更改，但逻辑记录的长度不可被更改。因为如果某一<span id="text00017.html_pg279"></span> 逻辑记录的长度被更改，则将会影响到后面记录的RBA值。
- ESDS文件中的逻辑记录不可在物理上将其删除。因为若将其从物理上删除了，则相当于将该记录的长度更改为0。这样仍然会影响后面记录的RBA值。不过，在应用程序中可将其内容视为空，以此从逻辑上将其删除，实现逻辑隐藏。

**问题：** *ESDS与LDS有哪些不同？*

<a id="text00017.html_hh3-280"></a>

### 13.3.3　Spanned Record技术

Spanned Record技术，简单地说就是当逻辑记录长度大于一个CI的大小时，将其进行分割使用多个CI进行存放。图13.8反映了这一技术的特点。

<img src="images/Image00058.jpg" style="width:100.0%" alt="image" />

图13.8　Spanned Record技术示例图

根据图13.8，这条逻辑记录被划分为3个逻辑记录分段，并依次存放在3个CI中。当程序需要访问该条逻辑记录时，需要将这3个CI同时读入地址空间。然后将这3个CI中的逻辑记录分段整合为一条完整的逻辑记录，读入程序的工作区域。

关于Spanned Record技术，主要有以下几点需要注意：

- Spanned Record技术仅适用于ESDS文件和KSDS文件。
- 使用Spanned Record技术处理的逻辑记录其长度应该大于一个CI的大小。
- 所处理的逻辑记录需要通过AMS中的DEFINE CLUSTER里的SPANNED参数进行定义。
- 所处理的逻辑记录以CI的大小为单位进行分割，并将分割后的内容分别存放在多个CI之中。
- 存放逻辑记录分段的每个CI中应有两个RDF控制信息，以保证其连贯性。
- 当文件中各条逻辑记录的长度变化范围较大时，Spanned Record技术可节省数据集的存储空间。原因是使用Spanned Record技术后，CI中未被使用的空间大小将相对减少。
- Spanned Record技术只可跨越多个CI进行，而不可跨越CA。

实际上，当逻辑记录的长度大于CI的大小减去7倍的RDF与CIDF大小之和时，便将对其处理。此时，VSAM文件管理系统会将其视做一个Spanned Record，并使用一个以上的CI进行存放。

需要注意的是，使用Spanned Record技术划分的逻辑记录是从某一CI的开始位置进行存放的。同时，整个逻辑记录的最大长度为一个CA的大小减去其中控制信息的长度。

当在应用程序中访问Spanned Record时，主要有以下两点需要注意：

- 必须使用MOVE模式对其进行访问。

<span id="text00017.html_pg280"></span>

- 程序的工作区域以及I/O区域必须足够大，其空间大小至少应该大于数据集中最大的一个Spanned Record的长度。

<a id="text00017.html_hh3-281"></a>

### 13.3.4　计算ESDS的空间大小

计算ESDS的空间大小同样需要依次按照5个步骤进行。这5个步骤分别如下：

1．计算每一CI中逻辑记录的数量。

2．计算所需要的CI数量。

3．计算每一CA中所包含CI的数量。

4．计算所需要的CA数量。

5．计算所需要的柱面或磁道数量。

此外，对于包含有定长逻辑记录和变长逻辑记录的ESDS，具体计算方式将略有不同。下面分别作以介绍。

#### 1．计算含定长记录的ESDS空间大小

假设所需计算的ESDS有如下要求及属性：

- 该ESDS的CI大小为2KB。
- 该ESDS的CA大小为5个磁道。
- 该ESDS的逻辑记录大小为200个字节。
- 该ESDS所需逻辑记录的数量为5000个。
- 该ESDS存储在磁盘设备上，并且设备型号为3390。

则根据以上步骤，计算该ESDS的空间大小如下：

1．计算每一CI中逻辑记录的数量。由于该ESDS中每个逻辑记录的大小为200字节，因此为定长逻辑记录。对于定长逻辑记录，可以用CI中逻辑记录所占总空间的大小除以每一逻辑记录的大小得到所求数据。其中，CI中逻辑记录所占总空间的大小由CI的大小减去控制信息及自由空间的大小得到。

当CI中存放的是定长逻辑记录时，每一CI中的控制信息将只包含2个RDF及1个CIDF。由于RDF的大小为3个字节，CIDF的大小为4个字节，因此控制信息总共为10个字节。

CI自由空间的大小则由CI的大小乘以自由空间的比率得到。对于ESDS而言，自由空间比率为0。此处只是为了统一反映VSAM数据集空间大小的计算列出它。

根据以上分析，可得到在逻辑记录为定长记录的情况下，每一CI中记录数量的计算公式如下：

```text
        每一 CI 中逻辑记录的数量 = (CI 的大小 － CI 的大小 * CI 自由空间比率 – 10) / 逻辑记
        录的大小
```

需要注意的是，为保证ESDS的空间足够存放所需逻辑记录，对于以上计算结果需要向下取整。这点同计算所需CI数量及所需CA数量时的向上取整是不同的。

对于本例中的ESDS，根据以上公式可计算本步骤所求数据如下：

```text
        每一 CI 中逻辑记录的数量 = (2048 － 2048 * 0 – 10) / 200 = 10
```

2．计算所需要的CI数量。此处所需CI数量同计算LDS空间时不同，并没直接给出来。不<span id="text00017.html_pg281"></span> 过，此处给出了所需逻辑记录的数量。因此，可以将所需逻辑记录的数量除以步骤1得到的每一CI中所含记录的数量得到所求结果。计算公式如下：

```text
        所需 CI 数量 = 所需逻辑记录数量 / 每一 CI 中数据记录的数量
```

为保证ESDS的空间足够存放所需逻辑记录，对于以上计算结果需要向上取整。对于本例中的ESDS，根据以上公式可计算本步骤所求数据如下：

```text
        所需 CI 数量 = 5000 / 10 = 500
```

3．计算每一CA中所包含CI的数量。CA是以磁道或柱面为单位的，而磁道通过物理记录则是可以与CI对应起来的。同时，对于3390的设备，每一柱面为15个磁道。也就是说，当CA以柱面为单位时，也是可以转换为磁道的。因此，计算本步骤所需数据，最终也是以磁道为媒介的，计算公式如下：

```text
        每一 CA 中所含 CI 数量 = 每一磁道上的 CI 数量 * 每一 CA 所包含的磁道数量
```

以上公式同计算LDS的空间大小时对应步骤中的公式实际上是相同的。此外，对于本例中的ESDS，每一磁道上的CI数量仍然需要通过查表得到。由于此时CI大小为2KB，因此通过查表13.1可得到每一磁道上的CI数量为21。故对于本步骤所求的数据计算如下：

```text
        每一 CA 中所含 CI 数量 = 21 * 5 = 105
```

4．计算所需要的CA数量。本步骤同计算LDS的空间大小时所对应步骤中的公式一致，其计算公式如下：

```text
        所需 CA 数量 = 所需 CI 数量 / (每一 CA 中所含 CI 数量 * (1- CA 中的自由空间))
```

注意以上公式中CA中的自由空间这一项对于ESDS而言仍然为0。同时，为保证空间大小足够，计算结果仍然需要向上取整。对于本例中的ESDS，此项数据计算如下：

```text
        所需 CA 数量 = 500 / (105 * (1- 0)) = 5
```

5．计算所需要的柱面或磁道数量。本步骤同计算LDS的空间大小时所对应步骤中的公式一致，其计算公式如下：

```text
        所需柱面或磁道数量 = CA 的大小 * 所需 CA 的数量
```

由于此处CA是以磁道为单位的，因此需要计算所需磁道数量。最终可得到该ESDS的空间大小为25个磁道。计算如下：

```text
        所需磁道数量 = 5 * 5 = 25
```

#### 2．计算含变长记录的ESDS空间大小

假设所需计算的ESDS有如下要求及属性：

- 该ESDS的CI大小为4KB。
- 该ESDS的CA大小为1个磁道。
- 该ESDS的平均逻辑记录大小为100个字节。
- 该ESDS所需逻辑记录的数量为8000个。
- 该ESDS存储在磁盘设备上，并且设备型号为3390。

对于存放变长记录的ESDS而言，其空间大小的计算主要是第一个步骤同定长记录时的情况不同。存放变长记录的CI中每一记录都有一个对应的RDF，同时，整个CI中只有一个CIDF。由<span id="text00017.html_pg282"></span> 于RDF的大小都为3个字节，而CIDF的大小为4个字节。因此，在变长记录情况下，计算每一CI中逻辑记录的数量公式如下：

```text
    每一 CI 中逻辑记录的数量 = (CI 的大小 － CI 的大小 * CI 自由空间比率 – 4) / (平均逻辑记
录的大小 + 3)
```

对于本例中的ESDS而言，此项数据计算如下：

```text
    每一 CI 中逻辑记录的数量 = (4096 － 4096 * 0 – 4) / (100 + 3) = 39
```

注意，为保证ESDS有足够的空间，以上对计算结果进行了向下取整。后面的步骤与在定长记录的情况下类似。下面直接给出本例中每一步的计算过程：

```text
    所需 CI 数量 = 8000 / 39 = 206
    每一 CA 中所含 CI 数量 = 12 * 1 = 12
    所需 CA 数量 = 206 / (12 * (1-0)) = 18
    所需磁道数量 = 1 * 18 = 18
```

为保证空间足够大，对于以上计算所需CI数量和所需CA数量的运算结果都进行了向上取整。最终可以得到，该含有变长记录的ESDS空间大小应该为18个磁道。

**问题：** *定长与变长ESDS的空间大小的区别是什么？*

<a id="text00017.html_hh2-282"></a>

## 13.4　RRDS

RRDS（Relative Record Data Set）指相对记录数据集。在RRDS中存在着许多固定长度的存储区域，称为Slot. RRDS中的数据便存放在这些Slot中。

<a id="text00017.html_hh3-283"></a>

### 13.4.1　RRDS的结构及特征

RRDS结构上的特点就是将每一个CI中的数据部分都划分为了等长的Slot。然后将这些Slot都进行了相对记录编号RRN（Relative Record Number）。图13.9所示为某一RRDS的基本结构。

<img src="images/Image00059.jpg" style="width:100.0%" alt="image" />

图13.9　RRDS基本结构图

基于以上结构，RRDS主要有以下特征：

- RRDS中只有数据部分。
- RRDS中的逻辑记录存放在预先设置好的Slot中。

<span id="text00017.html_pg283"></span>

- 每一个Slot都有一个对应的RDF。该RDF用于指示该Slot中是否存在数据。
- 每一个CI中包含有相等数目的Slot，其数目根据CI的大小及记录的长度决定。
- Slot被编号，编号被称为相对记录号码RRN，并且RRN唯一。
- 逻辑记录按RRN进行存放。
- 逻辑记录只能为定长记录。
- 可以删除逻辑记录，并将其所占Slot置为空状态。
- 新的逻辑记录只能在空的Slot上添加。
- 对逻辑记录既可进行顺序访问，也可进行直接访问。
- 当对RRDS进行随机载入数据时，需要通过用户程序进行。
- 在创建RRDS时不能预留Free Space。
- 可以更新逻辑记录的内容，但不可更改逻辑记录的长度。
- 不能建次索引。
- 不能改变逻辑记录的RRN。

<a id="text00017.html_hh3-284"></a>

### 13.4.2　RRDS的访问方式

同ESDS文件一样，可以存取RRDS文件中数据的程序设计语言通常也有以下几种：

- COBOL
- ASSMBLER
- PL/1
- RPG
- VS FORTRAN

同ESDS文件一样，RRDS的访问方式通常也包含有顺序访问和直接访问两种。对于顺序访问方式，需要注意以下两点：

- 访问的顺序依据RRN的值从小到大的顺序。
- 顺序访问时，对于空的Slot，VSAM文件管理系统将自动跳过。

当对RRDS中的数据记录进行直接访问时，将根据记录的RRN进行。对于直接访问方式，需要注意以下两点：

- VSAM文件管理系统将在内部把所提供的RRN转换为RBA，以对记录进行访问。
- 不可直接使用RBA访问RRDS中的数据。

除此之外，RRDS中还可存在一种访问方式，称作跳跃顺序访问方式。该访问方式的处理过程类似于直接访问，也是通过RRN的值获得数据记录。不过在该方式中，数据记录必须根据RRN值由小到大的顺序进行检索。

**问题：** *RRDS的访问方式有几种，每种需要注意的地方是什么？*

<a id="text00017.html_hh3-285"></a>

### 13.4.3　计算RRDS的空间大小

计算RRDS空间的大小同前面计算ESDS空间的大小类似。并且，由于RRDS中的逻辑记录只能为定长的，因此RRDS空间大小的计算只存在这一种情况。

下面直接给出计算RRDS空间大小的各个步骤及相应的计算公式。

<span id="text00017.html_pg284"></span>

1．计算每一CI中逻辑记录的数量。计算公式如下：

```text
        每一 CI 中逻辑记录的数量 = (CI 的大小 － CI 的大小 * CI 自由空间比率 – 4) / (逻辑记
        录的大小 + 3)
```

2．计算所需要的CI数量。计算公式如下：

```text
        所需 CI 数量 = 所需逻辑记录数量 / 每一 CI 中数据记录的数量
```

3．计算每一CA中所包含CI的数量。计算公式如下：

```text
        每一 CA 中所含 CI 数量 = 每一磁道上的 CI 数量 * 每一 CA 所包含的磁道数量
```

4．计算所需要的CA数量。计算公式如下：

```text
        所需 CA 数量 = 所需 CI 数量 / (每一 CA 中所含 CI 数量 * (1- CA 中的自由空间))
```

5．计算所需要的柱面或磁道数量，公式如下所示：

```text
        所需柱面或磁道数量 = CA 的大小 * 所需 CA 的数量
```

下面结合一个具体的实例，以便更好地说明RRDS空间大小的计算方式。假设所需计算的RRDS具有如下要求及属性：

- 该RRDS的CI大小为1KB。
- 该RRDS的CA大小为1个柱面。
- 该RRDS的逻辑记录大小为100个字节。
- 该RRDS所需逻辑记录的数量为5000个。
- 该RRDS存储在磁盘设备上，并且设备型号为3390。

根据以上步骤，计算该RRDS空间大小的完整过程如下：

```text
    每一 CI 中逻辑记录的数量 = (1024 － 1024 * 0 – 4) / (100 + 3) = 9
    所需 CI 数量 = 5000 / 9 = 556
    每一 CA 中所含 CI 数量 = 33 * 15 = 495
    所需 CA 数量 = 556 / (495 * (1-0)) = 2
    所需磁道数量 = 1 * 2 = 2
```

由此可见，该RRDS所需空间大小为2个柱面。需要注意的是，为使空间足够容下所有记录，对于以上计算过程中的除法运算结果分别处理如下：

- 计算每一CI中逻辑记录的数量时，对运算结果向下取整。
- 计算所需CI数量时，对运算结果向上取整。
- 计算所需CA数量时，对运算结果向上取整。

<a id="text00017.html_hh2-286"></a>

## 13.5　KSDS

KSDS（Key Sequenced Data Set）指索引顺序数据集。KSDS的特点就是通过索引来组织和管理数据。KSDS是5种VSAM数据集中最复杂的一种，同时也是在实际中用得最多的一种。

<a id="text00017.html_hh3-287"></a>

### 13.5.1　KSDS的结构及特征

KSDS文件属于索引文件，其逻辑记录是按照记录关键字（Record Key）的升序进行存放的，<span id="text00017.html_pg285"></span> 这一点同ISAM是类似的。不过，KSDS的存取方式与ISAM是不同的，并且KSDS具有更高的存取效率。同时，KSDS还提供了最大的存储变通性。

KSDS的结构中包含有两块内容，其中一块为索引部分的内容，另一块为数据部分的内容。例如，图13.10所示为KSDS的基本结构。

<img src="images/Image00060.jpg" style="width:100.0%" alt="image" />

图13.10　KSDS基本结构图

结构图中的IS（Indexed Set）为索引设置。而SS（Sequence Set）则为顺序设置。基于以上结构，KSDS的特征主要如下：

- 同时拥有数据部分和索引部分。
- 逻辑记录既可为定长，也可为变长。
- 可对逻辑记录进行全方位的增加、修改、删除操作。
- 访问方式可以有顺序访问和直接访问。
- 新增逻辑记录可以在原数据中的任何一个位置添加。
- 可以改变原有逻辑记录的长度，即可增加或缩短原有记录的长度。
- 可以真正删除逻辑记录，并将删除逻辑记录所占的空间收回，作为Free Space。
- 可建立次索引（Alternate Index），并以次关键字（Alternate Key）存取数据。
- 可以改变逻辑记录的RBA值。
- 能够在创建时预留Free Space。
- 能够支持Spanned Record技术。

<a id="text00017.html_hh3-288"></a>

### 13.5.2　KSDS中的Key及索引

在KSDS文件中，每条逻辑记录中的同一位置都有唯一的一个关键字（Key）。关于这个Key，需要注意以下几点：

- Key为定长数据，且位于每条逻辑记录中相同的位置。

<span id="text00017.html_pg286"></span>

- 逻辑记录根据Key值的升序排列存放在文件中。
- 每一个Key的值必须唯一，以确定逻辑记录在文件中的排序序列。
- Key的值必须按从小到大的顺序连续排列。
- 一旦Key的值被设定后，该值不可被更改。不过，可以将包含该Key值的整条逻辑记录删除。以此便同时也将该Key值删除了。

通过上一小节的KSDS基本结构图可以看到，在KSDS中主要涉及到索引部分和数据部分两块内容。在数据部分中，每一CA的大小尤其重要。

在索引部分，则主要包含两类数据，分别为IS和SS。其中SS是Sequence Set的缩写。关于SS，需要注意如下几点：

- 每一SS存放在一个CI中，并且每一SS对应于一个CA。
- SS包含所对应CA中的每一个CI的指示器及Key的相关信息。
- SS水平指向下一个SS。

IS则为Indexed Set的缩写。关于IS，需要注意如下几点：

- IS为索引部分除SS外剩下的部分。
- IS向下指向后续的IS或者指向SS。
- 只有一条IS位于最高层。

KSDS的索引部分是在对其载入数据时自动建立的。并且，索引部分的SS包含所对应CA中每条CI的一个入口。该入口为对应CI中最大的Key值。而IS则相应地包含每条SS的一个入口。图13.11反映了KSDS中的Key值对应情况。

<img src="images/Image00061.jpg" style="width:100.0%" alt="image" />

图13.11　KSDS中的Key值对应情况

图13.11中CA里的每一行代表其中的一个CI。而CI中每一个单元格代表其中的一个逻辑记录，单元格中的数值表示该逻辑记录的Key值。由此，可以看出KSDS中索引部分与数据部分是如何通过Key值对应起来的。

<span id="text00017.html_pg287"></span>

<a id="text00017.html_hh3-289"></a>

### 13.5.3　KSDS的访问方式

能对KSDS中的数据进行存取的程序设计语言通常有以下几种：

- COBOL
- ASMMBLER
- PL/1
- RPG

KSDS的访问也包含顺序访问和直接访问这两种方式。对于顺序访问方式，需要注意以下几点：

- 顺序访问通过SS中的Key值对数据进行访问。
- 访问顺序既可为升序，也可为降序。
- 当一个CA中的数据被遍历完后仍未找到所求数据时，将通过SS中的水平指针FS访问下一CA。
- 可从KSDS文件中的任何一个位置开始顺序访问。

当对KSDS中的数据记录进行直接访问时，将从KSDS的索引部分开始进行访问。对于直接访问方式，需要注意以下几点：

- 直接访问从索引部分中最高一层的IS开始访问。
- 通过索引部分层级之间的向下指针搜寻可能包含有所求记录的CA及CI。
- 检索可能包含有所求记录的整条CI，以对记录进行访问，或判断该记录不存在。

同RRDS一样，KSDS中也还存在一种所谓的跳跃顺序访问方式。该访问方式根据SS搜寻所求记录，并且搜寻顺序是按照Key值的升序进行的。

<a id="text00017.html_hh3-290"></a>

### 13.5.4　CI及CA分割技术

KSDS文件的逻辑记录必须按照Key值升序排列，当文件新增逻辑记录时，有可能会用到CI及CA的分割。

#### 1．CI的分割

下面的例子说明什么时候以及如何进行分割。不妨假设某一KSDS中的一个CA及其对应的SS内容如图13.12所示。

<img src="images/Image00062.jpg" style="width:80.0%" alt="image" />

图13.12　KSDS原始数据

<span id="text00017.html_pg288"></span>

此时，如果需要新增一个Key值为1024的逻辑记录，则根据Key值顺序，只能在CI 1中添加。并且，该逻辑记录应该添加在Key值为1019和1350的这两个逻辑记录之间。由于CI 1已没有更多的空间装下该条逻辑记录，因此将会把CI 1中的逻辑记录对等分割为两半。其中一半逻辑记录存放在该CA中空白的CI 3中。添加该记录后的KSDS内容如图13.13所示。

<img src="images/Image00063.jpg" style="width:100.0%" alt="image" />

图13.13　CI分割后KSDS的内容

#### 2．CA的分割

对KSDS新增数据时，CA中没有空白多余的CI进行CI分割了，此时将进行CA分割。例如，当在以上KSDS中再新增两个Key值分别为2107和2348的逻辑记录时，则KSDS数据部分内容将如图13.14所示。

<img src="images/Image00064.jpg" style="width:80.0%" alt="image" />

图13.14　CA分割后数据部分的内容

需要注意的是，由于此时存在两个CA，因此索引部分中相应的也有两个SS。同时，这两个<span id="text00017.html_pg289"></span> SS的上层IS中的数值也应相应地改变。因此，CA分割后，该KSDS的索引部分内容应该如图13.15所示。

<img src="images/Image00065.jpg" style="width:100.0%" alt="image" />

图13.15　CA分割后索引部分的内容

<a id="text00017.html_hh3-291"></a>

### 13.5.5　次索引技术

次索引（Alternate Index）简称为AIX。但是注意，此处的AIX同IBM的AS400下的“AIX”是不同的。次索引为逻辑记录提供次级Key，并可同主索引中的Key进行交互，以提高记录访问效率。次索引本身相当于一个特殊结构的KSDS。在这里可以与数据库中的索引对比。

例如，对于一个VSAM数据集，若其中的每条记录为一个银行用户信息。并且，主索引为用户的账号。则可建立次索引如下：

- 以用户姓名建立一个次索引。
- 以用户注册时间建立另一个次索引。

此时，若只知道用户的姓名，便可通过第一个次索引查找该用户的记录了。同时注意，次索引中的Key值不一定唯一。例如，可以有相同姓名的用户，也可以有在相同时间注册的用户。因此，次索引中不唯一的Key值将对应多条逻辑记录。大家如果有数据库基础的话，可以对比数据库中的主键跟索引键。

在每条次索引中所包含的数据信息分别如下：

- 标题信息
- 次关键字（Alternate Key）
- 一个或多个指向主数据集中逻辑记录的指针

关于次关键字，同主关键字一样，仍然为逻辑记录中固定位置上拥有固定长度的数据。对于主数据集及指向主数据集的指针，可以有以下两种情况：

- 主数据集为KSDS，指针为主关键字（Prime Key）的值。
- 主数据集为ESDS，指针为RBA的值。

<a id="text00017.html_hh3-292"></a>

### 13.5.6　计算KSDS数据部分的空间大小

首先需要说明的是，KSDS数据部分的空间大小并非整个KSDS的空间大小。KSDS中的逻辑记录既可以为定长记录也可以为变长记录。对应于这两种不同的情况，KSDS数据部分的空间大小计算方式分别如下。

#### 1．计算含定长记录的KSDS数据部分的空间大小

含定长记录的KSDS数据部分空间大小的计算同含定长记录的ESDS空间大小的计算基本类似。下面直接给出每一步骤所对应的计算公式。

<span id="text00017.html_pg290"></span>

```text
    每一 CI 中逻辑记录的数量 = (CI 的大小 － CI 的大小 * CI 自由空间比率 – 10) / 逻辑记录的大小
    所需 CI 数量 = 所需逻辑记录数量 / 每一 CI 中数据记录的数量
    每一 CA 中所含 CI 数量 = 每一磁道上的 CI 数量 * 每一 CA 所包含的磁道数量
    所需 CA 数量 = 所需 CI 数量 / (每一 CA 中所含 CI 数量 * (1- CA 中的自由空间))
    所需柱面或磁道数量 = CA 的大小 * 所需 CA 的数量
```

不过需要注意的是，在KSDS中是可以预留自由空间（Free Space）的。例如，以下为一个含有定长记录的KSDS相关要求及属性：

- 该KSDS的CI大小为4KB。
- 该KSDS的CA大小为1个柱面。
- 该KSDS的逻辑记录大小为100个字节。
- 该KSDS所需逻辑记录的数量为10 000个。
- 该KSDS的CI自由空间比率为20%，CA自由空间比率为10%。
- 该KSDS存储在磁盘设备上，并且设备型号为3390。

则根据以上计算步骤，并结合以上实际数据，计算该KSDS数据部分的空间大小如下：

```text
    每一 CI 中逻辑记录的数量 = (4096 － 4096 * 20％ – 10) / 100 = 32 /*此处对结果向下取整*/
    所需 CI 数量 = 10000 / 32 = 313          /*此处对结果向上取整*/
    每一 CA 中所含 CI 数量 = 12 * 15 = 180
    所需 CA 数量 = 313 / (180 * (1- 10%)) = 2     /*此处对结果向上取整*/
    所需柱面或磁道数量 = 1 * 2 = 2            /*最终得到空间大小为2个柱面*/
```

#### 2．计算含变长记录的KSDS数据部分的空间大小

含定长记录的KSDS数据部分空间大小的计算同RRDS以及含变长记录的ESDS的基本相似。下面直接给出每一步骤所对应的计算公式。

```text
    每一 CI 中逻辑记录的数量 = (CI 的大小 － CI 的大小 * CI 自由空间比率 – 4) / (平均逻辑记录
    的大小 + 3)
    所需 CI 数量 = 所需逻辑记录数量 / 每一 CI 中数据记录的数量
    每一 CA 中所含 CI 数量 = 每一磁道上的 CI 数量 * 每一 CA 所包含的磁道数量
    所需 CA 数量 = 所需 CI 数量 / (每一 CA 中所含 CI 数量 * (1- CA 中的自由空间))
    所需柱面或磁道数量 = CA 的大小 * 所需 CA 的数量
```

例如，以下为一个含有变长记录的KSDS相关要求及属性：

- 该KSDS的CI大小为2KB。
- 该KSDS的CA大小为10个磁道。
- 该KSDS的平均逻辑记录大小为200个字节。
- 该KSDS所需逻辑记录的数量为30 000个。
- 该KSDS的CI自由空间比率为10%，CA自由空间比率为5%。
- 该KSDS存储在磁盘设备上，并且设备型号为3390。

则根据以上计算步骤，并结合以上实际数据，计算该KSDS数据部分的空间大小如下。

```text
    每一 CI 中逻辑记录的数量 = (2048 － 2048 * 10％ – 4) / (200 + 3) = 9 /*此处对结果向
    下取整*/
    所需 CI 数量 = 30000 / 9 = 3334          /*此处对结果向上取整*/
    每一 CA 中所含 CI 数量 = 21 * 10 = 210
    所需 CA 数量 = 3334 / (210 * (1- 5%)) = 28     /*此处对结果向上取整*/
    所需柱面或磁道数量 = 10 * 28 = 280          /*最终得到空间大小为280个磁道*/
```

<span id="text00017.html_pg291"></span>

<a id="text00017.html_hh2-293"></a>

## 13.6　VRRDS

VRRDS即变长相对记录数据集（Variable-length Relative Record Data Set）。VRRDS实际上也相当于一种特殊的KSDS。对VRRDS的处理方式同RRDS比较类似。

<a id="text00017.html_hh3-294"></a>

### 13.6.1　VRRDS的结构及特征

VRRDS作为一种特殊的KSDS，其结构同KSDS基本类似。关于VRRDS的基本结构，可以参照图13.10所示的KSDS基本结构。

VRRDS的处理方式与RRDS相比，二者都是通过相对记录编号RRN(Relative Record Number）处理其中的数据的。同时，VRRDS的定义方式也同RRDS的比较类似。关于VRRDS，主要有以下特征：

- VRRDS中的逻辑记录都为变长记录。
- 每一逻辑记录都有唯一的一个RRN，并且记录按RRN的升序排列。
- VRRDS中的逻辑记录通过RRN存取和访问。
- VRRDS中没有Slot，这一点和RRDS是不同的。
- VRRDS中存在索引部分。
- 在创建VRRDS时可以预留自由空间（Free Space）。
- 定义VRRDS同定义RRDS基本类似。不过定义VRRDS时指明的平均记录长度和最大记录长度不能相等。

<a id="text00017.html_hh3-295"></a>

### 13.6.2　计算VRRDS数据部分的空间大小

关于VRRDS数据部分空间大小的计算同前面所讲解的KSDS数据部分空间大小的计算类似。下面直接给出每步对应的计算公式。

```text
    每一 CI 中逻辑记录的数量 = (CI 的大小 － CI 的大小 * CI 自由空间比率 – 4) / (平均逻辑记录
    的大小 + 3)
    所需 CI 数量 = 所需逻辑记录数量 / 每一 CI 中数据记录的数量
    每一 CA 中所含 CI 数量 = 每一磁道上的 CI 数量 * 每一 CA 所包含的磁道数量
    所需 CA 数量 = 所需 CI 数量 / (每一 CA 中所含 CI 数量 * (1- CA 中的自由空间))
    所需柱面或磁道数量 = CA 的大小 * 所需 CA 的数量
```

假设某一VRRDS具有以下相关要求及属性：

- 该VRRDS的CI大小为4KB。
- 该VRRDS的CA大小为5个磁道。
- 该VRRDS的平均逻辑记录大小为100个字节。
- 该VRRDS所需逻辑记录的数量为10 000个。
- 该VRRDS的CI自由空间比率为10%，CA自由空间比率也为10%。
- 该VRRDS存储在磁盘设备上，并且设备型号为3390。

则对于该VRRDS数据部分的空间大小计算如下：

```text
    每一 CI 中逻辑记录的数量 = (4096 － 4096 * 10％ – 10) / 100 = 36   /*此处对结果向
    下取整*/
    所需 CI 数量 = 10000 / 36 = 278          /*此处对结果向上取整*/
    每一 CA 中所含 CI 数量 = 12 * 5 = 60
    所需 CA 数量 = 278 / (60 * (1- 10%)) = 6      /*此处对结果向上取整*/
    所需柱面或磁道数量 = 5 * 6 = 30           /*最终得到空间大小为30个磁道*/
```

<span id="text00017.html_pg292"></span>

<a id="text00017.html_hh2-296"></a>

## 13.7　VSAM文件及其空间计算总结

上面我们详细地讲解了5种类别的VASM文件，这5种文件分别为LDS、ESDS、RPDS、KSDS和VRRDS文件。

现将以上这5种VSAM文件综合起来进行一个总结。这5类VSAM文件各自的特点及属性如表13.3所示。

**表13.3　VSAM文件性质对照总结表**

|  |  |  |  |  |
|----|----|----|----|----|
| **LDS** | **ESDS** | **RRDS** | **KSDS** | **VRRDS** |
| 仅含数据部分 | 仅含数据部分 | 仅含数据部分 | 包含数据部分及逻辑部分 | 包含数据部分及逻辑部分 |
| 由程序划分逻辑记录 | 定长或变长逻辑记录或Spanned Record | 定长逻辑记录 | 定长或变长逻辑记录或Spanned Record | 变长逻辑记录 |
| 通常通过载入备份数据，不临时新增数据 | 只能在原数据末尾新增数据 | 只能在空的Slot中新增数据 | 可在任意位置新增数据 | 在空白区域新增数据 |
| 通常数据不用于修改 | 可改变逻辑记录的内容，但不可改变其长度 | 可改变逻辑记录的内容，但不可改变其长度 | 可改变逻辑记录的内容及长度 | 可改变逻辑记录的内容，但不可改变其长度 |
| 通常数据直接进行整体移除 | 无法真正删除逻辑记录，但可在逻辑上删除 | 可以真正删除逻辑记录，并将所占Slot置空 | 可以真正删除逻辑记录，并将所占空间收回 | 可以真正删除逻辑记录，并将所占空间置空 |
| 通常不用于数据访问 | 可顺序访问或直接访问。直接访问根据RBA进行 | 可顺序访问或直接访问。直接访问根据RRN进行 | 可顺序访问或直接访问。直接访问根据Key进行 | 可顺序访问或直接访问。直接访问根据RRN进行 |
| 通常不考虑Free Space | 不可预留Free Space | 不可预留Free Space | 可以预留Free Space | 可以预留Free Space |
| 不可建立次索引 | 可以建立次索引 | 不可建立次索引 | 可以建立次索引 | 不可建立次索引 |
| 通常不考虑CI与CA分割 | 不可进行CI与CA分割 | 不可进行CI与CA分割 | 可以进行CI与CA分割 | 不可进行CI与CA分割 |
| 通常不考虑RBA值 | 不可改变RBA值 | 不可改变RBA值 | 可以改变RBA值 | 不可改变RBA值 |
| 没有控制信息RDF及CIDF | 定长记录时含2个RDF；变长记录时RDF与记录个数一致。含一个CIDF | RDF与Slot个数一致，用于表明Slot状态是否为空。含一个CIDF | 定长记录时含2个RDF；变长记录时RDF与记录个数一致。含一个CIDF | RDF与记录个数一致。含一个CIDF |

<span id="text00017.html_pg293"></span>

通过表13.3我们可以对5种文件有个整体的总结，方便大家掌握。总体上，对于VSAM文件空间大小的计算都是针对其数据部分进行的。这一点对于包含有索引部分的KSDS与VRRDS尤其需要注意。下面对其整体计算步骤及相关公式进行归纳，归纳内容如表13.4所示。

**表13.4　VSAM文件空间大小计算归纳表**

<img src="images/Image00066.jpg" style="width:100.0%" alt="image" />

<a id="text00017.html_hh2-297"></a>

## 13.8　通过COBOL操作VSAM文件

上面我们学习了VSAM文件的基本知识，下面我们就开始讲解COBOL程序对VSAM的操作。

<a id="text00017.html_hh3-298"></a>

### 13.8.1　在程序中指定VSAM文件

在COBOL中，在对VSAM文件进行处理之前，需要在环境部和数据部中对其进行指定。例如，以下为在COBOL程序中指定VSAM文件的一段代码：

```cobol
    IDENTIFICATION  DIVISION.
    PROGRAM-ID.  VSAM-PROCESS.
    AUTHOR.       XXX.
    *
    ENVIRONMENT  DIVISION.
    INPUT-OUTPUT  SECTION.
    FILE-CONTROL.
         SELECT  KS-FILE  ASSIGN  TO  VKSDS
                   ORGANIZATION    IS   INDEXED
                   ACCESS  MODE   IS   DYNAMIC
                   RECORD  KEY    IS   TEST-KEY
                   FILE    STATUS   IS   TEST-STAT.
    *
     DATA  DIVISION.
     FILE  SECTION.
     FD  KS-FILE
        LABEL  RECORD  IS  STANDARD
        DATA   RECORD  IS  KSRCD.
        COPY   KSRCD.
     …
    *
     PROCEDURE  DIVISION.
           …
     STOP  RUN.
```

<span id="text00017.html_pg294"></span>

该VSAM文件的系统名为VKSDS，与JCL当中的DD名对应，在本程序中的名称为KS-FILE。在环境部中对KS-FILE文件指定的各项参数属性如下：

- ORGANIZATION。用于指定VSAM文件的逻辑结构。通常可以为SEQUENTIAL或INDEXED（索引读取），默认时为SEQUENTIAL（顺序读取）。
- ACCESS MODE。用于指定对该VSAM文件的访问模式。通常可以为SEQUENTIAL、RANDOM或DYNAMIC. SEQUENTIAL对应顺序访问方式；RANDOM对应随机访问方式；DYNAMIC则为动态访问方式。
- RECORD KEY。用于指定Key在程序中的变量名。
- FILE STATUS。用于反映VSAM文件被读取或写入的状态。
- 对于VSAM文件在数据部中的指定，则需要注意以下几点：
- 通过LABEL RECORD IS（ARE）STANDARD指明该VSAM文件是否含有标号（label）。
- 通过DATA RECORD IS（ARE）定义该VSAM文件中逻辑记录在程序中的名称。

<a id="text00017.html_hh3-299"></a>

### 13.8.2　实现对VSAM文件的操作

对VSAM文件的处理一般分为打开、读取、处理、写入、关闭几个部分。打开和关闭文件是通过OPEN和CLOSE命令进行的。如：

```cobol
    …
     PROCEDURE  DIVISION.
            OPEN  INPUT     KS-FILE01, KS-FILE02
                    I-O      RR-FILE
                    OUTPUT   ES-FILE.
             …
            CLOSE  KS-FILE01, KS-FILE02, RR-FILE, ES-FILE.
              STOP  RUN.
```

当对VSAM文件中的数据进行读取（使用OPEN命令）时，通常有3种读取方式。这3种方式分别对应于VSAM文件环境部ACCESS MODE中的定义，分别如下：

- 顺序读取方式（Sequential Access）
- 随机读取方式（Random Access）
- 动态读取方式（Dynamic Access）

其中第三种方式为前两种方式的综合，因此关键在于前两种方式。对于顺序读取方式，相应代码通常如下。这里NEXT一般可以省略：

<span id="text00017.html_pg295"></span>

```cobol
    READ  KS-FILE01  NEXT  RECORD
                    AT  END  GO TO 100-TEST-END
    END-READ.
```

对于随机读取方式，相应代码通常如下：

```cobol
    READ  KS-FILE02  KEY  IS  TEST-RCD-KEY
                    INVALID  KEY  GO TO 200-TEST-ABEND
    END-READ.
```

一般通过WRITE命令或REWRITE命令对VSAM文件中的数据进行写入或改写。需要注意的是，WRITE命令可用于以OUTPUT或I-O模式打开的VSAM文件。而REWRITE命令则只能用于以I-O模式打开的VSAM文件。同时，所写入或改写的名称应该为记录名，而并不是文件名。相关代码分别如下：

```cobol
    WRITE  KS01-RCD  FROM  TEST-RCD01.
    …
    REWRITE  RR-RCD  FROM  TEST-RCD02.
```

对于以上两条语句，也都可以在其后加上INVALID KEY从句。该从句用以指明当写入或改写失败时进行何种处理。

当需要对VSAM文件中的记录进行删除时，使用DELETE命令。使用DELETE命令删除VSAM文件中记录的相应代码如下：

```cobol
    DELETE  KS-FILE01  RECORD
             INVALID  KEY  DISPLAY  'DELETE FAILED'.
```

当所处理的VSAM文件为索引文件时（如KSDS），在COBOL中还可提供指针定位的功能。提供指针定位功能的相应代码如下：

```cobol
    START  KS-FILE02   KEY  <  TEST-VALUE
                         INVALID  KEY
                         DISPLAY  'NO  SUCH  RECORD'.
```

一般COBOL程序分为两大类，分别为在线（ONLINE）与批次处理（BATCH），关于这两种方式下VSAM文件的处理特点分别如下：

- ONLINE方式。此时VSAM文件不用在COBOL程序中进行打开和关闭。所用到的文件将在CICS下打开。同时，该方式下可以实现多终端对文件进行操作，而不必等待用户或资源。关于此处提到的CICS，将在后面章节中进行详细讲解。
- BATCH方式。VSAM文件必须在COBOL程序中进行打开和关闭。同时，每次只能有一个作业可以对该文件进行操作。其余作业需要等到该作业结束后，才可对其所占用的VSAM文件进行操作。

<a id="text00017.html_hh2-300"></a>

## 13.9　小结

本章主要讲解了VSAM文件的概念及相关特性。VSAM文件其实就是VSAM数据集，VSAM数据集根据其数据组织结构通常共分为5种类型。这5种类型的VSAM数据集分别为LDS、ESDS、<span id="text00017.html_pg296"></span> RRDS、KSDS以及VRRDS。

首先，介绍了VSAM的基本概念。关于VSAM的基本概念，首先介绍了分类，然后介绍了VSAM数据集CI、CA以及RBA的概念。

其次，分别对5类VSAM文件进行了详细讲解。主要讲解了各类VSAM文件的结构与特征、数据部分空间大小的计算方式、各类文件中数据的访问方式，以及Spanned Record技术、CI及CA分割技术、次索引技术各自的特点及适用范围。

然后，用两张表总结了各类VASM文件的性质以及VSAM空间大小的计算。最后，讲解了COBOL程序如何调用VSAM文件，对于VSAM文件的数据如何进行读取、写入、改写、删除；以及对含有索引部分的VSAM文件如何实现指针定位功能。

<a id="text00017.html_hh3-301"></a>

### 习题

1\. VSAM空间的大小应该如何计算？

2\. COBOL程序在调用VSAM文件的时候需要注意哪些方面？

</div>

<span id="text00018.html"></span>

<a id="text00018.html_chapter"></a>

<div class="chapter">

# 第14章　开发小型银行账户管理信息系统

本章主要介绍如何使用COBOL以及CICS实际开发出一个模拟的小型银行账户管理信息系统。该MIS系统共分为5个功能模块，这5个模块分别为主菜单模块和对账户的增、删、改、查功能模块。下面根据不同的模块分别予以介绍。

<a id="text00018.html_hh2-302"></a>

## 14.1　主菜单模块

我们都知道，ONLine程序的主菜单界面是通过CICS中的MAP绘制的。用户可在该界面上选择执行增、删、改、查操作中的某一项。同时，该界面中倒数第二行MESSAGE LINE也会根据用户的输入产生相应的提示信息输出。主菜单模块的界面如图14.1所示。

<img src="images/Image00067.jpg" style="width:90.0%" alt="image" />

图14.1　主菜单模块界面

需要注意的是，其他各个功能模块也都是有界面的，且界面实际上都为CICS中的MAP。在后面的讲解中，不会特意对此另外说明。

在以上界面中，下画线部分为用户输入区域，用以选择执行不同的功能。MESSAGE LINE部分则为系统的信息输出区域。本模块中系统可输出的提示信息有以下几条：

- 提示信息1． INVALID KEY PRESSED（表示用户按了非法的按键）。
- 提示信息2。INVALID OPTION SELECTED（表示用户输入了非法的功能选项）。

<span id="text00018.html_pg298"></span>

- 提示信息3。INPUT DATA REQUIRED（表示用户输入数据为空）。
- 提示信息4. PROCESSING ERROR（表示系统在处理过程中发生错误）。
- 提示信息5。MAIN SESSION ENDED（表示退出系统）。

在实际软件项目中，通常是需要按照严格的开发流程进行的。开发流程依次为项目计划、需求分析、可行性分析、概要设计、详细设计、编码、测试、维护等。并且，在每一个具体环节中都需要提供相应的文档，以方便以后的维护。这里作为基础教程，仅简单地给出任务要求以及相应的代码。其中主菜单模块的任务要求涵盖以下几个部分：

1．显示界面，并允许用户在界面上输入数据。

2．根据用户在输入数据前后所按的不同功能键，分别做出如下处理：

- Enter按键，执行步骤3。
- Pause/Break按键，在新页面首行输出提示信息5，同时退出该系统。
- 其他按键，输出提示信息1，重新执行步骤2。

3．根据用户的输入数据，分别做出如下处理：

- 输入数据为空或者为空格，则输出提示信息3，返回执行步骤2。
- 输入数据非法，则输出提示信息2，返回执行步骤2。
- 输入数据合法，执行步骤4。

4．根据用户输入的合法数据，分别做出如下处理：

- 输入数据为“A”，执行添加账户功能模块。
- 输入数据为“D”，执行删除账户功能模块。
- 输入数据为“M”，执行修改账户功能模块。
- 输入数据为“I”，执行查询账户功能模块。

5．如果在处理过程中遇到任何异常，则输出提示信息4，同时退出该系统。

不妨设该模块所用到的各项资源名称分别如下：

- 交易名称，BAMM。
- 程序名称，BAMSMM。
- 界面所对应的MAP名称，BAMAPMM。
- MAP所在的MAPSET名称，BAMPSMM。

同时，假设符号MAP中的各变量如下：

- SELECT-M，对应“SELECT FUNCTION\_”中的下画线。
- DISPL-M，对应系统信息输出部分。

则实现该模块所有功能的完整程序代码如下：

```cobol
    IDENTIFICATION DIVISION.
     PROGRAM-ID BAMSMM.
     ENVIRONMENT DIVISION.
     DATA DIVISION.
     WORKING-STORAGE SECTION.
     01 COMSTART.
         05 STATUS-I  PIC X VALUE 'N'.
     01 ERR-CODE    PIC S9(8) COMP.
     01 MSG1          PIC X(44) VALUE SPACES.
     01 OUT1          PIC X(79) VALUE SPACES.
     COPY DFHAID.
     COPY BAMPSMM.
     LINKAGE SECTION.
     01 DFHCOMMAREA.
          05 STATUS-C    PIC X.
     PROCEDURE DIVISION.
    *** 当任务第一次执行时，直接输出 MAP 界面，并 RETURN 到自身 ***
           IF EIBCALEN = 0 THEN
                MOVE LOW-VALUES TO BAMAPMMO
                EXEC CICS SEND MAP('BAMAPMM')
                                  MAPSET('BAMPSMM')
                                  CURSOR(1337)
                                  ERASE
                                  FREEKB
                                  END-EXEC
                EXEC CICS RETURN TRANSID('BAMM')
                                    COMMAREA(COMSTART)
                                    LENGTH(1)
                                    END-EXEC.
    *** 当用户按 Pause/Break 键时，输出相应提示信息，并退出该 MIS 系统 ***
           IF EIBAID = DFHCLEAR THEN
              MOVE ' MAIN SESSION ENDED ' TO OUT1
              EXEC CICS SEND FROM(OUT1)
                               LENGTH(79)
                               ERASE
                               END-EXEC
              EXEC CICS RETURN END-EXEC.
    *** 当用户按 Enter 键时，接受用户输入的数据，同时进行异常处理 ***
           IF EIBAID = DFHENTER THEN
                   EXEC CICS RECEIVE MAP('BAMAPMM')
                                        MAPSET('BAMPSMM')
                                        RESP(ERR-CODE)
                                        END-EXEC
                   IF ERR-CODE NOT EQUAL DFHRESP(NORMAL)
                   MOVE ' PROCESSING ERROR ' TO OUT1
                   EXEC CICS SEND FROM(OUT1)
                                     LENGTH(79)
                                     ERASE
                                     END-EXEC
                   EXEC CICS RETURN END-EXEC
                   END-IF
    *** 判断用户输入的数据，并根据判断结果进行不同的处理 ***
            MOVE LOW-VALUES TO MSG1
            EVALUATE TRUE
             WHEN  SELEC-MI  IS EQUAL TO SPACES OR
                                    SELEC-ML  IS EQUAL TO ZERO
                MOVE 'INPUT DATA REQUIRED' TO MSG1
             WHEN SELEC-MI = 'A'
                EXEC CICS XCTL PROGRAM('BAMSAF')
                                 END-EXEC
             WHEN SELEC-MI = 'D'
                EXEC CICS XCTL PROGRAM('BAMSDF')
                                 END-EXEC
             WHEN SELEC-MI = 'M'
                EXEC CICS XCTL PROGRAM('BAMSMF')
                                 END-EXEC
             WHEN SELEC-MI = 'I'
                EXEC CICS XCTL PROGRAM('BAMSMF')
                                 END-EXEC
             WHEN OTHER
               MOVE ' INVALID OPTION SELECTED ' TO MSG1
           END-EVALUATE
    *** 当用户按除 Pause/Break 和 Enter 之外的键时进行相应处理 ***
          ELSE
              MOVE 'INVALID KEY PRESSED' TO MSG1
          END-IF
    *** 输出界面，并 RETURN 到自身 ***
              MOVE LOW-VALUES TO BAMAPMMO
              MOVE MSG1  TO  DISPL-MO
              EXEC CICS SEND MAP('BAMAPMM')
                                MAPSET('BAMPSMM')
                                CURSOR(1337)
                                ERASE
                                FREEKB
                                END-EXEC
              EXEC CICS RETURN TRANSID('BAMM')
                                  COMMAREA(COMSTART)
                                  LENGTH(1)
                                  END-EXEC.
                   GOBACK.
```

<span id="text00018.html_pg300"></span>

最后需要注意的是，当用户输入“M”和“I”时将调用同一个程序。该程序对应修改账户功能模块。原因在于查询账户功能模块实际上是通过修改账户功能模块所调用的。当在修改账户功能模块中输入账号的部分信息时，将进行模糊查找，并调用查询账户功能模块。其实我们实现的这个查询账户功能可以跟其他的系统查询功能进行比较。

<a id="text00018.html_hh2-303"></a>

## 14.2　添加账户功能模块

在添加账户功能模块的界面上，用户可以输入要添加的账户号和姓名。同时，用户也可确定或撤销所要添加的账户。此外，用户还可在该界面上连续添加多个账户或者选择返回主菜单。添<span id="text00018.html_pg301"></span> 加账户功能模块的界面如图14.2所示。

<img src="images/Image00068.jpg" style="width:80.0%" alt="image" />

图14.2　添加账户功能模块界面

在添加账户功能模块中，系统可输出的提示信息有以下几条：

- 提示信息1，INVALID KEY PRESSED（表示用户按了非法的键）。
- 提示信息2，INPUT DATA REQUIRED（表示用户输入数据为空）。
- 提示信息3，ACCOUNT NUMBER NOT NUMERIC（表示输入的账号不全为数字）。
- 提示信息4，ACCOUNT ALREADY EXISTS（表示添加的账户已经存在）。
- 提示信息5，ACCOUNT ADDED TO FILE（表示将账户成功添加到数据文件中）。
- 提示信息6，UPDATE PROCESS CANCELED（表示用户撤销了添加账户操作）。
- 提示信息7，ENTER “Y” OR “N”（要求用户输入确认或撤销信息）。
- 提示信息8，PROCESSING ERROR（表示系统在处理过程中发生错误）。
- 提示信息9，ADD SESSION ENDED（表示退出系统）。

添加账户功能模块的任务要求如下：

1．显示界面，允许用户输入账号和姓名信息。但“PROCEED WITH UPDATE (Y/N)？\_”以及“PF9=NEXT”不显示，且下画线位置不允许输入。

2．根据用户在输入数据前后所按的不同功能键，分别做出如下处理：

- Enter键，执行步骤3。
- Pause/Break键，在新页面首行输出提示信息9，同时退出该系统。
- PA2（F2）键，返回主菜单。
- 其他按键，输出提示信息1，重新执行步骤2。

3．根据用户输入的账号和姓名信息，分别做出如下处理：

- 如果没有输入或输入的为空格，则输出提示信息2。同时将光标定位到账号信息输入首位，并返回执行步骤2。
- 如果输入的账号不全为数字，则输出提示信息3。同时账号信息高亮显示，不允许输入，再返回执行步骤2。
- 判断账号信息，如果在数据文件中存在该账号，则输出提示信息4。同时将账号和姓名信息都高亮显示，不允许输入，再返回执行步骤2。
- 如果数据文件中不存在该账号，则执行步骤4。

<span id="text00018.html_pg302"></span>

4．重新输出界面。此时将“PROCEED WITH UPDATE (Y/N)？\_”高亮显示，并在下画线处允许输入。同时账号和姓名部分不允许输入。

5．根据用户在输入数据前后所按的不同功能键，分别做出如下处理：

- Enter键，执行步骤6。
- Pause/Break键，在新页面首行输出提示信息9，同时退出该系统。
- PA2（F2）键，返回主菜单。
- 其他按键，输出提示信息1，重新执行步骤5。

6．根据用户输入的确认或撤销信息，分别做出如下处理：

- 如果没有输入或输入的为空格，则输出提示信息2，返回执行步骤5。
- 如果输入的为“Y”，则将账户信息写入数据文件中，输出提示信息5，执行步骤7。
- 如果输入的为“N”，则输出提示信息6，执行步骤7。
- 如果输入的为其他字符，则输出提示信息7，返回执行步骤5。

7．高亮显示“PF9=NEXT”，同时不显示“ENTER”。此时用户按下快捷键F9，则返回执行步骤1；若按其他按键，包括Enter键，则输出提示信息1，返回执行步骤4。

8．如果在处理过程中遇到任何异常，则输出提示信息4，同时退出该系统。

其中本系统中用于存放数据的文件为VSAM文件，该文件的属性及每条记录所包含的数据项如下：

- 文件类型，KSDS。
- 逻辑记录长度，60。
- 主关键字，ACCOUNT NUMBER + ACCOUNT SBA CODE。
- 次关键字，CLIENT NAME。
- ACCOUNT NUMBER数据项，10字节，数字类型。
- ACCOUNT SBA CODE数据项，3字节，数字类型，内容全0，用于分割账号和姓名。
- CLIENT NAME数据项，20字节，字符类型。
- NOT USED数据项，27字节，字符类型，内容为空。

设该模块所用到的其他各项资源名称分别如下：

- 交易名称，BAAF。
- 程序名称，BAMSAF。
- 界面所对应的MAP名称，BAMAPAF。
- MAP所在的MAPSET名称，BAMPSAF。

假设本模块中符号MAP里的各变量如下：

- ACC-N2，对应账号信息部分。
- CLI-N2，对应姓名信息部分。
- PROCE-2，对应“PROCEED WITH UPDATE (Y/N)?”字段。
- UPDATE-2，对应“PROCEED WITH UPDATE (Y/N)? \_”中的下画线。
- NEXT-2，对应“PF9=NEXT”字段。
- ENTER-2，对应“ENTER”字段。
- DISPL-2，对应系统信息输出部分。

<span id="text00018.html_pg303"></span>

则实现该模块所有功能的完整程序代码如下：

```cobol
     IDENTIFICATION DIVISION.
     PROGRAM-ID BAMSAF.
     ENVIRONMENT DIVISION.
     DATA DIVISION.
     WORKING-STORAGE SECTION.
     01 COMSTART.
        05 STATUS-I   PIC X VALUE 'F'.
        05 ACCOUN-I  PIC X(10) VALUE SPACES.
        05 CLIENT-I    PIC X(20) VALUE SPACES.
     01 DATA-FILED.
        05 S-ACCNO   PIC 9(10) VALUE ZERO.
        05 S-SBA      PIC 9(3)  VALUE ZERO.
        05 S-CNAME   PIC X(20) VALUE SPACES.
        05 S-NOTUSE  PIC X(27) VALUE SPACES.
     01 REC-FILED.
        05 R-ACCNO   PIC 9(10) VALUE ZERO.
        05 R-SBA      PIC 9(3)  VALUE ZERO.
        05 R-CNAME   PIC X(20) VALUE SPACES.
        05 R-NOTUSE  PIC X(27) VALUE SPACES.
     01 RECL          PIC 9(2) COMP VALUE 60.
     01 RECKEY       PIC X(13).
     01 ERR-CODE      PIC S9(8) COMP.
     01 MSG2          PIC X(79) VALUE SPACES.
     01 OUT2          PIC X(79) VALUE SPACES.
     COPY DFHAID.
     COPY BAMPSAF.
     COPY DFHBMSCA.
     LINKAGE SECTION.
     01 DFHCOMMAREA.
        05 STATUS-C  PIC X.
        05 ACCOUN-C  PIC X(10).
        05 CLIENT-C    PIC X(20).
     PROCEDURE DIVISION.
    *** 当任务第一次执行时，直接输出 MAP 界面，并 RETURN 到自身 ***
        IF EIBCALEN = 0 THEN
              MOVE 'F' TO STATUS-I
              MOVE LOW-VALUES TO BAMAPAFO
              PERFORM PROCESS-SETMAP1
              EXEC CICS SEND MAP('BAMAPAF')
                               MAPSET('BAMPSAF')
                               CURSOR(593)
                               ERASE
                               FREEKB
                               END-EXEC
              EXEC CICS RETURN TRANSID('BAAF')
                                  COMMAREA(COMSTART)
                                  LENGTH(31)
                                  END-EXEC.
    *** 当用户按 Pause/Break 键时，输出相应提示信息，并退出该 MIS 系统 ***
              IF EIBAID = DFHCLEAR THEN
                  MOVE 'ADD SESSION ENDED' TO OUT2
                  EXEC CICS SEND FROM(OUT2)
                                   LENGTH(79)
                                   ERASE
                                   END-EXEC
                  EXEC CICS RETURN END-EXEC.
    *** 当用户按 F2 键时，返回主菜单 ***
    IF EIBAID = DFHPF2
                  EXEC CICS XCTL PROGRAM('BAMSMM')
                                END-EXEC.
    *** 当程序处于由用户输入新增账户的状态时所做的处理 ***
              IF STATUS-C = 'F'
                  MOVE LOW-VALUES TO BAMAPAFO
                  PERFORM PROCESS-SETMAP1
                  IF EIBAID = DFHENTER
                       EXEC CICS RECEIVE MAP('MAMAPAF')
                                        MAPSET('MAMPSAF')
                                        RESP(ERR-CODE)
                                        END-EXEC
                       IF ERR-CODE NOT EQUAL DFHRESP(NORMAL)
                           MOVE ‘ PROCESSING ERROR ’ TO OUT2
                           EXEC CICS SEND FROM(OUT2)
                                          LENGTH(79)
                                          ERASE
                                          END-EXEC
                           EXEC CICS RETURN END-EXEC
                       END-IF
                       IF ACC-N2I IS EQUAL TO SPACES OR /*当输入数据为空或空格时进行的处理*/
                                       CLI-N2I IS EQUAL TO SPACES OR
                                       ACC-N2L IS EQUAL TO ZERO OR
                                       CLI-N2L IS EQUAL TO ZERO
                          MOVE 'INPUT DATA REQUIRED' TO MSG2
                       ELSE IF ACC-N2I IS NOT NUMERIC /*当输入账号不全为数字时进行的处理*/
                          MOVE ' ACCOUNT NUMBER NOT NUMERIC' TO MSG2
                          MOVE DFHBMBRY TO ACC-N2A
                          MOVE DFHBMBRY TO CLI-N2A
                       ELSE                         /*当输入数据合法时进行的处理*/
                          MOVE ACC-N2I TO S-ACCNO
                          MOVE CLI-N2I TO S-CNAME
                          STRING S-ACCNO S-SBA    /*查找文件中是否已存在所要添加的账户*/
                              DELIMITED  BY  SIZE INTO RECKEY
                          EXEC CICS READ FILE('BAMSFKS') /*查找数据文件中是否存在所输入的账户*/
                                           INTO(REC-FILED)
                                           RIDFLD(RECKEY)
                                           KEYLENGTH(13)
                                           LENGTH(RECL)
                                           RESP(ERR-CODE)
                                           END-EXEC
                          IF R-ACCNO = S-ACCNO     /*当文件中存在相应账户时进行的处理*/
                                MOVE 'ACCOUNT ALREADY EXISTS' TO MSG2
                          ELSE IF               /*当文件中不存在相应账户时进行的处理*/
                                ERR-CODE EQUAL DFHRESP(NOTFND)
                                PERFORM PROCESS-SETMAP2
                                EXEC CICS SEND MAP('BAMAPAF')
                                               MAPSET('BAMPSAF')
                                               CURSOR(1587)
                                               ERASE
                                               FREEKB
                                               END-EXEC
                                MOVE 'S' TO STATUS-I       /*转入确认/撤销操作的状态*/
                                MOVE ACC-N2I TO ACCOUN-I
                                MOVE CLI-N2I TO CLIENT-I
                                EXEC CICS RETURN TRANSID('BAAF')
                                                    COMMAREA(COMSTART)
                                                    LENGTH(31)
                                                    END-EXEC
                                END-IF                 /*结束文件中不存在相应账户时的处理*/
                          END-IF                       /*结束输入数据非空时的处理*/
                             END-IF                    /*结束对输入数据进行判断的处理*/
                       END-IF                          /*结束用户按 Enter 键时的处理*/
                  ELSE                                 /*当用户按无效键时进行的处理*/
                       MOVE 'INVALID KEY PRESSED' TO MSG2
                  END-IF
                  MOVE MSG2 TO DISPL-2O                /*输出以上处理完成后的界面信息*/
                  EXEC CICS SEND MAP('BAMAPAF')
                                 MAPSET('BAMPSAF')
                                 CURSOR(593)
                                 ERASE
                                 FREEKB
                                 END-EXEC
              END-IF.
    *** 当程序处于由用户确认/撤销操作状态时所做的操作 ***
              IF STATUS-C = 'S'
                  PERFORM PROCESS-SETMAP2
                  MOVE 'S' TO STATUS-I
                  IF EIBAID = DFHENTER
                       EXEC CICS RECEIVE MAP('BAMAPAF')
                                         MAPSET('BAMPSAF')
                                         RESP(ERR-CODE)
                                         END-EXEC
                       IF ERR-CODE NOT EQUAL DFHRESP(NORMAL)
                           MOVE ‘ PROCESSING ERROR ’ TO OUT2
                           EXEC CICS SEND FROM(OUT2)
                                          LENGTH(79)
                                          ERASE
                                          END-EXEC
                           EXEC CICS RETURN END-EXEC
                       END-IF
                       PERFORM PROCESS-SETMAP2
                       EVALUATE TRUE
                         WHEN UPDATE-2I IS EQUAL TO SPACES OR
                                          UPDATE-2L  IS  EQUAL TO ZERO
                           MOVE 'INPUT DATA REQUIRED' TO MSG2
                         WHEN UPDATE-2I = 'Y'                /*用户确认添加账户操作*/
                           MOVE ACCOUN-C  TO S-ACCNO
                           MOVE CLIENT-C    TO S-CNAME
                           STRING S-ACCNO S-SBA
                               DELIMITED BY SIZE INTO RECKEY
                           EXEC CICS WRITE FROM(DATA-FILED)/*将输入的账户信息添加到数据文件中*/
                                            FILE('BAMSFKS')
                                            RIDFLD(RECKEY)
                                            LENGTH(RECL)
                                            KEYLENGTH(13)
                                            END-EXEC
                           MOVE 'ACCOUNT ADDED TO FILE' TO MSG2
                           PERFORM PROCESS-SETMAP3
                           MOVE 'T' TO STATUS-I         /*转入添加下一个账户的状态*/
                         WHEN UPDATE-2I = 'N'           /*用户撤销添加账户操作*/
                           MOVE 'UPDATE PROCESS CANCELED' TO MSG2
                           PERFORM PROCESS-SETMAP3
                           MOVE 'T' TO STATUS-I         /*转入添加下一个账户的状态*/
                         WHEN OTHER
                           MOVE 'ENTER "Y" OR "N" ' TO MSG2
                       END-EVALUATE
                  ELSE   MOVE 'INVALID KEY PRESSED' TO MSG2
                  END-IF
                  MOVE ACCOUN-C TO ACCOUN-I
                  MOVE CLIENT-C TO CLIENT-I
                  MOVE ACCOUN-C TO ACC-N2O
                  MOVE CLIENT-C TO CLI-N2O
                  MOVE MSG2 TO DISPL-2O
                  EXEC CICS SEND MAP('BAMAPAF')
                                 MAPSET('BAMPSAF')
                                 CURSOR(1587)
                                 ERASE
                                 FREEKB
                                 END-EXEC
              END-IF.
    *** 当程序处于由用户选择添加下一个账户状态时所做的操作 ***
              IF STATUS-C = 'T'
                  PERFORM PROCESS-SETMAP3
                  IF EIBAID = DFHPF9
                      MOVE  'F' TO STATUS-I             /*转入由用户输入新增账户的状态*/
                      PERFORM PROCESS-SETMAP1
                      EXEC CICS SEND MAP('BAMAPAF')
                                     MAPSET('BAMPSAF')
                                     CURSOR(593)
                                     ERASE
                                     FREEKB
                                     END-EXEC
                  ELSE
                      MOVE 'S' TO STATUS-I             /*转入由用户确认/撤销操作的状态*/
                      MOVE 'INVALID KEY PRESSED' TO DISPL-2O
                      MOVE ACCOUN-C TO ACCOUN-I
                      MOVE CLIENT-C TO CLIENT-I
                      PERFORM PROCESS-SETMAP2
                      EXEC CICS SEND MAP('BAMAPAF')
                                     MAPSET('BAMPSAF')
                                     CURSOR(1587)
                                     ERASE
                                     FREEKB
                                     END-EXEC
                  END-IF
              END-IF.
    *** 各种状态操作结束后，RETURN 到自身 ***
              EXEC CICS RETURN TRANSID('BAAF')
                               COMMAREA(COMSTART)
                               LENGTH(31)
                               END-EXEC.
                    GOBACK.
    *** 进行各项关于 MAP 变量输出属性的设置 ***
     PROCESS-SETMAP1.
            MOVE DFHBMDAR TO PROCE-2A
            MOVE DFHBMDAR TO NEXT-2A
            MOVE DFHBMPRO TO UPDATE-2A
            MOVE DFHBMDAR TO UPDATE-2A
            MOVE DFHBMUNP TO ACC-N2A
            MOVE DFHBMUNP TO CLI-N2A
    MOVE DFHBMPRO TO ENTER-2A.
     PROCESS-SETMAP2.
            MOVE DFHBMBRY TO PROCE-2A
            MOVE DFHBMPRO TO ACC-N2A
            MOVE DFHBMPRO TO CLI-N2A
            MOVE DFHBMPNL TO UPDATE-2A
            MOVE DFHBMUNP TO UPDATE-2A
            MOVE DFHBMDAR TO NEXT-2A
            MOVE DFHBMPRO TO ENTER-2A.
     PROCESS-SETMAP3.
            PERFORM PROCESS-SETMAP2
            MOVE DFHBMDAR TO ENTER-2A
            MOVE DFHBMBRY TO NEXT-2A.


```

<span id="text00018.html_pg308"></span>

<a id="text00018.html_hh2-304"></a>

## 14.3　删除账户功能模块

在删除账户功能模块的界面上，用户可以通过输入所要删除的账户号来删除账户。系统会根据所输入的账号将相应的账户姓名显示出来。用户同样可确认或撤销删除操作，连续删除账户，以及返回主菜单。从这里我们可以看出，实现删除的功能，可以拆分为三步：一是查询账号是否存在，接着进行删除，最后确认删除账号是否执行。删除账户功能模块的界面如图14.3所示。

<img src="images/Image00069.jpg" style="width:80.0%" alt="image" />

图14.3　删除账户功能模块界面

在删除账户功能模块中，系统可输出的提示信息有以下几条：

- 提示信息1，INVALID KEY PRESSED（表示用户按了非法的键）。
- 提示信息2，INPUT DATA REQUIRED（表示用户输入数据为空）。
- 提示信息3，ACCOUNT NUMBER NOT NUMERIC（表示输入的账号不全为数字）。
- 提示信息4，ACCOUNT NOT EXIST（表示所要删除的账户不存在）。
- 提示信息5，ACCOUNT DELETED FROM FILE（表示将账户从数据文件中删除成功）。
- 提示信息6，UPDATE PROCESS CANCELED（表示用户撤销了删除账户操作）。
- 提示信息7，ENTER “Y”OR “N”（要求用户输入确认或撤销信息）。
- 提示信息8，PROCESSING ERROR（表示系统在处理过程中发生错误）。
- 提示信息9，DELETE SESSION ENDED（表示退出系统）。

删除账户功能模块的任务要求如下：

1．显示界面，允许用户输入账号信息。但“PROCEED WITH UPDATE (Y/N) ？\_”、“PF9=NEXT”以及姓名信息位置不显示。并且以上各处下画线位置不允许输入。

2．根据用户在输入数据前后所按的不同功能键，分别做出如下处理：

- Enter键，执行步骤3。
- Pause/Break键，输出提示信息9，同时退出该系统。
- PA2（F2）键，返回主菜单。
- 其他按键，输出提示信息1，重新执行步骤2。

<span id="text00018.html_pg309"></span>

3．根据用户输入的账号信息，分别做出如下处理：

- 如果没有输入或输入的为空格，则输出提示信息2。同时账号信息高亮显示，不允许输入，再返回执行步骤2。
- 如果输入的账号不全为数字，则输出提示信息3。同时账号信息高亮显示，不允许输入，再返回执行步骤2。
- 判断账号信息，如果在数据文件中不存在该账号，则输出提示信息4。同时将账号信息高亮显示，不允许输入，再返回执行步骤2。
- 如果数据文件中存在该账号，则执行步骤4。

4．重新输出界面。此时将“PROCEED WITH UPDATE (Y/N)？\_”高亮显示，并在下画线处允许输入。同时显示与输入的账号对应的账户姓名，且二者所在位置都不允许输入。

5．根据用户在输入数据前后所按的不同功能键，分别做出如下处理：

- Enter键，执行步骤6。
- Pause/Break键，输出提示信息9，同时退出该系统。
- PA2（F2）键，返回主菜单。
- 其他按键，输出提示信息1，重新执行步骤5。

6．根据用户输入的确认或撤销信息，分别做出如下处理：

- 如果没有输入或输入的为空格，则输出提示信息2，返回执行步骤5。
- 如果输入的为“Y”，则将相应账户信息从数据文件中删除，输出提示信息5，执行步骤7。
- 如果输入的为“N”，则输出提示信息6，执行步骤7。
- 如果输入的为其他字符，则输出提示信息7，返回执行步骤5。

7．高亮显示“PF9=NEXT”，同时不显示“Enter”。此时用户若按下快捷键F9，则返回执行步骤1；若按其他键，包括Enter键，则输出提示信息1，返回执行步骤4。

8．如果在处理过程中遇到任何异常，则输出提示信息8，同时退出该系统。

假设该模块所用到的除文件BAMSFKS以外的各项资源名称分别如下：

- 交易名称，BADF。
- 程序名称，BAMSDF。
- 界面所对应的MAP名称，BAMAPDF。
- MAP所在的MAPSET名称，BAMPSDF。

同时，假设本模块中符号MAP里的各变量如下：

- ACC-N3，对应账号信息部分。
- CLI-N3，对应姓名信息部分。
- PROCE-3，对应“PROCEED WITH UPDATE (Y/N)?”字段。
- UPDATE-3，对应“PROCEED WITH UPDATE (Y/N)? \_”中的下画线。
- NEXT-3，对应“PF9=NEXT”字段。
- ENTER-3，对应“ENTER”字段。
- DISPL-3，对应系统信息输出部分。

<span id="text00018.html_pg310"></span>

则实现该模块所有功能的完整程序代码如下：

    则实现该模块所有功能的完整程序代码如下：  

```cobol
     IDENTIFICATION DIVISION.
     PROGRAM-ID BAMSDF.
     ENVIRONMENT DIVISION.
     DATA DIVISION.
     WORKING-STORAGE SECTION.
     01 COMSTART.
        05 STATUS-I   PIC X VALUE 'F'.
        05 ACCOUN-I  PIC X(10) VALUE SPACES.
        05 CLIENT-I    PIC X(20) VALUE SPACES.
     01 DATA-FILED.
        05 S-ACCNO   PIC 9(10) VALUE ZERO.
        05 S-SBA      PIC 9(3)  VALUE ZERO.
        05 S-CNAME   PIC X(20) VALUE SPACES.
        05 S-NOTUSE  PIC X(27)  VALUE SPACES.
     01 REC-FILED.
        05 R-ACCNO   PIC 9(10) VALUE ZERO.
        05 R-SBA      PIC 9(3)  VALUE ZERO.
        05 R-CNAME   PIC X(20) VALUE SPACES.
        05 R-NOTUSE   PIC X(27)  VALUE SPACES.
     01 RECL         PIC 9(2) COMP VALUE 60.
     01 RECKEY        PIC X(13).
     01 ERR-CODE       PIC S9(8) COMP.
     01 MSG3         PIC X(79) VALUE SPACES.
     01 OUT3         PIC X(79) VALUE SPACES.
     COPY DFHAID.
     COPY BAMPSDF.
     COPY DFHBMSCA.
     LINKAGE SECTION.
     01 DFHCOMMAREA.
        05 STATUS-C    PIC X.
        05 ACCOUN-C   PIC X(10).
        05 CLIENT-C     PIC X(20).
     PROCEDURE DIVISION.
    *** 当任务第一次执行时，直接输出 MAP 界面，并 RETURN 到自身 ***
       IF EIBCALEN = 0 THEN
               MOVE 'F' TO STATUS-I
               MOVE LOW-VALUES TO BAMAPDFO
               PERFORM PROCESS-SETMAP1
                   EXEC CICS SEND MAP('BAMAPDF')
                                  MAPSET('BAMPSDF')
                                  CURSOR(588)
                                  ERASE
                                  FREEKB
                                  END-EXEC
               EXEC CICS RETURN TRANSID('BADF')
                                COMMAREA(COMSTART)
                                LENGTH(31)
                                END-EXEC.
    *** 当用户按 Pause/Break 按键时，输出相应提示信息，并退出该 MIS 系统 ***
           IF EIBAID = DFHCLEAR THEN
               MOVE 'DELETE SESSION ENDED' TO OUT3
               EXEC CICS SEND FROM(OUT3)
                              LENGTH(79)
                              ERASE
                              END-EXEC
               EXEC CICS RETURN END-EXEC.
    *** 当用户按“F2”键时，返回主菜单 ***
           IF EIBAID = DFHPF2
               EXEC CICS XCTL PROGRAM('BAMSMM')
                             END-EXEC.
    *** 当程序处于由用户选择账户进行删除的状态时所做的处理 ***
           IF STATUS-C = 'F'
               MOVE LOW-VALUES TO BAMAPDFO
               PERFORM PROCESS-SETMAP1
               IF EIBAID = DFHENTER
                   EXEC CICS RECEIVE MAP('BAMAPDF')
                                     MAPSET('BAMPSDF')
                                     RESP(ERR-CODE)
                                     END-EXEC
                   IF ERR-CODE NOT EQUAL DFHRESP(NORMAL)
                        MOVE ‘ PROCESSING ERROR ’ TO OUT3
                        EXEC CICS SEND FROM(OUT3)
                                       LENGTH(79)
                                       ERASE
                                       END-EXEC
                        EXEC CICS RETURN END-EXEC
                   END-IF
                   IF ACC-N3I  IS  EQUAL TO SPACES  OR
                                    ACC-N3L  IS  EQUAL TO ZERO
                        MOVE 'INPUT DATA REQUIRED' TO MSG3
                   ELSE IF ACC-N3I  IS  NOT NUMERIC
                         MOVE ' ACCOUNT NUMBER NOT NUMERIC' TO MSG3
                         MOVE DFHBMBRY TO ACC-N3A
                         ELSE
                             MOVE ACC-N3I TO S-ACCNO
                             STRING S-ACCNO S-SBA
                                DELIMITED BY SIZE INTO RECKEY
                             EXEC CICS READ FILE('BAMSFKS')
                                            INTO(REC-FILED)
                                            RIDFLD(RECKEY)
                                            KEYLENGTH(13)
                                            LENGTH(RECL)
                                            RESP(ERR-CODE)
                                            END-EXEC
                             IF ERR-CODE EQUAL DFHRESP(NOTFND)
                                 MOVE 'ACCOUNT DOSE NOT EXIST' TO MSG3
                             ELSE IF  R-ACCNO = S-ACCNO
                                   PERFORM PROCESS-SETMAP2
                                   MOVE R-ACCNO TO ACC-N3O
                                   MOVE R-CNAME TO CLI-N3O
                                   EXEC CICS SEND MAP('BAMAPDF')
                                                  MAPSET('BAMPSDF')
                                                  CURSOR(1587)
                                                  ERASE
                                                  FREEKB
                                                  END-EXEC
                                   MOVE 'S' TO STATUS-I
                                   MOVE ACC-N3I TO ACC-I
                                   EXEC CICS RETURN TRANSID('BADF')
                                                    COMMAREA(COMSTART)
                                                    LENGTH(31)
                                                    END-EXEC
                                   END-IF
                             END-IF
                         END-IF
                   END-IF
               ELSE
                    MOVE 'INVALID KEY PRESSED' TO MSG3
               END-IF
               MOVE 'F' TO STATUS-I
           END-IF.
    *** 当程序处于由用户确认/撤销操作状态时所做的操作 ***
           IF STATUS-C = 'S'
               PERFORM PROCESS-SETMAP2
               MOVE 'S' TO STATUS-I
               IF EIBAID = DFHENTER
                   EXEC CICS RECEIVE MAP('BAMAPDF')
                                     MAPSET('BAMPSDF')
                                     RESP(ERR-CODE)
                                     END-EXEC
                   IF ERR-CODE NOT EQUAL DFHRESP(NORMAL)
                        MOVE ‘ PROCESSING ERROR ’ TO OUT3
                        EXEC CICS SEND FROM(OUT3)
                                       LENGTH(79)
                                       ERASE
                                       END-EXEC
                        EXEC CICS RETURN END-EXEC
                   END-IF
                   PERFORM PROCESS-SETMAP2
                        EVALUATE TRUE
                          WHEN UPDATE-3I IS EQUAL TO SPACES  OR
                                           UPDATE-3L IS EQUAL TO ZERO
                            MOVE 'INPUT DATA REQUIRED' TO MSG3
                          WHEN UPDATE-3I = 'Y'
                            MOVE ACCOUN-C TO S-ACCNO
                            STRING S-ACCNO S-SBA
                               DELIMITED BY SIZE INTO RECKEY
                            EXEC CICS DELETE FILE('BAMSFKS')
                                             RIDFLD(RECKEY)
                                             KEYLENGTH(13)
                                             END-EXEC
                            MOVE 'ACCOUNT DELETED FROM FILE' TO MSG3
                            PERFORM PROCESS-SETMAP3
                            MOVE 'T' TO STATUS-I
                          WHEN UPDATE-3I = 'N'
                            MOVE 'UPDATE PROCESS CANCELED' TO MSG3
                            PERFORM PROCESS-SETMAP3
                            MOVE 'T' TO STATUS-I
                          WHEN OTHER
                            MOVE 'ENTER "Y" OR "N" ' TO MSG3
                          END-EVALUATE
               ELSE
                   MOVE 'INVALID KEY PRESSED' TO MSG3
               END-IF
                   MOVE ACCOUN-C TO ACCOUN-I
                   MOVE CLIENT-C TO CLIENT-I
                   MOVE ACCOUN-C TO ACC-N3O
                   MOVE CLIENT-C TO CLI-N3O
           END-IF
    *** 当程序处于由用户选择删除下一个账户状态时所做的操作 ***
           IF STATUS-C = 'T'
               PERFORM PROCESS-SETMAP3
               IF EIBAID = DFHPF9
                   MOVE 'F' TO STATUS-I
                   PERFORM PROCESS-SETMAP1
                   EXEC CICS SEND MAP('BAMAPDF')
                                  MAPSET('BAMPSDF')
                                  CURSOR(588)
                                  ERASE
                                  FREEKB
                                  END-EXEC
                   EXEC CICS RETURN TRANSID('BADF')
                                    COMMAREA(COMSTART)
                                    LENGTH(31)
                                    END-EXEC
               ELSE
                   MOVE 'S' TO STATUS-I
                   MOVE 'INVALID KEY PRESSED' TO MSG3
                   MOVE ACCOUN-C TO ACCOUN-I
                   MOVE ACCOUN-C TO ACC-N3O
                   MOVE CLIENT-C TO CLIENT-I
                   MOVE CLIIENT-C TO CLI-N3O
               END-IF
           END-IF
    *** 各种状态操作结束后，输出界面，并 RETURN 到自身 ***
           MOVE MSG3 TO DISPL-3O
           EXEC CICS SEND MAP('BAMAPDF')
                          MAPSET('BAMPSDF')
                          CURSOR(588)
                          ERASE
                          FREEKB
                          END-EXEC
           EXEC CICS RETURN TRANSID('BADF')
                            COMMAREA(COMSTART)
                            LENGTH(31)
                            END-EXEC.
                     GOBACK.
    *** 进行各项关于 MAP 变量输出属性的设置 ***
     PROCESS-SETMAP1.
              MOVE DFHBMCUR TO ACC-N3A
              MOVE DFHBMDAR TO PROCE-3A
              MOVE DFHBMDAR TO NEXT-3A
              MOVE DFHBMPRO TO UPDATE-3A
              MOVE DFHBMDAR TO UPDATE-3A
              MOVE DFHBMUNP TO ACC-N3A
              MOVE DFHBMUNP TO CLI-N3A
              MOVE DFHBMPRO TO ENTER-3A.
     PROCESS-SETMAP2.
              MOVE DFHBMBRY TO PROCE-3A
              MOVE DFHBMPRO TO ACC-N3A
              MOVE DFHBMPRO TO CLI-N3A
              MOVE DFHBMUNP TO UPDATE-3A
              MOVE DFHBMPRO TO ENTER-3A.
     PROCESS-SETMAP3.
              PERFORM PROCESS-SETMAP2
              MOVE DFHBMDAR TO ENTER-3A
              MOVE DFHBMBRY TO NEXT-3A.


```

<span id="text00018.html_pg314"></span>

<a id="text00018.html_hh2-305"></a>

## 14.4　修改账户功能模块

在修改账户功能模块的界面上，用户可通过输入账号对所需修改的账户信息进行定位。同时，输入的账号可以为部分内容，以进行模糊查找。修改的对象为账户姓名。用户同样可确认或撤销修改操作，连续修改账户，以及返回主菜单。修改账户功能模块的界面如图14.4所示。

在修改账户功能模块中，系统可输出的提示信息有以下几条：

- 提示信息1，INVALID KEY PRESSED（表示用户按了非法的键）。
- 提示信息2，INPUT DATA REQUIRED（表示用户输入数据为空）。

<span id="text00018.html_pg315"></span>

<img src="images/Image00070.jpg" style="width:100.0%" alt="image" />

图14.4　修改账户功能模块界面

- 提示信息3，ACCOUNT NUMBER NOT NUMERIC（表示输入的账号不全为数字）。
- 提示信息4，ACCOUNT NOT EXIST（表示所要修改的账户不存在）。
- 提示信息5，CLIENT NAME MODIFIED（表示账户姓名修改成功）。
- 提示信息6，UPDATE PROCESS CANCELED（表示用户撤销了修改账户操作）。
- 提示信息7，ENTER “Y” OR “N”（要求用户输入确认或撤销信息）。
- 提示信息8，PROCESSING ERROR（表示系统在处理过程中发生错误）。
- 提示信息9，MODIFY SESSION ENDED（表示退出系统）。

修改账户功能模块的任务要求如下：

1．显示界面，输出提示信息3，允许用户输入账号或姓名信息。但“PROCEED WITH UPDATE (Y/N)？\_”和“PF9=NEXT”不显示，且下画线位置不允许输入。

2．根据用户在输入数据前后所按的不同功能键，分别做出如下处理：

- Enter键，执行步骤3。
- Pause/Break键，输出提示信息9，同时退出该系统。
- PA2（F2）键，返回主菜单。
- 其他按键，输出提示信息1，重新执行步骤2。

3．根据用户输入的账号信息，分别做出如下处理：

- 如果没有输入或输入的为空格，则输出提示信息2。同时将光标定位到账号信息输入首位，返回执行步骤2。
- 如果输入的账号不全为数字，则输出提示信息3。同时账号信息高亮显示，不允许输入，再返回执行步骤2。
- 如果输入了完整的账号（长度为10），则判断相应账户是否存在。如果存在，执行步骤5；如果不存在，输出提示信息4，光标定位到账号信息，高亮显示，允许输入，返回执行步骤2。
- 如果输入的账号信息不完全（长度小于10），则进行模糊查找，执行步骤4。

4．将所有满足条件的记录存放在临时存储队列中，队列名由EIBTRMID和EIBTRNID组成。将队列名作为其中一项参数传递给查询账户功能模块，并执行该模块。当查询账户功能模块返回本模块时，执行步骤5。

<span id="text00018.html_pg316"></span>

5．重新输出界面。此时账号信息部分不允许输入。姓名信息部分则输出相应的姓名，并允许在此处进行改写。

6．根据用户在输入改写的姓名数据前后所按的不同功能键，分别做出如下处理：

- Enter键，执行步骤7。
- Pause/Break键，输出提示信息9，同时退出该系统。
- PA2（F2）键，返回主菜单。
- 其他按键，输出提示信息1，重新执行步骤6。

7．重新输出界面。此时将“PROCEED WITH UPDATE (Y/N)？\_”高亮显示，并在下画线处允许输入。账号和姓名部分同步骤5执行之后的内容一致。根据用户输入的确认或撤销信息，分别做出如下处理：

- 如果没有输入或输入的为空格，则输出提示信息2，返回执行步骤6。
- 如果输入的为“Y”，则改写数据记录，输出提示信息5，执行步骤8。
- 如果输入的为“N”，则输出提示信息6，执行步骤8。
- 如果输入的为其他字符，则输出提示信息7，返回执行步骤6。

8．高亮显示“PF9=NEXT”，同时不显示“ENTER”。此时若用户按下快捷键F9，则返回执行步骤1；若按其他键，包括Enter键，则输出提示信息1，返回执行步骤5。

9．如果在处理过程中遇到任何异常，则输出提示信息8，同时退出该系统。

不妨设该模块所用到的除文件BAMSFKS以外的各项资源名称分别如下：

- 交易名称，BAMF。
- 程序名称，BAMSMF。
- 界面所对应的MAP名称，BAMAPMF。
- MAP所在的MAPSET名称，BAMPSMF。
- 临时存储队列名称，由EIBTRMID和EIBTRNID所组成。

同时，假设本模块中符号MAP里的各变量如下：

- ACC-N4，对应账号信息部分。
- CLI-N4，对应姓名信息部分。
- PROCE-4，对应“PROCEED WITH UPDATE (Y/N)?”字段。
- UPDATE-4，对应“PROCEED WITH UPDATE (Y/N)? \_”中的下画线。
- NEXT-4，对应“PF9=NEXT”字段。
- ENTER-4，对应“ENTER”字段。
- DISPL-4，对应系统信息输出部分。

则实现该模块所有功能的完整程序代码如下：

```cobol
     IDENTIFICATION DIVISION.
     PROGRAM-ID BAMSMF.
     ENVIRONMENT DIVISION.
     DATA DIVISION.
     WORKING-STORAGE SECTION.
     01 COMSTART.
        05 STATUS-I   PIC X VALUE 'F'.
        05 ACCOUN-I  PIC X(10) VALUE SPACES.
        05 CLIENT-I    PIC X(20) VALUE SPACES.
     01 DATA-FILED.
        05 S-ACCNO   PIC 9(10) VALUE ZERO.
        05 S-SBA      PIC 9(3)  VALUE ZERO.
        05 S-CNAME   PIC X(20) VALUE SPACES.
        05 S-NOTUSE  PIC X(27)  VALUE SPACES.
     01 REC-FILED.
        05 R-ACCNO   PIC 9(10) VALUE ZERO.
        05 R-SBA      PIC 9(3) VALUE ZERO.
        05 R-CNAME   PIC X(20) VALUE SPACES.
        05 R-NOTUSE  PIC X(27) VALUE SPACES.
     01 RECL          PIC 9(2) COMP VALUE 60.
     01 RECKEY       PIC X(13).
     01 ERR-CODE    PIC S9(8) COMP.
     01 Q-NAME       PIC X(8).
     01 MSG4         PIC X(79) VALUE SPACES.
     01 OUT4         PIC X(79) VALUE SPACES.
     01 I-COUNT       PIC S9(4) COMP.
     COPY DFHAID.
     COPY BAMPSMF.
     COPY DFHBMSCA.
     LINKAGE SECTION.
     01 DFHCOMMAREA.
        05 STATUS-C   PIC X.
        05 ACCOUN-C  PIC X(10).
        05 CLIENT-C    PIC X(20).
     PROCEDURE DIVISION.
    *** 当任务第一次执行时，直接输出 MAP 界面，并 RETURN 到自身 ***
        IF EIBCALEN = 0 THEN
             MOVE 'F' TO STATUS-I
             MOVE LOW-VALUES TO BAMAPMFO
        PERFORM PROCESS-SETMAP1
             MOVE 'ENTER ACCOUNT NUMBER' TO DISPL-4O
             EXEC CICS SEND MAP('BAMAPMF')
                            MAPSET('BAMPSMF')
                            CURSOR(589)
                            ERASE
                            FREEKB
                            END-EXEC
             EXEC CICS RETURN TRANSID('BAMF')
                              COMMAREA(COMSTART)
                              LENGTH(31)
                              END-EXEC.
    *** 当用户按 Pause/Break 键时，输出相应提示信息，并退出该 MIS 系统 ***
           IF EIBAID = DFHCLEAR THEN
             MOVE 'MODIFY SESSION ENDED' TO OUT4
             EXEC CICS SEND FROM(OUT4)
                            LENGTH(79)
                            ERASE
                            END-EXEC
             EXEC CICS RETURN END-EXEC.
    *** 当用户按 F2 键时，返回主菜单 ***
           IF EIBAID = DFHPF2
             EXEC CICS XCTL PROGRAM('BAMSMM')
                           END-EXEC.
    *** 当程序处于由用户选择账户进行修改的状态时所做的处理 ***
           IF STATUS-C = 'F'
             MOVE LOW-VALUES TO BAMAPMFO
             PERFORM PROCESS-SETMAP1
             IF EIBAID = DFHENTER
                 EXEC CICS RECEIVE MAP('BAMAPMF')
                                   MAPSET('BAMPSMF')
                                   RESP(ERR-CODE)
                                   END-EXEC
                 IF ERR-CODE NOT EQUAL DFHRESP(NORMAL)
                       MOVE ‘ PROCESSING ERROR ’ TO OUT4
                       EXEC CICS SEND FROM(OUT4)
                                      LENGTH(79)
                                      ERASE
                                      END-EXEC
                       EXEC CICS RETURN END-EXEC
                  END-IF
                  IF ACC-N4I  IS  EQUAL TO SPACES OR
                                 ACC-N4L  IS  EQUAL TO ZERO
                       MOVE 'INPUT DATA REQUIRED' TO MSG4
                 ELSE IF ACC-N4I IS NOT NUMERIC
                       MOVE 'ACCOUNT NUMBER NOT NUMERIC' TO MSG4
                       MOVE DFHBMBRY TO ACC-N4A
                       ELSE
                          IF ACC-N4L IS NOT EQUAL 10
                             PERFORM PROCESS-TO-LIST
                          END-IF
                          IF ACC-N4L  IS  EQUAL 10
                            MOVE ACC-N4I  TO  S-ACCNO
                            STRING S-ACCNO S-SBA
                              DELIMITED BY SIZE INTO RECKEY
                              EXEC CICS READ FILE('BAMSFKS')
                                             INTO(REC-FILED)
                                             RIDFLD(RECKEY)
                                             KEYLENGTH(13)
                                             LENGTH(RECL)
                                             RESP(ERR-CODE)
                                             END-EXEC
                              IF ERR-CODE EQUAL DFHRESP(NOTFND)
                                   MOVE 'ACCOUNT NOT EXIST' TO MSG4
                              ELSE IF R-ACCNO = S-ACCNO
                                      MOVE R-ACCNO TO ACC-N4O
                                      MOVE R-CNAME TO CLI-N4O
                                      MOVE DFHBMPRO TO ACC-N4A
                                      MOVE DFHBMUNP TO CLI-N4A
                                      EXEC CICS SEND MAP('BAMAPMF')
                                                     MAPSET('BAMPSMF')
                                                     CURSOR(749)
                                                     ERASE
                                                     FREEKB
                                                     END-EXEC
                                      MOVE 'R' TO STATUS-I
                                      MOVE ACC-N4I  TO ACCOUN-I
                                      MOVE CLI-N4I   TO CLIENT-I
                                      EXEC CICS RETURN TRANSID('BAMF')
                                                       COMMAREA(COMSTART)
                                                       LENGTH(31)
                                                       END-EXEC
                                    END-IF
                              END-IF
                          END-IF
                       END-IF
                  END-IF
             ELSE
                  MOVE 'INVALID KEY PRESSED' TO MSG4
             END-IF
           MOVE 'F' TO STATUS-I
           MOVE MSG4 TO DISPL-4O
           EXEC CICS SEND MAP('BAMAPMF')
                          MAPSET('BAMPSMF')
                          CURSOR(593)
                          ERASE
                          FREEKB
                          END-EXEC
           END-IF.
    *** 当程序处于由用户输入修改后的账户姓名的状态时所做的处理 ***
           IF STATUS-C = 'R'
               EXEC CICS RECEIVE MAP('BAMAPMF')
                                 MAPSET('BAMPSMF')
                                 END-EXEC
               MOVE CLI-N4I TO CLIENT-I
               MOVE ACCOUN-C TO ACCOUN-I
               PERFORM PROCESS-SETMAP2
               MOVE ACCOUN-C TO ACC-N4O
               MOVE DFHBMBRY TO PROCE-4A
               EXEC CICS SEND MAP('BAMAPMF')
                              MAPSET('BAMPSMF')
                              CURSOR(1597)
                              ERASE
                              FREEKB
                              END-EXEC
               MOVE 'S' TO STATUS-I
               EXEC CICS RETURN TRANSID('BAMF')
                                COMMAREA(COMSTART)
                                LENGTH(31)
                                END-EXEC
    END-IF.
    *** 当程序处于由用户确认/撤销操作状态时所做的操作 ***
           IF STATUS-C = 'S'
               PERFORM PROCESS-SETMAP2
               MOVE 'S' TO STATUS-I
               IF EIBAID = DFHENTER
                   EXEC CICS RECEIVE MAP('BAMAPMF')
                                     MAPSET('BAMPSMF')
                                     END-EXEC
                   PERFORM PROCESS-SETMAP2
                   EVALUATE TRUE
                         WHEN UPDATE-4I IS EQUAL TO SPACES  OR
                                          UPDATE-4L IS EQUAL TO ZERO
                           MOVE 'INPUT DATA REQUIRED' TO MSG4
                         WHEN UPDATE-4I = 'Y'
                           MOVE ACCOUN-C TO S-ACCNO
                           MOVE CLIENT-C  TO S-CNAME
                           STRING S-ACCNO S-SBA
                               DELIMITED BY SIZE INTO RECKEY
                           EXEC CICS READ FILE('BAMSFKS')
                                          INTO(REC-FILED)
                                          RIDFLD(RECKEY)
                                          KEYLENGTH(13)
                                          LENGTH(RECL)
                                          UPDATE
                                          RESP(ERR-CODE)
                                          END-EXEC
                           EXEC CICS REWRITE FILE('BAMSFKS')
                                             FROM(DATA-FILED)
                                             LENGTH(RECL)
                                             NOHANDLE
                                             END-EXEC
                           MOVE 'CLIENT NAME MODIFIED' TO MSG4
                           PERFORM PROCESS-SETMAP3
                           MOVE 'T' TO STATUS-I
                         WHEN UPDATE-4I = 'N'
                           MOVE 'UPDATE PROCESS DISCONTINUED' TO MSG4
                           PERFORM PROCESS-SETMAP3
                           MOVE 'T' TO STATUS-I
                         WHEN OTHER
                           MOVE 'ENTER "Y" OR "N" ' TO MSG4
                   END-EVALUATE
               ELSE
                   MOVE 'INVALID KEY PRESSED' TO MSG4
               END-IF
               MOVE ACCOUN-C TO ACCOUN-I
               MOVE CLIENT-C TO CLIENT-I
               MOVE ACCOUN-C TO ACC-N4O
               MOVE CLIENT-C TO CLI-N4O
               MOVE MSG4 TO DISPL-4O
               EXEC CICS SEND MAP('BAMAPMF')
                              MAPSET('BAMPSMF')
                              CURSOR(1597)
                              ERASE
                              FREEKB
                              END-EXEC
           END-IF.
    *** 当程序处于由用户选择修改下一个账户状态时所做的操作 ***
           IF STATUS-C = 'T'
               PERFORM PROCESS-SETMAP3
               IF EIBAID = DFHPF9
               MOVE  'F' TO STATUS-I
               PERFORM PROCESS-SETMAP1
               EXEC CICS SEND MAP('BAMAPMF')
                              MAPSET('BAMPSMF')
                              CURSOR(589)
                              ERASE
                              FREEKB
                              END-EXEC
               ELSE
                   MOVE 'S' TO STATUS-I
                   MOVE 'INVALID KEY PRESSED' TO DISPL-4O
                   MOVE ACCOUN-C TO ACCOUN-I
                MOVE CLIENT-C TO CLIENT-I
                   PERFORM PROCESS-SETMAP2
                   EXEC CICS SEND MAP('BAMAPMF')
                                  MAPSET('BAMPSMF')
                                  CURSOR(1597)
                                  ERASE
                                  FREEKB
                                  END-EXEC
               END-IF
           END-IF.
    *** 各种状态操作结束后，RETURN 到自身 ***
           EXEC CICS RETURN TRANSID('BAMF')
                            COMMAREA(COMSTART)
                            LENGTH(31)
                            END-EXEC.
                     GOBACK.
    *** 进行各项关于 MAP 变量输出属性的设置 ***
    PROCESS-SETMAP1.
                 MOVE DFHBMDAR TO PROCE-4A
                 MOVE DFHBMDAR TO NEXT-4A
                 MOVE DFHBMPRO TO UPDATE-4A
                 MOVE DFHBMDAR TO UPDATE-4A
                 MOVE DFHBMUNP TO ACC-N4A
                 MOVE DFHBMUNP TO CLI-N4A
                 MOVE DFHBMPRO TO ENTER-4A..
     PROCESS-SETMAP2.
                 MOVE DFHBMBRY TO PROCE-4A
                 MOVE DFHBMPRO TO ACC-N4A
                 MOVE DFHBMPRO TO CLI-N4A
                 MOVE DFHBMUNP TO UPDATE-4A
                 MOVE DFHBMDAR TO NEXT-4A
                 MOVE DFHBMPRO TO ENTER-4A.
     PROCESS-SETMAP3.
                 PERFORM PROCESS-SETMAP2
                 MOVE DFHBMDAR TO ENTER-4A
                 MOVE DFHBMBRY TO NEXT-4A.
    *** 进行模糊查找时的处理 ***
     PROCESS-TO-LIST.
              MOVE ACC-N4I TO RECKEY
              MOVE 1 TO I-COUNT
              STRING EIBTRMID EIBTRNID
                 DELIMITED BY SIZE INTO Q-NAME
              EXEC CICS READ FILE('BAMSFKS')
                             INTO(REC-FILED)
                             LENGTH(RECL)
                             RIDFLD(RECKEY)
                             KEYLENGTH(13)
                             GTEQ
                             END-EXEC
              EXEC CICS STARTBR FILE('BAMSFKS')
                                RIDFLD(RECKEY)
                                GTEQ
                                RESP(ERR-CODE)
                                END-EXEC
              IF ERR-CODE EQUAL DFHRESP(NORMAL)
                   PERFORM UNTIL ERR-CODE EQUAL DFHRESP(ENDFILE)
                   EXEC CICS READNEXT FILE('BAMSFKS')
                                      INTO(REC-FILED)
                                      LENGTH(RECL)
                                      RIDFLD(RECKEY)
                                      KEYLENGTH(13)
                                      RESP(ERR-CODE)
                                      END-EXEC
                   EXEC CICS WRITEQ TS QUEUE(Q-NAME)
                                       FROM(REC-FILED)
                                       LENGTH(RECL)
                                       ITEM(I-COUNT)
                                       END-EXEC
                   END-PERFORM
                   EXEC CICS ENDBR FILE('BAMSFKS') END-EXEC
                   EXEC CICS XCTL PROGRAM('BAMSCL')
                                 COMMAREA(Q-NAME)
                                 LENGTH(8)
                                 END-EXEC.


```

<span id="text00018.html_pg323"></span>

<a id="text00018.html_hh2-306"></a>

## 14.5　查询账户功能模块

此处的查询账户功能模块相对前3个模块比较特殊。该模块是由修改账户功能模块进行模糊查找时所调用的，而并非由主菜单调用。在该模块的界面上，将把满足模糊查找条件的所有账户数据列出来，并支持翻页功能，以供用户查询。查询账户功能模块的界面如图14.5所示。

<img src="images/Image00071.jpg" style="width:90.0%" alt="image" />

图14.5　查询账户功能模块界面

查询账户功能模块的任务要求如下：

1．读取由修改账户功能模块所传递的临时存储队列信息。

2．输出界面，列出满足模糊查找条件（部分账号信息）的所有记录，且每页至多显示5条。同时允许用户通过在“TAG”下的相应下画线处输入“X”以确定所要查找并修改的记录。该记录即与所输入的“X”为同一行的数据记录。每次只能查找一条记录，故只能输入一个“X”。

3．根据用户在输入数据前后所按的不同功能键，分别做出如下处理：

- Enter键，执行步骤5。
- Pause/Break键，输出提示信息“LIST SESSION ENDED”，同时退出该系统。
- PA2（F2）键，返回主菜单。
- PF7（F7）键，上翻界面记录信息。

<span id="text00018.html_pg324"></span>

- PF8（F8）键，下翻界面记录信息。

4．如果数据记录由多页显示（超过5条），且用户选择了翻页功能，则需遵循以下原则：

- 如果该页为第一页，则不显示“PF7=PAGE BWD”，不允许进行上翻操作。
- 如果该页为最后一页，则不显示“PF8=PAGE FWD”，不允许进行下翻操作。

5．若用户选定了某一条记录，则将该记录内容传递到修改账户功能模块执行，同时退出本模块。

不妨设该模块所用到的各项资源名称分别如下：

- 交易名称，BACL。
- 程序名称，BAMSCL。
- 界面所对应的MAP名称，BAMAPCL。
- MAP所在的MAPSET名称，BAMPSCL。
- 临时存储队列名称，由修改账户功能模块的程序BAMSMF所传递。

同时，假设本模块中符号MAP里的各变量如下：

- ACC-M，对应账号信息部分。
- CLI-M，对应姓名信息部分。
- PF7-M，对应“PF7=PAGE BWD”字段。
- PF8-M，对应“PF8=PAGE FWD”字段。
- MODI-M，对应“TAG”下面的下画线。

则实现该模块所有功能的完整程序代码如下：

```cobol
     IDENTIFICATION DIVISION.
     PROGRAM-ID BAMSCL.
     ENVIRONMENT DIVISION.
     DATA DIVISION.
     WORKING-STORAGE SECTION.
     01 COMSTART.
        05 STATUS-I   PIC X VALUE 'N'.
        05 ACCOUN-I  PIC X(10) VALUE SPACES.
        05 CLIENT-I    PIC X(20) VALUE SPACES.
     01 DATA-FILED.
        05 S-ACCNO   PIC 9(10) VALUE ZERO.
        05 S-SBA      PIC 9(3)  VALUE ZERO.
        05 S-CNAME   PIC X(20) VALUE SPACES.
        05 S-NOTUSE  PIC X(27)  VALUE SPACES.
     01 RECL          PIC 9(2)  COMP VALUE 60.
     01 RECKEY       PIC X(13).
     01 ERR-CODE     PIC S9(8) COMP.
     01 COUNTER      PIC 9(4)  VALUE ZERO.
     01 I-COUNT       PIC S9(4) COMP.
     01 Q-NAME        PIC X(8).
     01 OUTMSG       PIC X(79) VALUE SPACES.
     COPY DFHAID.
     COPY BAMPSCL.
     COPY BAMPSMF.
     COPY DFHBMSCA.
     LINKAGE SECTION.
     01 DFHCOMMAREA.
        05 STATUC-C    PIC X.
        05 ACCOUN-C   PIC X(10).
        05 CLIENT-C     PIC X(20).
        05 QNAME-C     PIC X(8).
     PROCEDURE DIVISION.
    *** 当用户按PAUSE/BREAK键时，输出相应提示信息，并退出该MIS系统 ***
        IF EIBAID = DFHPAUSE/BREAK
               MOVE 'LIST SESSION ENDED' TO OUTMSG
               EXEC CICS SEND FROM(OUTMSG)
                              LENGTH(79)
                              END-EXEC
               EXEC CICS RETURN END-EXEC.
    *** 当用户按 F2 键时，返回主菜单 ***
           IF EIBAID = DFHPF2
               EXEC CICS XCTL PROGRAM('BAMSMM')
                              END-EXEC.
    *** 当任务第一次执行时，输出相应信息，并RETURN到自身 ***
           IF EIBCALEN = 0
              MOVE DFHRESP(NORMAL) TO ERR-CODE
              MOVE 0 TO COUNTER
              MOVE 1 TO I-COUNT
              MOVE LOW-VALUES TO BAMAPCLO
              PERFORM UNTIL ERR-CODE NOT = DFHRESP(NORMAL)
                  IF COUNTER <= 5
                        EXEC CICS READQ TS QUEUE(QNAME-C)
                                           INTO(DATA-FILED)
                                           LENGTH(RECL)
                                           ITEM(I-COUNT)
                                           RESP(ERR-CODE)
                                           END-EXEC
                        ADD 1 TO I-COUNT
                        ADD 1 TO COUNTER
                        IF COUNTER <= 4
                            MOVE DFHBMUNP TO MODI-MA(COUNTER)
                            MOVE S-ACCNO TO ACC-MO(COUNTER)
                            MOVE S-CNAME TO CLI-MO(COUNTER)
                            MOVE DFHBMPRO TO ACC-MA(COUNTER)
                            MOVE DFHBMPRO TO CLI-MA(COUNTER)
                        END-IF
                  ELSE
                        MOVE 'PF8=PAGE FWD' TO PF8-MO
                        MOVE DFHRESP(ENDFILE) TO ERR-CODE
                        MOVE 'N' TO STATUS-I
                  END-IF
              END-PERFORM
              EXEC CICS SEND MAP('BAMAPCL')
                             MAPSET('BAMPSCL')
                             CURSOR(731)
                             ERASE
                             FREEKB
                             END-EXEC
           EXEC CICS RETURN TRANSID('BACL')
                              COMMAREA(COMSTART)
                              LENGTH(31)
                              END-EXEC.
    *** 当用户进行翻页时所做的处理 ***
              MOVE 0 TO I-COUNT
              IF STATUC-C = 'N' AND EIBAID NOT EQUAL DFHENTER
                  IF EIBAID = DFHPF8
                        MOVE 'PF7=PAGE BWD' TO PF7-MO
                        ADD 5 TO I-COUNT
                  END-IF
                  IF EIBAID = DFHPF7
                         MOVE 'PF8=PAGE FWD' TO PF8-MO
                         MOVE 6 TO I-COUNT
                         SUBTRACT 5 FROM I-COUNT GIVING I-COUNT
                  END-IF
                  PERFORM UNTIL COUNTER = 5
                         EXEC CICS READQ TS QUEUE(QNAME-C)
                                            INTO(DATA-FILED)
                                            LENGTH(RECL)
                                            ITEM(I-COUNT)
                                            END-EXEC
                         MOVE S-ACCNO TO ACC-MO(COUNTER)
                         MOVE S-CNAME TO CLI-MO(COUNTER)
                         MOVE DFHBMPRO TO ACC-MA(COUNTER)
                         MOVE DFHBMPRO TO CLI-MA(COUNTER)
                         MOVE DFHBMUNP TO MODI-MA(COUNTER)
                         ADD 1 TO COUNTER
                         ADD 1 TO I-COUNT
                  END-PERFORM
                  EXEC CICS SEND MAP('BAMAPCL')
                                 MAPSET('BAMAPCL')
                                 CURSOR(731)
                                 ERASE
                                 FREEKB
                                 END-EXEC
                  EXEC CICS RETURN TRANSID('BACL')
                                   COMMAREA(COMSTART)
                                   LENGTH(31)
                                   END-EXEC
              END-IF.
    *** 当用户选定所要修改的账户信息时所做的处理 ***
              IF EIBAID = DFHENTER
                   EXEC CICS RECEIVE MAP('BAMAPCL')
                                     MAPSET('BAMPSCL')
                                     END-EXEC
                   MOVE 0 TO COUNTER
                   PERFORM UNTIL COUNTER = 5
                      EVALUATE TRUE
                        WHEN MODI-MI(COUNTER) = 'X'
                         MOVE COUNTER TO I-COUNT
                         EXEC CICS READQ TS QUEUE(QNAME-C)
                                            INTO(DATA-FILED)
                                            LENGTH(RECL)
                                            ITEM(I-COUNT)
                                            END-EXEC
                        EXEC CICS DELETEQ TS QUEUE(QNAME-C) END-EXEC
                        MOVE S-ACCNO TO ACCOUN-I
                        MOVE S-CNAME TO CLIENT-I
                        MOVE 'R' TO STATUS-I
                      END-EVALUATE
                      ADD 1 TO COUNTER
                   END-PERFORM
                MOVE LOW-VALUES TO BAMAPMFO
                   MOVE DFHBMPRO TO ACC-N4A
                   MOVE DFHBMUNP TO CLI-N4A
                   MOVE ACCOUN-I  TO ACC-N4O
                   MOVE CLIENT-I    TO CLI-N4O
                   EXEC CICS SEND MAP('BAMAPMF')
                                  MAPSET('BAMPSMF')
                                  CURSOR(749)
                                  ERASE
                                  FREEKB
                                  END-EXEC
                   EXEC CICS XCTL PROGRAM('BAMSMF')
                                  COMMAREA(COMSTART)
                                  LENGTH(31)
                                  END-EXEC
                   EXEC CICS RETURN END-EXEC.
                         GOBACK.
```

<span id="text00018.html_pg327"></span>

<a id="text00018.html_hh2-307"></a>

## 14.6　小结

本章属于实战篇，主要介绍了在COBOL中如何开发一个小型模拟的MIS系统。在此系统的开发过程中结合了很多CICS方面的功能，在线上运行的系统，基本都会使用CICS。本章所介绍的MIS系统为银行账户管理信息系统，主要功能是实现对账户的增、删、改、查操作。其中账户<span id="text00018.html_pg328"></span> 数据由VSAM文件所存放，用户操作界面为CICS中的MAP。该系统在实现基本功能的同时，还提供对非正常操作所产生的一些异常信息的处理，以完善整个系统。通过将本系统略作改动，就可以很方便地生成其他各种MIS系统，如图书管理信息系统、员工管理信息系统、票务管理信息系统，等等。

此外，本系统在功能上也可进一步完善。通过对基本的功能进行不断的扩充，可以实现以账户信息为中心的管理系统，比如账户的统计等。也可以将账户信息用DB2进行管理，还可以使用SQL与之交互。学习本章内容，关键是要对使用COBOL以及与之相关的技术开发完整的系统有一个总体的认识。通过对该实际案例的开发，可对前面各章所学知识进行一个回顾。

最后，通过全书的学习，相信读者应该对COBOL及其相关知识有了比较全面的了解。并且，希望在此基础上，你能够顺利进入大型机开发领域，胜任相应的工作。

<a id="text00018.html_hh3-308"></a>

### 习题

1．在账户管理系统中，如何实现基本的增、删、查、改功能？

2．在进行账号模糊查找中，若出现多个满足条件的账号，那么如何实现翻页功能？

3．通过学习本书，独立将此账号管理系统修改为票务管理信息系统。

</div>
