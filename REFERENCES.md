# ที่มาและเอกสารอ้างอิงของ Allocation Trails

Allocation Trails เป็นชื่อเฉพาะของฉบับดัดแปลงภาษาไทยนี้ ผู้พัฒนาซอฟต์แวร์ DivFolio ต้นฉบับและคณะผู้เขียนบทความมีรายชื่อดังต่อไปนี้

## ซอฟต์แวร์ต้นฉบับ

Quantitative Finance and Insurance Laboratory (QuantFILab). [Divfolio](https://github.com/QuantFILab/Divfolio), [ต้นฉบับที่ใช้ดัดแปลง 41cc1672](https://github.com/QuantFILab/Divfolio/tree/41cc167240e58a4cefc13b2f222d8e9822772871). © 2022 Quantitative Finance and Insurance Laboratory. [MIT License](LICENSE).

[README ต้นฉบับ](README-UPSTREAM.md) เก็บไว้ตามที่ได้รับมา สำหรับการอ้างอิงงานซอฟต์แวร์ ให้ใช้ DOI ของบทความที่ตีพิมพ์ด้านล่าง ลิงก์ SSRN ในคู่มือเดิมชี้ไปยังงานด้านวิธีการ

## บทความหลัก

Marupanthorn, P., Peters, G. W., Ofosu-Hene, E. D., Nikitopoulos, C. S., & Richards, K.-A. (2024). [DivFolio: a Shiny application for portfolio divestment in green finance wealth management](https://doi.org/10.1017/S1748499524000046). *Annals of Actuarial Science, 18*(2), 379–422. Cambridge University Press. [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/).

[ฉบับเต็มและรายการอ้างอิงทั้งหมดที่ Cambridge Core](https://www.cambridge.org/core/journals/annals-of-actuarial-science/article/divfolio-a-shiny-application-for-portfolio-divestment-in-green-finance-wealth-management/80986512D29D1D2D3CDD7ADEB2FE0428) ตัวอย่างผลด้านสิ่งแวดล้อม สังคม และธรรมาภิบาลในสคริปต์อ้างจากคำอธิบาย Figure 6 ของกรณีศึกษาหุ้นอังกฤษ คำอธิบายภาษาไทยเป็นการสรุปและเรียบเรียงใหม่

## งานที่คัดจากบรรณานุกรมของบทความหลัก

- **วิธีลดการถือครองเชื้อเพลิงฟอสซิลและผลต่อพอร์ต** — Marupanthorn, P., Nikitopoulos, C. S., Ofosu-Hene, E., Peters, G., & Richards, K.-A. (2022). [Mechanisms to incentivise fossil fuel divestment and implications on portfolio risk and returns](https://doi.org/10.2139/ssrn.4131449). *SSRN Electronic Journal*.
- **การจัดพอร์ต** — Markowitz, H. M. (1952). Portfolio selection. *The Journal of Finance, 7*(1), 77–91.
- **การจัดกลุ่ม** — Kaufman, L., & Rousseeuw, P. J. (2009). *Finding groups in data: An introduction to cluster analysis*. John Wiley & Sons.
- **เครื่องมือจัดกลุ่มใน R** — Maechler, M., Rousseeuw, P., Struyf, A., Hubert, M., & Hornik, K. (2022). [cluster: Cluster Analysis Basics and Extensions](https://cran.r-project.org/package=cluster). R package version 2.1.4.
- **การประมาณเครือข่าย** — Jiang, H., Fei, X., Liu, H., Roeder, K., Lafferty, J., Wasserman, L., Li, X., & Zhao, T. (2021). [huge: High-Dimensional Undirected Graph Estimation](https://cran.r-project.org/package=huge). R package version 1.3.5.

เวอร์ชันแพ็กเกจที่ระบุข้างต้นเป็นเวอร์ชันที่บทความอ้างอิง เวอร์ชันที่ใช้รันเดโมอาจต่างออกไป

## แหล่งที่เพิ่มสำหรับเดโมภาษาไทย

- [Yahoo Finance](https://finance.yahoo.com/) เป็นแหล่งราคาปิดปรับปรุงสำหรับชุดสาธิตใน guide/adjusted.csv ใช้ราคาตั้งต้นก่อนช่วงแสดงผลเพื่อคำนวณผลตอบแทนวันแรก
- [Dime!](https://dime.co.th/invest/stock-us) และ [Webull Thailand](https://www.webull.co.th/pricing) เป็นแหล่งอ้างอิงของแบบจำลองค่าซื้อขายใน [guide/brokers.R](guide/brokers.R) ดู[ข้อสมมติและข้อจำกัด](guide/fees.html) ก่อนอ่านยอดสุทธิ
- [ใช้ AI วิเคราะห์หุ้นยังไง | AI Battle in Finance จากช่องนัทเล่าเรื่อง](https://www.youtube.com/watch?v=lZOagfa2x9I&t=1973s) เป็นตัวอย่างการเล่าโจทย์และการตรวจผลสำหรับสคริปต์ Use Case 3
