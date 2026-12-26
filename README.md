# DivFolio ภาษาไทย · คู่มือทดลองจัดพอร์ต

**ฉบับดัดแปลงเพื่อการศึกษาอย่างไม่เป็นทางการจาก [QuantFILab/Divfolio](https://github.com/QuantFILab/Divfolio)**

ซอฟต์แวร์ DivFolio ต้นฉบับเป็นผลงานของ **Quantitative Finance and Insurance Laboratory (QuantFILab)** โครงการนี้นำโค้ดเดิมมาปรับหน้าจอและเพิ่มตัวอย่างภาษาไทย งานวิจัยและระเบียบวิธีต้นฉบับเป็นของคณะผู้วิจัยที่ระบุด้านล่าง

> **Original work and attribution**  
> This is an unofficial Thai educational adaptation of [QuantFILab/Divfolio](https://github.com/QuantFILab/Divfolio/tree/41cc167240e58a4cefc13b2f222d8e9822772871). The upstream software is copyright © 2022 Quantitative Finance and Insurance Laboratory, under the [MIT License](LICENSE). Please credit the original developers and cite the published paper when using this adaptation.

## บทความหลักที่ควรอ้างอิง

Pasin Marupanthorn, Gareth W. Peters, Eric D. Ofosu-Hene, Christina S. Nikitopoulos, & Kylie-Anne Richards (2024). [DivFolio: a Shiny application for portfolio divestment in green finance wealth management](https://doi.org/10.1017/S1748499524000046). *Annals of Actuarial Science, 18*(2), 379–422. Cambridge University Press.

[อ่านบทความฉบับเต็มและบรรณานุกรม](https://www.cambridge.org/core/journals/annals-of-actuarial-science/article/divfolio-a-shiny-application-for-portfolio-divestment-in-green-finance-wealth-management/80986512D29D1D2D3CDD7ADEB2FE0428) · [งานอ้างอิงที่ใช้ในแต่ละส่วน](REFERENCES.md) · [ข้อมูลสำหรับ Cite this repository](CITATION.cff) · [คู่มือต้นฉบับ](README-UPSTREAM.md)

## สิ่งที่เปลี่ยนในฉบับนี้

| ส่วน | ที่มาและขอบเขต |
|---|---|
| การจัดพอร์ต การกำหนดเพดานลดหุ้น การเปรียบเทียบความเสี่ยง การจัดกลุ่มและเครือข่าย | พัฒนาต่อจากโค้ดและแนวคิดของ DivFolio ต้นฉบับ |
| ไกด์ภาษาไทย 8 ขั้น | เพิ่มคำอธิบาย ปุ่มยืนยัน และการส่งต่อผลจากแผนที่เลือกไปยังหน้าเทียบพอร์ต เสถียรภาพ และเครือข่าย |
| ตัวอย่างหุ้น 12 ตัว | เพิ่มสถานการณ์จำลองลดหุ้นพลังงาน 3 ตัว พร้อมตัวเลือกขายทันที ลดด้วยอัตราคงที่ และลดเร็วแล้วค่อยช้าลง |
| ค่าธรรมเนียมและการแสดงผล | เพิ่มประมาณการค่าซื้อขาย Dime! และ Webull Thailand ปรับการจัดกลุ่มตามช่วงเวลา และออกแบบกราฟกับคำอธิบายชื่อหุ้นใหม่ |
| [สคริปต์ Use Case 3](Use%20Case%203/DivFolio-script.md) | บทพูดและคิวเดโมที่จัดทำเพิ่มสำหรับการสอน |

**ตัวเลขจากเดโมเป็นผลจำลองของฉบับภาษาไทย** ตัวอย่างหุ้น 12 ตัวและการเปรียบเทียบค่าธรรมเนียมจัดทำเพิ่มสำหรับบทเรียน งานวิจัยต้นฉบับมีตัวอย่างหุ้นอังกฤษและพอร์ตบำนาญ ข้อมูลเดโมนี้ไม่ได้วัดการลดการปล่อยคาร์บอนจริง

## เปิดโปรแกรม

ติดตั้ง R และแพ็กเกจที่เรียกใช้ด้านบนของ [app.R](app.R) รวมถึง withr เปิดโฟลเดอร์หลักของรีโปใน RStudio แล้วกด **Run App** หรือรันจาก R ในโฟลเดอร์นี้

```r
shiny::runApp(".", host = "127.0.0.1", port = 3838, launch.browser = TRUE)
```

บน macOS ใช้ไฟล์ [Start DivFolio.command](Start%20DivFolio.command) ได้เมื่อมี R และแพ็กเกจพร้อมใช้งาน โฟลเดอร์ .local ที่เก็บ R เฉพาะเครื่องไม่ได้รวมอยู่ใน Git โฟลเดอร์ Executable_Package และคู่มือภาษาอังกฤษมาจากโครงการเดิม หากต้องการเปิดไกด์ภาษาไทยให้ใช้ app.R ที่โฟลเดอร์หลัก

1. กด **เริ่มไกด์** แล้วใช้ชุดตัวอย่าง 12 ตัว เลือกกลุ่มหุ้นที่จะลดและช่วงเวลา
2. เลือก **แบ่งเท่ากัน** จากนั้นเลือกแผนลดหุ้นและคำนวณน้ำหนักใหม่
3. กด **เทียบพอร์ต** เพื่อดูยอดสุทธิ แล้วไปยัง **เสถียรภาพ** และ **เครือข่าย** ซึ่งใช้ข้อมูลก่อนหักค่าซื้อขาย
4. ลองเปลี่ยนแผนโดยกด **ลองวิธีลดหุ้นแบบอื่น** ผลทดสอบย้อนหลังขึ้นกับช่วงเวลาและสมมติฐานที่เลือก

## ทดสอบ

```sh
Rscript tests/guide.R
Rscript tests/analysis.R /path/to/F5-DivFolio-demo.csv /path/to/csv.csv
```

การทดสอบแรกใช้ข้อมูลเดโมในรีโป การทดสอบที่สองเป็นการตรวจผลเฉพาะชุด CSV ภายนอกที่มีพอร์ต Original และ After ตามเงื่อนไขใน [tests/analysis.R](tests/analysis.R)

## การนำไปใช้ต่อ

เก็บข้อความลิขสิทธิ์และ [ใบอนุญาต MIT ของต้นฉบับ](LICENSE) ไว้เมื่อแจกจ่ายโค้ดตามเงื่อนไขในใบอนุญาต โปรดอ้างอิงบทความหลักและแยกผลจากการดัดแปลงให้ชัดเจน บทความมี [สัญญาอนุญาต CC BY 4.0](https://creativecommons.org/licenses/by/4.0/) ข้อมูลราคาและแหล่งข้อมูลภายนอกอยู่ภายใต้เงื่อนไขของผู้ให้บริการแต่ละราย
