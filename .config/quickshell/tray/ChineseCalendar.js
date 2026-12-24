.pragma library

// Mainland China Lunar Calendar (1900–2100), 24 Solar Terms, Traditional/Public Festivals,
// and State Council (国务院办公厅) statutory holiday / makeup workday schedules (2025–2027).

// 201 entries covering lunar years 1900..2100 (standard compact bitmask table):
// bits 0..3: leap month (0 = none, 1..12 = leap month index)
// bits 4..15: months 12..1 (1 = 30 days, 0 = 29 days)
// bit 16: leap month length (1 = 30 days, 0 = 29 days)
var LUNAR_INFO = [
    0x04bd8, 0x04ae0, 0x0a570, 0x054d5, 0x0d260, 0x0d950, 0x16554, 0x056a0, 0x09ad0, 0x055d2,
    0x04ae0, 0x0a5b6, 0x0a4d0, 0x0d250, 0x1d255, 0x0b540, 0x0d6a0, 0x0ada2, 0x095b0, 0x14977,
    0x04970, 0x0a4b0, 0x0b4b5, 0x06a50, 0x06d40, 0x1ab54, 0x02b60, 0x09570, 0x052f2, 0x04970,
    0x06566, 0x0d4a0, 0x0ea50, 0x06e95, 0x05ad0, 0x02b60, 0x186e3, 0x092e0, 0x1c8d7, 0x0c950,
    0x0d4a0, 0x1d8a6, 0x0b550, 0x056a0, 0x1a5b4, 0x025d0, 0x092d0, 0x0d2b2, 0x0a950, 0x0b557,
    0x06ca0, 0x0b550, 0x15355, 0x04da0, 0x0a5b0, 0x14573, 0x052b0, 0x0a9a8, 0x0e950, 0x06aa0,
    0x0aea6, 0x0ab50, 0x04b60, 0x0aae4, 0x0a570, 0x05260, 0x0f263, 0x0d950, 0x05b57, 0x056a0,
    0x096d0, 0x04dd5, 0x04ad0, 0x0a4d0, 0x0d4d4, 0x0d250, 0x0d558, 0x0b540, 0x0b6a0, 0x195a6,
    0x095b0, 0x049b0, 0x0a974, 0x0a4b0, 0x0b27a, 0x06a50, 0x06d40, 0x0af46, 0x0ab60, 0x09570,
    0x04af5, 0x04970, 0x064b0, 0x074a3, 0x0ea50, 0x06b58, 0x055c0, 0x0ab60, 0x096d5, 0x092e0,
    0x0c960, 0x0d954, 0x0d4a0, 0x0da50, 0x07552, 0x056a0, 0x0abb7, 0x025d0, 0x092d0, 0x0cab5,
    0x0a950, 0x0b4a0, 0x0baa4, 0x0ad50, 0x055d9, 0x04ba0, 0x0a5b0, 0x15176, 0x052b0, 0x0a930,
    0x07954, 0x06aa0, 0x0ad50, 0x05b52, 0x04b60, 0x0a6e6, 0x0a4e0, 0x0d260, 0x0ea65, 0x0d530,
    0x05aa0, 0x076a3, 0x096d0, 0x04afb, 0x04ad0, 0x0a4d0, 0x1d0b6, 0x0d250, 0x0d520, 0x0dd45,
    0x0b5a0, 0x056d0, 0x055b2, 0x049b0, 0x0a577, 0x0a4b0, 0x0aa50, 0x1b255, 0x06d20, 0x0ada0,
    0x14b63, 0x09370, 0x049f8, 0x04970, 0x064b0, 0x168a6, 0x0ea50, 0x06b20, 0x1a6c4, 0x0aae0,
    0x0a2e0, 0x0d2e3, 0x0c960, 0x0d557, 0x0d4a0, 0x0da50, 0x05d55, 0x056a0, 0x0a6d0, 0x055d4,
    0x052d0, 0x0a9b8, 0x0a950, 0x0b4a0, 0x0b6a6, 0x0ad50, 0x055a0, 0x0aba4, 0x0a5b0, 0x052b0,
    0x0b273, 0x06930, 0x07337, 0x06aa0, 0x0ad50, 0x14b55, 0x04b60, 0x0a570, 0x054e4, 0x0d160,
    0x0e968, 0x0d520, 0x0daa0, 0x16aa6, 0x056d0, 0x04ae0, 0x0a9d4, 0x0a2d0, 0x0d150, 0x0f252,
    0x0d520
];

var STEMS = ["甲", "乙", "丙", "丁", "戊", "己", "庚", "辛", "壬", "癸"];
var BRANCHES = ["子", "丑", "寅", "卯", "辰", "巳", "午", "未", "申", "酉", "戌", "亥"];
var ANIMALS = ["鼠", "牛", "虎", "兔", "龙", "蛇", "马", "羊", "猴", "鸡", "狗", "猪"];
var LUNAR_MONTHS = ["", "正月", "二月", "三月", "四月", "五月", "六月", "七月", "八月", "九月", "十月", "冬月", "腊月"];
var LUNAR_DAYS = [
    "", "初一", "初二", "初三", "初四", "初五", "初六", "初七", "初八", "初九", "初十",
    "十一", "十二", "十三", "十四", "十五", "十六", "十七", "十八", "十九", "二十",
    "廿一", "廿二", "廿三", "廿四", "廿五", "廿六", "廿七", "廿八", "廿九", "三十"
];

// 24 Solar Terms minute offsets from 1900-01-06 02:05 UTC (standard Meeus/Purple Mountain table)
var SOLAR_TERM_NAMES = [
    "小寒", "大寒", "立春", "雨水", "惊蛰", "春分",
    "清明", "谷雨", "立夏", "小满", "芒种", "夏至",
    "小暑", "大暑", "立秋", "处暑", "白露", "秋分",
    "寒露", "霜降", "立冬", "小雪", "大雪", "冬至"
];
var SOLAR_TERM_INFO = [
    0, 21208, 42467, 63836, 85337, 107014,
    128867, 150921, 173149, 195551, 218072, 240693,
    263343, 285989, 308563, 331033, 353350, 375494,
    397447, 419210, 440795, 462224, 483532, 504758
];

// Gregorian festivals (Mainland China, Windows 11 Chinese Calendar style)
var SOLAR_FESTIVALS = {
    "01-01": { name: "元旦", major: true },
    "02-14": { name: "情人节", major: false },
    "03-08": { name: "妇女节", major: false },
    "03-12": { name: "植树节", major: false },
    "04-01": { name: "愚人节", major: false },
    "05-01": { name: "劳动节", major: true },
    "05-04": { name: "青年节", major: false },
    "06-01": { name: "儿童节", major: false },
    "07-01": { name: "建党节", major: false },
    "08-01": { name: "建军节", major: false },
    "09-10": { name: "教师节", major: false },
    "10-01": { name: "国庆节", major: true },
    "12-24": { name: "平安夜", major: false },
    "12-25": { name: "圣诞节", major: false }
};

// Lunar festivals (non-leap months only)
var LUNAR_FESTIVALS = {
    "01-01": { name: "春节", major: true },
    "01-15": { name: "元宵节", major: false },
    "02-02": { name: "龙抬头", major: false },
    "05-05": { name: "端午节", major: true },
    "07-07": { name: "七夕", major: false },
    "07-15": { name: "中元节", major: false },
    "08-15": { name: "中秋节", major: true },
    "09-09": { name: "重阳节", major: false },
    "12-08": { name: "腊八", major: false },
    "12-23": { name: "北方小年", shortName: "小年", major: false }
};

// Official State Council (国务院办公厅) Mainland China statutory holiday & makeup workday schedules.
// "off" = 休 (statutory holiday / shifted day off), "work" = 班 (makeup workday)
var CN_HOLIDAY_SCHEDULE = {};

function _addRange(year, month, dStart, dEnd, kind, holidayName) {
    for (var d = dStart; d <= dEnd; d++) {
        var key = year + "-" + _pad2(month) + "-" + _pad2(d);
        CN_HOLIDAY_SCHEDULE[key] = { kind: kind, name: holidayName };
    }
}

function _addDay(iso, kind, holidayName) {
    CN_HOLIDAY_SCHEDULE[iso] = { kind: kind, name: holidayName };
}

function _pad2(n) {
    return n < 10 ? ("0" + n) : ("" + n);
}

// 2025年（国办发明电〔2024〕12号）
_addDay("2025-01-01", "off", "元旦");
_addRange(2025, 1, 28, 31, "off", "春节");
_addRange(2025, 2, 1, 4, "off", "春节");
_addDay("2025-01-26", "work", "春节调休");
_addDay("2025-02-08", "work", "春节调休");
_addRange(2025, 4, 4, 6, "off", "清明节");
_addRange(2025, 5, 1, 5, "off", "劳动节");
_addDay("2025-04-27", "work", "劳动节调休");
_addRange(2025, 5, 31, 31, "off", "端午节");
_addRange(2025, 6, 1, 2, "off", "端午节");
_addRange(2025, 10, 1, 8, "off", "国庆中秋");
_addDay("2025-09-28", "work", "国庆调休");
_addDay("2025-10-11", "work", "国庆调休");

// 2026年（国办发明电〔2025〕7号）
_addRange(2026, 1, 1, 3, "off", "元旦");
_addDay("2026-01-04", "work", "元旦调休");
_addRange(2026, 2, 15, 23, "off", "春节");
_addDay("2026-02-14", "work", "春节调休");
_addDay("2026-02-28", "work", "春节调休");
_addRange(2026, 4, 4, 6, "off", "清明节");
_addRange(2026, 5, 1, 5, "off", "劳动节");
_addDay("2026-05-09", "work", "劳动节调休");
_addRange(2026, 6, 19, 21, "off", "端午节");
_addRange(2026, 9, 25, 27, "off", "中秋节");
_addRange(2026, 10, 1, 7, "off", "国庆节");
_addDay("2026-09-20", "work", "国庆调休");
_addDay("2026-10-10", "work", "国庆调休");

// 2027年（国办发明电〔2026〕10号）
_addRange(2027, 1, 1, 3, "off", "元旦");
_addRange(2027, 2, 5, 13, "off", "春节");
_addDay("2027-01-31", "work", "春节调休");
_addDay("2027-02-14", "work", "春节调休");
_addRange(2027, 4, 3, 5, "off", "清明节");
_addRange(2027, 5, 1, 5, "off", "劳动节");
_addDay("2027-05-08", "work", "劳动节调休");
_addDay("2027-06-09", "off", "端午节");
_addDay("2027-09-15", "off", "中秋节");
_addRange(2027, 10, 1, 7, "off", "国庆节");
_addDay("2027-09-26", "work", "国庆调休");
_addDay("2027-10-09", "work", "国庆调休");

function _leapMonth(y) {
    return LUNAR_INFO[y - 1900] & 0xf;
}

function _leapDays(y) {
    if (_leapMonth(y)) {
        return (LUNAR_INFO[y - 1900] & 0x10000) ? 30 : 29;
    }
    return 0;
}

function _monthDays(y, m) {
    return (LUNAR_INFO[y - 1900] & (0x10000 >> m)) ? 30 : 29;
}

function _yearDays(y) {
    var sum = 348;
    var info = LUNAR_INFO[y - 1900];
    for (var mask = 0x8000; mask > 0x8; mask >>= 1) {
        if (info & mask) sum += 1;
    }
    return sum + _leapDays(y);
}

// Return 1-based day of month for the nth (0..23) solar term in Gregorian year y.
function _solarTermDay(y, n) {
    var ms = 31556925974.7 * (y - 1900) + SOLAR_TERM_INFO[n] * 60000 + Date.UTC(1900, 0, 6, 2, 5);
    var d = new Date(ms);
    return d.getUTCDate();
}

function getSolarTerm(y, m, d) {
    if (y < 1900 || y > 2100) return "";
    // Month m (1..12) contains terms 2*(m-1) and 2*(m-1)+1
    var t0 = (m - 1) * 2;
    if (_solarTermDay(y, t0) === d) return SOLAR_TERM_NAMES[t0];
    if (_solarTermDay(y, t0 + 1) === d) return SOLAR_TERM_NAMES[t0 + 1];
    return "";
}

function solarToLunar(y, m, d) {
    if (y < 1900 || y > 2100) {
        return null;
    }
    var baseUtc = Date.UTC(1900, 0, 31);
    var objUtc = Date.UTC(y, m - 1, d);
    var offset = Math.floor((objUtc - baseUtc) / 86400000);
    if (offset < 0) return null;

    var ly = 1900;
    var daysInYear = 0;
    for (; ly <= 2100 && offset > 0; ly++) {
        daysInYear = _yearDays(ly);
        if (offset < daysInYear) break;
        offset -= daysInYear;
    }

    var leap = _leapMonth(ly);
    var isLeap = false;
    var leapDone = false;
    var lm = 1;
    var daysInMonth = 0;
    while (lm <= 12 && offset > 0) {
        if (leap > 0 && lm === (leap + 1) && !leapDone) {
            isLeap = true;
            leapDone = true;
            lm -= 1;
            daysInMonth = _leapDays(ly);
        } else {
            isLeap = false;
            daysInMonth = _monthDays(ly, lm);
        }
        if (offset < daysInMonth) break;
        offset -= daysInMonth;
        lm += 1;
        isLeap = false;
    }
    if (offset === 0 && leap > 0 && lm === (leap + 1) && !leapDone) {
        isLeap = true;
        lm -= 1;
    }
    var ld = offset + 1;
    var maxDaysInThisMonth = isLeap ? _leapDays(ly) : _monthDays(ly, lm);
    var isChuxi = (!isLeap && lm === 12 && ld === maxDaysInThisMonth);

    var gzIdx = (ly - 1864) % 60;
    if (gzIdx < 0) gzIdx += 60;
    var ganzhi = STEMS[gzIdx % 10] + BRANCHES[gzIdx % 12];
    var animal = ANIMALS[gzIdx % 12];
    var monthText = (isLeap ? "闰" : "") + LUNAR_MONTHS[lm];
    var dayText = LUNAR_DAYS[ld];

    return {
        year: ly,
        month: lm,
        day: ld,
        isLeap: isLeap,
        isChuxi: isChuxi,
        ganzhi: ganzhi,
        animal: animal,
        monthText: monthText,
        dayText: dayText,
        fullText: ganzhi + animal + "年 " + monthText + dayText
    };
}

function getDayInfo(y, m, d) {
    var iso = y + "-" + _pad2(m) + "-" + _pad2(d);
    var mdKey = _pad2(m) + "-" + _pad2(d);
    var lunar = solarToLunar(y, m, d);
    var term = getSolarTerm(y, m, d);
    var sched = CN_HOLIDAY_SCHEDULE[iso] || null;

    var festival = "";
    var festivalFull = "";
    var festivalMajor = false;

    // Priority matches Windows 11 Chinese Calendar:
    // 1) Major statutory festivals (除夕/春节/端午/中秋/元旦/劳动/国庆/清明)
    // 2) Other traditional lunar & solar festivals
    // 3) 24 Solar Terms
    // 4) Lunar month (on 初一) or lunar day
    var lunarFest = null;
    if (lunar) {
        if (lunar.isChuxi) {
            lunarFest = { name: "除夕", major: true };
        } else if (!lunar.isLeap) {
            lunarFest = LUNAR_FESTIVALS[_pad2(lunar.month) + "-" + _pad2(lunar.day)] || null;
        }
    }
    var solarFest = SOLAR_FESTIVALS[mdKey] || null;

    function _shortFest(name) {
        return (name.length >= 3 && name.charAt(name.length - 1) === "节")
            ? name.slice(0, -1)
            : name;
    }

    if (lunarFest && lunarFest.major) {
        festival = _shortFest(lunarFest.shortName || lunarFest.name);
        festivalFull = lunarFest.name;
        festivalMajor = true;
    } else if (solarFest && solarFest.major) {
        festival = _shortFest(solarFest.name);
        festivalFull = solarFest.name;
        festivalMajor = true;
    } else if (term === "清明") {
        festival = "清明";
        festivalFull = "清明节";
        festivalMajor = true;
    } else if (lunarFest) {
        festival = _shortFest(lunarFest.shortName || lunarFest.name);
        festivalFull = lunarFest.name;
    } else if (solarFest) {
        festival = _shortFest(solarFest.name);
        festivalFull = solarFest.name;
    }

    var subLabel = "";
    var subKind = "lunar"; // "major" | "festival" | "term" | "lunar"
    if (festival !== "") {
        subLabel = festival;
        subKind = festivalMajor ? "major" : "festival";
    } else if (term !== "") {
        subLabel = term;
        subKind = "term";
    } else if (lunar) {
        subLabel = (lunar.day === 1) ? lunar.monthText : lunar.dayText;
        subKind = "lunar";
    }

    var dow = new Date(y, m - 1, d).getDay();
    var isWeekend = (dow === 0 || dow === 6);

    return {
        iso: iso,
        lunarFull: lunar ? lunar.fullText : "",
        lunarShort: lunar ? (lunar.monthText + lunar.dayText) : "",
        ganzhiAnimal: lunar ? (lunar.ganzhi + lunar.animal + "年") : "",
        festivalFull: festivalFull,
        solarTerm: term,
        subLabel: subLabel,
        subKind: subKind,
        badge: sched ? (sched.kind === "off" ? "休" : "班") : "",
        badgeKind: sched ? sched.kind : "",
        scheduleName: sched ? sched.name : "",
        isWeekend: isWeekend
    };
}
