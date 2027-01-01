# Builders for synthetic Airbnb emails (zh-TW). They mirror the layout of real
# Airbnb host emails, but every name, code, ID, and listing is made up.

airbnb_link <- function(path, template) {
  ctx <- base64enc::base64encode(charToRaw(template))
  paste0("https://www.airbnb.com.tw/", path, "?c=.pi80.pk", ctx, "&euid=fake")
}

email_row <- function(id, subject, body, received,
                      from = "Airbnb <automated@airbnb.com>") {
  # `received` is a UTC time string, e.g. "2027-01-05 03:00:00".
  t <- as.POSIXct(received, tz = "UTC")
  tibble::tibble(
    id = id,
    from = from,
    subject = subject,
    date = paste(format(t, "%a, %d %b %Y %H:%M:%S", tz = "UTC"), "+0000 (UTC)"),
    body = body
  )
}

# The host payout section. `payout_lines` are the lines between the heading
# and the total, e.g. c("4 晚房費   $12,000.00", "清潔費   $1,500.00").
default_payout_lines <- c(
  "4 晚房費   $12,000.00",
  "清潔費   $1,500.00",
  "房東服務費 (3.0%)   -$405.00"
)

payment_section <- function(payout_lines = default_payout_lines,
                            payout = "$13,095.00", guest_total = "$15,120.00",
                            total_label = "你的收入") {
  paste0(
    "客人已支付\n\n$3,000.00 x 4 晚   $12,000.00\n\n清潔費   $1,500.00\n\n",
    "總金額 (TWD)   ", guest_total, "\n\n\n\n\n",
    "房東收款\n\n", paste(payout_lines, collapse = "\n\n"), "\n\n",
    total_label, "   ", payout, "\n\n\n\n",
    "查看收入查看收入\n[https://www.airbnb.com.tw/users/transaction_history]\n"
  )
}

stay_section <- function(checkin, checkout, checkin_time, checkout_time, guests, code,
                         payment = payment_section()) {
  paste0(
    "入住              退房\n                \n",
    checkin, "   ", checkout, "\n                \n",
    checkin_time, "          ", checkout_time, "\n\n\n\n\n",
    "人數\n\n", guests, "\n\n\n\n\n",
    "確認碼\n", code, "\n\n\n\n\n\n",
    payment
  )
}

fake_confirmation <- function(id, received, code, guest, first_name, room_id, title,
                              checkin, checkout, checkin_time = "下午4:00",
                              checkout_time = "上午11:00", guests = "2 名成人",
                              thread = "9000000001", arrival = "3月10日",
                              payment = payment_section()) {
  tpl <- "booking/host/ReservationHostConfirmationTemplate"
  body <- paste0(
    "%opentrack%\n", airbnb_link("hosting/reservations", tpl), "\n\n\n",
    "新預訂已確認！", toupper(first_name), "於", arrival, "抵達。\n\n",
    "傳送訊息給", first_name, "，確認入住詳情，歡迎對方入住。\n\n",
    airbnb_link("hosting/reservations", tpl), "   ", guest, "\n\n",
    "   身分已驗證 · 3 則評價\n\n",
    "[", airbnb_link(paste0("hosting/thread/", thread), tpl), "]\n\n\n",
    airbnb_link(paste0("rooms/", room_id), tpl), "\n\n", title, "\n\n整套房子／公寓\n\n",
    "[", airbnb_link(paste0("rooms/", room_id), tpl), "]\n\n\n\n",
    stay_section(checkin, checkout, checkin_time, checkout_time, guests, code, payment)
  )
  subject <- paste0("預訂已確認 - ", gsub(" ", "", guest), "於", arrival, "抵達")
  email_row(id, subject, body, received)
}

fake_reminder <- function(id, received, code, first_name, room_id, title,
                          checkin, checkout, checkin_time = "下午4:00",
                          checkout_time = "上午11:00", guests = "2 名成人",
                          thread = "9000000001") {
  tpl <- "booking/host/ReservationHostReminderTemplate"
  body <- paste0(
    "%opentrack%\n", airbnb_link("hosting/reservations", tpl), "\n\n\n",
    toupper(first_name), "將於", checkin, "（星期三）抵達。\n\n",
    airbnb_link("hosting/reservations", tpl), "   ", first_name, "\n\n",
    "[", airbnb_link(paste0("hosting/thread/", thread), tpl), "]\n\n\n",
    airbnb_link(paste0("rooms/", room_id), tpl), "\n\n", toupper(title), "\n\n整套房子／公寓\n\n\n\n",
    # Reminders sometimes include a tip between the times and the guests.
    sub("(上午|中午|下午|晚上|凌晨)?[0-9:]+\n\n\n\n\n人數",
        paste0(checkout_time, "\n\n  順暢入住的建議\n  近期有人入住房⁠源時遇⁠到了問題。\n\n人數"),
        stay_section(checkin, checkout, checkin_time, checkout_time, guests, code))
  )
  email_row(id, paste0("提醒：", first_name, "快要入住了"), body, received)
}

fake_cancellation <- function(id, received, code) {
  email_row(
    id, paste0("已取消：預訂 ", code, "（4月1日至5日）"),
    "這些日期現已開放其他旅客預訂\n ͏ ͏ ͏\n", received
  )
}

fake_change_request <- function(id, received, guest, unit_title,
                                original_dates = NULL, requested_dates = NULL,
                                original_guests = NULL, requested_guests = NULL) {
  tpl <- "reservation/alteration/alteration_requested"
  parts <- c(
    if (!is.null(original_dates)) c("原來的日期", original_dates, "申請的日期", requested_dates),
    if (!is.null(original_guests)) c("原來的房客", paste(original_guests, "人"),
                                     "申請的房客", paste(requested_guests, "人"))
  )
  body <- paste0(
    "%opentrack%\n\n", toupper(guest), "想要更改預訂\n\n  ", toupper(guest), "\n  Somewhere\n  ",
    unit_title, "\n\n", paste(parts, collapse = "\n"), "\n\n",
    "如果您接受", guest, "的申請，我們會立即更新預訂。如果您選擇拒絕，那麼預訂也會維持原狀。\n",
    "[", airbnb_link("reservation/alteration/5000000001", tpl), "]\n"
  )
  email_row(id, paste0(guest, "想要更改預訂"), body, received)
}

fake_change_accepted <- function(id, received, first_name, title, thread,
                                 subject = "預訂已更新") {
  tpl <- "reservation/alteration/AlterationAcceptedTemplate"
  body <- paste0(
    "%opentrack%\n\n你與", toupper(first_name), "的預訂已更新\n",
    airbnb_link("hosting/reservations", tpl), "  ", first_name, "\n  Somewhere\n  ", title, "\n",
    "[", airbnb_link(paste0("messaging/thread/", thread), tpl), "]\n"
  )
  email_row(id, subject, body, received)
}

# A small mailbox covering the main scenarios used across tests.
fake_mailbox <- function() {
  message_link <- airbnb_link("messaging/thread/9000000001", "homes_messaging/new_message")
  dplyr::bind_rows(
    # A: confirmed, then a reminder with a later check-in time (newer wins).
    fake_confirmation("a1", "2027-01-05 03:00:00", "HMAAAA0001", "Alice Wong", "Alice",
                      "1000000000000000001", "Test Loft One",
                      "2027年3月10日 週三", "2027年3月14日 週日",
                      guests = "2 名成人，1 名兒童", thread = "9000000001"),
    fake_reminder("a2", "2027-03-07 03:00:00", "HMAAAA0001", "Alice",
                  "1000000000000000001", "Test Loft One",
                  "3月10日 週三", "3月14日 週日", checkin_time = "下午3:00",
                  checkout_time = "中午12:00", guests = "2 名成人，1 名兒童",
                  thread = "9000000001"),
    # B: booked late December for early January; the reminder has no year.
    fake_confirmation("b1", "2026-12-28 10:00:00", "HMBBBB0002", "Bob Chen", "Bob",
                      "1000000000000000002", "Test Suite Two",
                      "2027年1月2日 週六", "2027年1月4日 週一",
                      checkin_time = "凌晨12:00", guests = "1 名成人",
                      thread = "9000000002", arrival = "1月2日"),
    fake_reminder("b2", "2026-12-30 10:00:00", "HMBBBB0002", "Bob",
                  "1000000000000000002", "Test Suite Two",
                  "1月2日 週六", "1月4日 週一", checkin_time = "晚上9:00",
                  guests = "1 名成人", thread = "9000000002"),
    # C: confirmed, then cancelled.
    fake_confirmation("c1", "2027-01-10 03:00:00", "HMCCCC0003", "Cara Lin", "Cara",
                      "1000000000000000001", "Test Loft One",
                      "2027年4月1日 週四", "2027年4月5日 週一", thread = "9000000003"),
    fake_cancellation("c2", "2027-01-12 03:00:00", "HMCCCC0003"),
    # D: date and guest change requested, then accepted on the same thread.
    fake_confirmation("d1", "2027-01-15 03:00:00", "HMDDDD0004", "Dana Lee", "Dana",
                      "1000000000000000002", "Test Suite Two",
                      "2027年5月1日 週六", "2027年5月5日 週三", thread = "9000000004"),
    fake_change_request("d2", "2027-02-01 03:00:00", "Dana Lee", "2B · Test Suite Two",
                        original_dates = "2027年5月1日 - 2027年5月5日",
                        requested_dates = "2027年5月2日 - 2027年5月7日",
                        original_guests = 2, requested_guests = 3),
    fake_change_accepted("d3", "2027-02-01 05:00:00", "Dana", "Test Suite Two", "9000000004"),
    # E: change requested but never accepted.
    fake_confirmation("e1", "2027-01-20 03:00:00", "HMEEEE0005", "Evan Park", "Evan",
                      "1000000000000000001", "Test Loft One",
                      "2027年6月1日 週二", "2027年6月3日 週四", thread = "9000000005"),
    fake_change_request("e2", "2027-02-02 03:00:00", "Evan Park", "1A · Test Loft One",
                        original_dates = "2027年6月1日 - 2027年6月3日",
                        requested_dates = "2027年6月8日 - 2027年6月10日"),
    # F: guest-count-only change (no dates in the request), accepted.
    fake_confirmation("f1", "2027-01-21 03:00:00", "HMFFFF0006", "Fay Ho", "Fay",
                      "1000000000000000001", "Test Loft One",
                      "2027年7月1日 週四", "2027年7月4日 週日", guests = "1 名成人",
                      thread = "9000000006",
                      payment = payment_section(
                        payout_lines = c("住宿總額   $9,000.00", "長租折扣   -$900.00",
                                         "房東服務費 (15.5%)   -$1,255.50"),
                        payout = "$6,844.50", guest_total = "$9,000.00",
                        total_label = "您賺取"
                      )),
    fake_change_request("f2", "2027-02-03 03:00:00", "Fay Ho", "1A · Test Loft One",
                        original_guests = 1, requested_guests = 2),
    fake_change_accepted("f3", "2027-02-03 04:00:00", "Fay", "Test Loft One", "9000000006",
                         subject = "預訂變更已獲接受"),
    # G: only a reminder is in the mailbox (e.g. booked before email sync).
    fake_reminder("g1", "2027-02-10 03:00:00", "HMGGGG0007", "Gus",
                  "1000000000000000003", "Test Studio Three",
                  "2月13日 週六", "2月15日 週一", thread = "9000000007"),
    # Not reservations: an Airbnb message and a non-Airbnb email.
    email_row("m1", "回覆：Question about parking",
              paste0("Hi!\n", message_link),
              "2027-01-06 03:00:00", from = "Alice via Airbnb <express@airbnb.com>"),
    email_row("x1", "Your phone bill", "Pay now", "2027-01-06 03:00:00",
              from = "Phone Co <billing@phoneco.example>")
  )
}
