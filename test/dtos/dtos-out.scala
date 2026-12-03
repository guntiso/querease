class account extends DtoWithId {
  var id: java.lang.Long = null
  var bank_id: java.lang.Long = null
  var billing_account: String = null
  var currency: List[String] = Nil
}
class account_choice extends account with DtoWithId {
  var id: java.lang.Long = null
  var bank_id: java.lang.Long = null
  var billing_account: String = null
  var currency: List[String] = Nil
  var name: String = null
}
class account_currency extends Dto {
  var account_id: java.lang.Long = null
  var currency_code: String = null
}
class account_details extends account with DtoWithId {
  var id: java.lang.Long = null
  var bank_id: java.lang.Long = null
  var billing_account: String = null
  var currency: List[String] = Nil
  var bank_code: String = null
  var bank_name: String = null
}
class account_with_bank extends DtoWithId {
  var id: java.lang.Long = null
  var billing_account: String = null
  var last_modified: java.time.LocalDateTime = null
  var bank: account_with_bank_bank = null
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_bank_id(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{:bank.id}"""(env.withParams(this.toMap))
      .unique[java.lang.Long]
  }
}
object account_with_bank {
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_bank_id(bank: account_with_bank_bank)(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{:bank.id}"""(env.withParams(Map("bank" -> Option(bank).map(_.toMap).orNull)))
      .unique[java.lang.Long]
  }
}
class account_with_bank_2 extends DtoWithId {
  var id: java.lang.Long = null
  var billing_account: String = null
  var bank: account_with_bank_2_bank = null
}
class account_with_bank_2_bank extends DtoWithId {
  var id: java.lang.Long = null
  var code: String = null
  var country_code: String = null
}
class account_with_bank_bank extends DtoWithId {
  var id: java.lang.Long = null
  var code: String = null
  var country_code: String = null
}
class address extends DtoWithId {
  var id: java.lang.Long = null
  var name: String = null
}
class ambiguity_resolver_test_person_1 extends Dto {
  var this_name: String = null
  var fath_name: String = null
  var moth_name: String = null
  var mother: String = null
  var ma: String = null
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_father_id(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(:mother, array(person[name || ' ' || surname || ' (#1)' = :mother]{person.id}@(2)), 'Failed to identify value of "mother" (from ambiguity_resolver_test_person_1) - ' || coalesce(:mother::text, 'null'))}"""(env.withParams(this.toMap))
      .unique[java.lang.Long]
  }
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_mother_id(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(:ma, array(person[name || ' ' || surname || ' (#1)' = :ma]{person.id}@(2)), 'Failed to identify value of "ma" (from ambiguity_resolver_test_person_1) - ' || coalesce(:ma::text, 'null'))}"""(env.withParams(this.toMap))
      .unique[java.lang.Long]
  }
}
object ambiguity_resolver_test_person_1 {
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_father_id(mother: String)(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(:mother, array(person[name || ' ' || surname || ' (#1)' = :mother]{person.id}@(2)), 'Failed to identify value of "mother" (from ambiguity_resolver_test_person_1) - ' || coalesce(:mother::text, 'null'))}"""(env.withParams(Map("mother" -> mother)))
      .unique[java.lang.Long]
  }
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_mother_id(ma: String)(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(:ma, array(person[name || ' ' || surname || ' (#1)' = :ma]{person.id}@(2)), 'Failed to identify value of "ma" (from ambiguity_resolver_test_person_1) - ' || coalesce(:ma::text, 'null'))}"""(env.withParams(Map("ma" -> ma)))
      .unique[java.lang.Long]
  }
}
class array_types_test extends DtoWithId {
  var id: java.lang.Long = null
  var long_arr: List[java.lang.Long] = Nil
  var string_arr: List[String] = Nil
  var date_arr: List[java.time.LocalDate] = Nil
  var time_arr: List[java.time.LocalTime] = Nil
  var date_time_arr: List[java.time.LocalDateTime] = Nil
  var timetz_arr: List[java.time.OffsetTime] = Nil
  var timestamptz_arr: List[java.time.OffsetDateTime] = Nil
  var int_arr: List[java.lang.Integer] = Nil
  var short_arr: List[java.lang.Short] = Nil
  var bigint_arr: List[scala.math.BigInt] = Nil
  var double_arr: List[java.lang.Double] = Nil
  var decimal_arr: List[scala.math.BigDecimal] = Nil
  var boolean_arr: List[java.lang.Boolean] = Nil
}
class bank_list_row extends DtoWithId {
  var id: java.lang.Long = null
  var code: String = null
  var country_code: String = null
  var country_name: String = null
  var name: String = null
  var president_id: java.lang.Long = null
}
class bank_list_row_with_filter extends DtoWithId {
  var id: java.lang.Long = null
  var code: String = null
  var name: String = null
}
class bank_list_row_with_group extends Dto {
  var name: String = null
}
class bank_list_row_with_having extends Dto {
  var name: String = null
  var total: java.lang.Integer = null
}
class bank_with_account_1 extends DtoWithId {
  var id: java.lang.Long = null
  var code: String = null
  var name: String = null
  var account: bank_with_account_1_account = null
}
class bank_with_account_1_account extends DtoWithId {
  var id: java.lang.Long = null
  var billing_account: String = null
  var last_modified: java.time.LocalDateTime = null
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_last_modified(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{now()}"""(env.withParams(this.toMap))
      .unique[java.time.LocalDateTime]
  }
}
object bank_with_account_1_account {
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_last_modified(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{now()}"""(env.withParams(Map.empty))
      .unique[java.time.LocalDateTime]
  }
}
class bank_with_accounts_1 extends DtoWithId {
  var id: java.lang.Long = null
  var code: String = null
  var name: String = null
  var accounts: List[bank_with_accounts_1_accounts] = Nil
}
class bank_with_accounts_1_accounts extends DtoWithId {
  var id: java.lang.Long = null
  var billing_account: String = null
  var last_modified: java.time.LocalDateTime = null
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_last_modified(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{now()}"""(env.withParams(this.toMap))
      .unique[java.time.LocalDateTime]
  }
}
object bank_with_accounts_1_accounts {
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_last_modified(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{now()}"""(env.withParams(Map.empty))
      .unique[java.time.LocalDateTime]
  }
}
class car_and_person_01 extends DtoWithId {
  var id: java.lang.Long = null
  var name: String = null
  var car_name: String = null
}
class car_and_person_02 extends DtoWithId {
  var id: java.lang.Long = null
  var name: String = null
  var car_name: String = null
}
class car_and_person_03 extends DtoWithId {
  var id: java.lang.Long = null
  var name: String = null
  var car_name: String = null
}
class car_and_person_04 extends DtoWithId {
  var id: java.lang.Long = null
  var name: String = null
  var car_name: String = null
}
class car_and_person_05 extends DtoWithId {
  var id: java.lang.Long = null
  var name: String = null
  var car_name: String = null
}
class car_and_person_06 extends DtoWithId {
  var id: java.lang.Long = null
  var name: String = null
  var car_name: String = null
}
class car_and_person_07 extends DtoWithId {
  var id: java.lang.Long = null
  var name: String = null
  var car_name: String = null
}
class car_and_person_08 extends DtoWithId {
  var id: java.lang.Long = null
  var name: String = null
  var car_name: String = null
}
class car_and_person_09 extends DtoWithId {
  var id: java.lang.Long = null
  var name: String = null
  var car_name: String = null
}
class car_and_person_10 extends DtoWithId {
  var id: java.lang.Long = null
  var name: String = null
  var car_name: String = null
}
class column_and_nested extends DtoWithId {
  var id: java.lang.Long = null
  var whatever: String = null
  var extra: nested_column_extra = null
}
class column_test extends DtoWithId {
  var id: java.lang.Long = null
  var whatever: String = null
  var nested_thing: String = null
}
class country extends Dto {
  var code: String = null
  var name: String = null
  var is_active: java.lang.Boolean = null
  var banks: List[country_banks] = Nil
}
class country_banks extends Dto {
  var code: String = null
  var name: String = null
  var accounts: List[country_banks_accounts] = Nil
}
class country_banks_accounts extends Dto {
  var billing_account: String = null
  var currencies: List[country_banks_accounts_currencies] = Nil
}
class country_banks_accounts_currencies extends Dto {
  var currency_code: String = null
  var currency_name: String = null
}
class country_choice_2 extends Dto {
  var c2_and_name: String = null
}
class country_choice_3 extends Dto {
  var c3_and_name: String = null
}
class country_row extends Dto {
  var code: String = null
  var code3: String = null
  var code_n3: String = null
  var name: String = null
  var is_active: java.lang.Boolean = null
  var is_eu: java.lang.Boolean = null
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_is_active(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{true}"""(env.withParams(this.toMap))
      .unique[java.lang.Boolean]
  }
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_is_eu(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{true}"""(env.withParams(this.toMap))
      .unique[java.lang.Boolean]
  }
}
object country_row {
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_is_active(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{true}"""(env.withParams(Map.empty))
      .unique[java.lang.Boolean]
  }
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_is_eu(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{true}"""(env.withParams(Map.empty))
      .unique[java.lang.Boolean]
  }
}
class currency extends Dto {
  var code: String = null
  var name: String = null
  var name_eng: String = null
  var name_rus: String = null
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_name_eng(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{coalesce(:name_eng, '')}"""(env.withParams(this.toMap))
      .unique[String]
  }
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_name_rus(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{coalesce(:name_rus, '')}"""(env.withParams(this.toMap))
      .unique[String]
  }
}
object currency {
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_name_eng(name_eng: String)(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{coalesce(:name_eng, '')}"""(env.withParams(Map("name_eng" -> name_eng)))
      .unique[String]
  }
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_name_rus(name_rus: String)(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{coalesce(:name_rus, '')}"""(env.withParams(Map("name_rus" -> name_rus)))
      .unique[String]
  }
}
class distinct_empty extends Dto {
  var surname: String = null
}
class distinct_false extends Dto {
  var surname: String = null
}
class distinct_mother extends DtoWithId {
  var id: java.lang.Long = null
  var name: String = null
  var surname: String = null
  var sex: String = null
  var mother_id: java.lang.Long = null
  var father_id: java.lang.Long = null
}
class distinct_mother_father extends DtoWithId {
  var id: java.lang.Long = null
  var name: String = null
  var surname: String = null
  var sex: String = null
  var mother_id: java.lang.Long = null
  var father_id: java.lang.Long = null
}
class distinct_surname extends DtoWithId {
  var id: java.lang.Long = null
  var name: String = null
  var surname: String = null
}
class distinct_surname_father extends DtoWithId {
  var id: java.lang.Long = null
  var name: String = null
  var surname: String = null
  var sex: String = null
  var mother_id: java.lang.Long = null
  var father_id: java.lang.Long = null
}
class distinct_true extends Dto {
  var surname: String = null
}
class fake_key_test extends Dto {
}
class father_tree extends DtoWithId {
  var id: java.lang.Long = null
  var name: String = null
  var sons: List[father_tree] = Nil
}
class female extends DtoWithId {
  var id: java.lang.Long = null
  var name: String = null
  var sex: String = null
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_sex(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{'F'}"""(env.withParams(this.toMap))
      .unique[String]
  }
}
object female {
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_sex(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{'F'}"""(env.withParams(Map.empty))
      .unique[String]
  }
}
class field_like_key_test extends Dto {
}
class field_order_by_test extends DtoWithId {
  var id: java.lang.Long = null
  var nm: String = null
}
class filter_ref_test_1 extends Dto {
  var son_count: java.lang.Integer = null
  var daughter_count: java.lang.Integer = null
}
class filter_ref_test_2 extends Dto {
  var global_male_count: java.lang.Integer = null
  var global_female_count: java.lang.Integer = null
}
class filter_with_field_ref_test_1 extends Dto {
  var full_name: String = null
}
class filter_with_field_ref_test_2 extends Dto {
  var full_name: String = null
}
class filter_with_field_ref_test_3 extends Dto {
  var full_name: String = null
}
class filter_with_field_ref_test_4 extends Dto {
  var full_name: String = null
}
class filter_with_field_ref_test_5 extends Dto {
  var father_full_name: String = null
}
class filter_with_field_ref_test_6 extends Dto {
  var full_name: String = null
}
class filter_with_field_ref_test_7 extends Dto {
  var full_name: String = null
}
class filter_with_resolver_test_1 extends Dto {
  var name: String = null
}
class filter_with_resolver_test_2 extends Dto {
  var name: String = null
}
class filter_with_resolver_test_3_a extends Dto {
  var name: String = null
}
class filter_with_resolver_test_3_b extends Dto {
  var name: String = null
}
class filter_with_resolver_test_4 extends Dto {
  var name: String = null
}
class generated_scala_traits_test_bank_1 extends Dto {
  var id: java.lang.Integer = null
  var code: String = null
}
class guideline extends DtoWithId {
  var id: java.lang.Long = null
  var description: String = null
  var category: String = null
  var criteria: List[guideline_criteria] = Nil
}
class guideline_criteria extends DtoWithId {
  var id: java.lang.Long = null
  var decimal_value: scala.math.BigDecimal = null
}
class json_test_any extends DtoWithId {
  var id: java.lang.Long = null
  var value: String = null
}
class json_test_array extends DtoWithId {
  var id: java.lang.Long = null
  var children: List[json_test_array_children] = Nil
}
class json_test_array_children extends DtoWithId {
  var id: java.lang.Long = null
  var string: String = null
}
class json_test_array_resolve extends DtoWithId {
  var id: java.lang.Long = null
  var children: List[json_test_array_resolve_children] = Nil
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_value(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{:children}"""(env.withParams(this.toMap))
      .unique[String]
  }
}
object json_test_array_resolve {
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_value(children: json_test_array_resolve_children)(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{:children}"""(env.withParams(Map("children" -> Option(children).map(_.toMap).orNull)))
      .unique[String]
  }
}
class json_test_array_resolve_children extends DtoWithId {
  var id: java.lang.Long = null
  var string: String = null
}
class json_test_types extends DtoWithId {
  var id: java.lang.Long = null
  var child: json_test_types_child = null
}
class json_test_types_child extends DtoWithId {
  var id: java.lang.Long = null
  var long: java.lang.Long = null
  var string: String = null
  var date: java.time.LocalDate = null
  var time: java.time.LocalTime = null
  var date_time: java.time.LocalDateTime = null
  var timetz: java.time.OffsetTime = null
  var timestamptz: java.time.OffsetDateTime = null
  var sql_date: java.sql.Date = null
  var sql_time: java.sql.Time = null
  var sql_date_time: java.sql.Timestamp = null
  var instant: java.time.Instant = null
  var offset_date_time: java.time.OffsetDateTime = null
  var zoned_date_time: java.time.ZonedDateTime = null
  var int: java.lang.Integer = null
  var short: java.lang.Short = null
  var bigint: scala.math.BigInt = null
  var double: java.lang.Double = null
  var decimal: scala.math.BigDecimal = null
  var boolean: java.lang.Boolean = null
  var bytes: Array[Byte] = null
  var json: String = null
  var long_arr: List[java.lang.Long] = Nil
  var string_arr: List[String] = Nil
  var date_arr: List[java.time.LocalDate] = Nil
  var time_arr: List[java.time.LocalTime] = Nil
  var date_time_arr: List[java.time.LocalDateTime] = Nil
  var timetz_arr: List[java.time.OffsetTime] = Nil
  var timestamptz_arr: List[java.time.OffsetDateTime] = Nil
  var int_arr: List[java.lang.Integer] = Nil
  var short_arr: List[java.lang.Short] = Nil
  var bigint_arr: List[scala.math.BigInt] = Nil
  var double_arr: List[java.lang.Double] = Nil
  var decimal_arr: List[scala.math.BigDecimal] = Nil
  var boolean_arr: List[java.lang.Boolean] = Nil
  var child: types_test_child = null
  var children: List[types_test_child] = Nil
}
class male extends DtoWithId {
  var id: java.lang.Long = null
  var name: String = null
  var sex: String = null
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_sex(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{'M'}"""(env.withParams(this.toMap))
      .unique[String]
  }
}
object male {
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_sex(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{'M'}"""(env.withParams(Map.empty))
      .unique[String]
  }
}
class mother extends DtoWithId {
  var id: java.lang.Long = null
  var name: String = null
  var sex: String = null
  var daughters: List[mother_daughters] = Nil
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_sex(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{'F'}"""(env.withParams(this.toMap))
      .unique[String]
  }
}
object mother {
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_sex(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{'F'}"""(env.withParams(Map.empty))
      .unique[String]
  }
}
class mother_daughters extends Dto {
  var name: String = null
  var sex: String = null
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_sex(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{'F'}"""(env.withParams(this.toMap))
      .unique[String]
  }
}
object mother_daughters {
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_sex(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{'F'}"""(env.withParams(Map.empty))
      .unique[String]
  }
}
class nested_column_extra extends Dto {
  var c: String = null
}
class nested_column_parent extends DtoWithId {
  var id: java.lang.Long = null
  var payload: nested_column_payload = null
  var extra: nested_column_extra = null
}
class nested_column_payload extends Dto {
  var a: String = null
  var b: String = null
}
class nested_resolver_test_1 extends Dto {
  var other_field: String = null
  var mother: String = null
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_mother_id(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(coalesce(:mother::text, :other_field::text), array(person;person[person.father_id]person father?[person.name || ' ' || person.surname || ' of ' || father.name || ' (#7)' = :mother & person.father_id = checked_resolve(:other_field::text, array(person p1;p1[p1.father_id]person father?[:other_field = p1.name || ' ' || p1.surname || ' of ' || father.name || ' (#8)']{p1.id}@(2)), 'Failed to identify value of "other_field" (from person_multitable_choice_resolver_implied_1) - ' || coalesce(:other_field::text, 'null'))]{person.id}@(2)), 'Failed to identify value of "mother" (from nested_resolver_test_1) - ' || concat_ws(', ', coalesce(:mother::text, 'null'), coalesce(:other_field::text, 'null')))}"""(env.withParams(this.toMap))
      .unique[java.lang.Long]
  }
}
object nested_resolver_test_1 {
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_mother_id(mother: String, other_field: String)(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(coalesce(:mother::text, :other_field::text), array(person;person[person.father_id]person father?[person.name || ' ' || person.surname || ' of ' || father.name || ' (#7)' = :mother & person.father_id = checked_resolve(:other_field::text, array(person p1;p1[p1.father_id]person father?[:other_field = p1.name || ' ' || p1.surname || ' of ' || father.name || ' (#8)']{p1.id}@(2)), 'Failed to identify value of "other_field" (from person_multitable_choice_resolver_implied_1) - ' || coalesce(:other_field::text, 'null'))]{person.id}@(2)), 'Failed to identify value of "mother" (from nested_resolver_test_1) - ' || concat_ws(', ', coalesce(:mother::text, 'null'), coalesce(:other_field::text, 'null')))}"""(env.withParams(Map("mother" -> mother, "other_field" -> other_field)))
      .unique[java.lang.Long]
  }
}
class noid_test extends DtoWithId {
  var id: java.lang.Long = null
  var nm: String = null
}
class noid_test_2 extends Dto {
  var no_id: java.lang.Long = null
  var no_nm: String = null
}
class optional_params_resolver_test_1 extends DtoWithId {
  var id: java.lang.Long = null
  var mother_id: java.lang.Long = null
  var father_id: java.lang.Long = null
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_mother_id(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{coalesce(if_defined_or_else(:mother_id?, :mother_id::bigint, :father_id::bigint), if_defined_or_else(:id?, :id?::bigint, -1))}"""(env.withParams(this.toMap))
      .unique[java.lang.Long]
  }
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_father_id(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(coalesce(:father_id::text, if_defined_or_else(:mother_id?, :mother_id?::text, null), if_defined_or_else(:id?, :id?::text, null)), array(person[id = coalesce(:father_id, if_defined_or_else(:mother_id?, :mother_id, null), if_defined_or_else(:id?, :id?, null))]{id}@(2)), 'Failed to identify value of "father_id" (from optional_params_resolver_test_1) - ' || concat_ws(', ', coalesce(:father_id::text, 'null'), if_defined_or_else(:mother_id?, coalesce(:mother_id?::text, 'null'), '[missing]'), if_defined_or_else(:id?, coalesce(:id?::text, 'null'), '[missing]')))}"""(env.withParams(this.toMap))
      .unique[java.lang.Long]
  }
}
object optional_params_resolver_test_1 {
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_mother_id(mother_id: Option[java.lang.Long], father_id: java.lang.Long, id: Option[java.lang.Long])(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{coalesce(if_defined_or_else(:mother_id?, :mother_id::bigint, :father_id::bigint), if_defined_or_else(:id?, :id?::bigint, -1))}"""(env.withParams(Map("father_id" -> father_id) ++ List(Option(mother_id).filter(_.nonEmpty).map(_.get).map(v => "mother_id" -> v), Option(id).filter(_.nonEmpty).map(_.get).map(v => "id" -> v)).filter(_.nonEmpty).map(_.get).toMap))
      .unique[java.lang.Long]
  }
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_father_id(father_id: java.lang.Long, mother_id: Option[java.lang.Long], id: Option[java.lang.Long])(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(coalesce(:father_id::text, if_defined_or_else(:mother_id?, :mother_id?::text, null), if_defined_or_else(:id?, :id?::text, null)), array(person[id = coalesce(:father_id, if_defined_or_else(:mother_id?, :mother_id, null), if_defined_or_else(:id?, :id?, null))]{id}@(2)), 'Failed to identify value of "father_id" (from optional_params_resolver_test_1) - ' || concat_ws(', ', coalesce(:father_id::text, 'null'), if_defined_or_else(:mother_id?, coalesce(:mother_id?::text, 'null'), '[missing]'), if_defined_or_else(:id?, coalesce(:id?::text, 'null'), '[missing]')))}"""(env.withParams(Map("father_id" -> father_id) ++ List(Option(mother_id).filter(_.nonEmpty).map(_.get).map(v => "mother_id" -> v), Option(id).filter(_.nonEmpty).map(_.get).map(v => "id" -> v)).filter(_.nonEmpty).map(_.get).toMap))
      .unique[java.lang.Long]
  }
}
class organization_account_key_test extends Dto {
  var organization_id: java.lang.Long = null
  var number: String = null
  var balance: scala.math.BigDecimal = null
}
class organization_account_key_test_2 extends Dto {
  var balance: scala.math.BigDecimal = null
}
class organization_account_key_test_3 extends Dto {
  var number: String = null
  var balance: scala.math.BigDecimal = null
  var organization: organization_account_key_test_3_organization = null
}
class organization_account_key_test_3_organization extends Dto {
  var name: String = null
}
class organization_account_optional_fields_test extends DtoWithId {
  var id: java.lang.Long = null
  var number: Option[String] = None
  var balance: Option[scala.math.BigDecimal] = None
  var organization: Option[organization_account_optional_fields_test_organization] = None
}
class organization_account_optional_fields_test_organization extends Dto {
  var name: String = null
}
class organization_child_collapse_test extends DtoWithId {
  var id: java.lang.Long = null
  var name: String = null
  var accounts: String = null
}
class organization_child_expand_test extends DtoWithId {
  var id: java.lang.Long = null
  var name: String = null
  var accounts: List[organization_child_expand_test_accounts] = Nil
}
class organization_child_expand_test_accounts extends DtoWithId {
  var id: java.lang.Long = null
  var number: String = null
  var balance: String = null
}
class organization_joins_key_test_code extends DtoWithId {
  var id: java.lang.Long = null
  var name: String = null
}
class organization_joins_key_test_id extends DtoWithId {
  var id: java.lang.Long = null
  var name: String = null
}
class organization_key_test extends Dto {
  var name: String = null
  var main_account: organization_key_test_main_account = null
  var accounts: List[organization_key_test_accounts] = Nil
}
class organization_key_test_accounts extends Dto {
  var number: String = null
  var balance: scala.math.BigDecimal = null
}
class organization_key_test_main_account extends Dto {
  var number: String = null
  var balance: scala.math.BigDecimal = null
}
class organization_no_field_key_test_1 extends Dto {
  var main_account_id: java.lang.Long = null
}
class organization_optional_fields_test extends Dto {
  var name: String = null
  var accounts: Option[List[organization_optional_fields_test_accounts]] = None
}
class organization_optional_fields_test_accounts extends Dto {
  var number: String = null
  var balance: scala.math.BigDecimal = null
}
class organization_readonly_children_test extends organization_key_test with Dto {
  var name: String = null
  var main_account: organization_key_test_main_account = null
  // override var accounts: List[organization_key_test_accounts] = Nil
}
class organization_ref_only_update_legacy_test extends Dto {
  var name: String = null
  var main_account: organization_ref_only_update_legacy_test_main_account = null
}
class organization_ref_only_update_legacy_test_main_account extends Dto {
  var number: String = null
  var balance: scala.math.BigDecimal = null
}
class organization_ref_only_update_test extends Dto {
  var name: String = null
  var main_account: organization_ref_only_update_test_main_account = null
}
class organization_ref_only_update_test_main_account extends Dto {
  var number: String = null
  var balance: scala.math.BigDecimal = null
}
class organization_with_accounts extends DtoWithId {
  var id: java.lang.Long = null
  var name: String = null
  var main_account: String = null
  var accounts: List[organization_with_accounts_accounts] = Nil
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_main_account_id(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(:main_account, array(organization_account[number = :main_account]{id}@(2)), 'Failed to identify value of "main_account" (from organization_with_accounts) - ' || coalesce(:main_account::text, 'null'))}"""(env.withParams(this.toMap))
      .unique[java.lang.Long]
  }
}
object organization_with_accounts {
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_main_account_id(main_account: String)(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(:main_account, array(organization_account[number = :main_account]{id}@(2)), 'Failed to identify value of "main_account" (from organization_with_accounts) - ' || coalesce(:main_account::text, 'null'))}"""(env.withParams(Map("main_account" -> main_account)))
      .unique[java.lang.Long]
  }
}
class organization_with_accounts_accounts extends DtoWithId {
  var id: java.lang.Long = null
  var number: String = null
  var balance: scala.math.BigDecimal = null
}
class organization_with_accounts_and_key extends DtoWithId {
  var id: java.lang.Long = null
  var name: String = null
  var main_account: String = null
  var accounts: List[organization_with_accounts_and_key_accounts] = Nil
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_main_account_id(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(:main_account, array(organization_account[number = :main_account]{id}@(2)), 'Failed to identify value of "main_account" (from organization_with_accounts_and_key) - ' || coalesce(:main_account::text, 'null'))}"""(env.withParams(this.toMap))
      .unique[java.lang.Long]
  }
}
object organization_with_accounts_and_key {
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_main_account_id(main_account: String)(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(:main_account, array(organization_account[number = :main_account]{id}@(2)), 'Failed to identify value of "main_account" (from organization_with_accounts_and_key) - ' || coalesce(:main_account::text, 'null'))}"""(env.withParams(Map("main_account" -> main_account)))
      .unique[java.lang.Long]
  }
}
class organization_with_accounts_and_key_accounts extends DtoWithId {
  var id: java.lang.Long = null
  var number: String = null
  var balance: scala.math.BigDecimal = null
}
class organization_with_facts extends DtoWithId {
  var id: java.lang.Long = null
  var name: String = null
  var actual_address: address = null
  var legal_address: address = null
}
class person extends DtoWithId {
  var id: java.lang.Long = null
  var name: String = null
  var surname: String = null
  var sex: String = null
  var mother_id: java.lang.Long = null
  var father_id: java.lang.Long = null
}
class person_2 extends DtoWithId {
  var id: java.lang.Long = null
  var full_name: String = null
  var notes: String = null
}
class person_2_ch extends DtoWithId {
  var id: java.lang.Long = null
  var full_name: String = null
  var children: person_2_ch_children = null
}
class person_2_ch_children extends DtoWithId {
  var id: java.lang.Long = null
  var full_name: String = null
}
class person_accounts_2 extends DtoWithId {
  var id: java.lang.Long = null
  var accounts: List[person_accounts_2_accounts] = Nil
}
class person_accounts_2_accounts extends Dto {
  var account_name: String = null
}
class person_and_car_01 extends DtoWithId {
  var id: java.lang.Long = null
  var name: String = null
  var car_name: String = null
}
class person_and_car_02 extends DtoWithId {
  var id: java.lang.Long = null
  var name: String = null
  var car_name: String = null
}
class person_and_car_03 extends DtoWithId {
  var id: java.lang.Long = null
  var name: String = null
  var car_name: String = null
}
class person_and_car_04 extends DtoWithId {
  var id: java.lang.Long = null
  var name: String = null
  var car_name: String = null
}
class person_and_car_05 extends DtoWithId {
  var id: java.lang.Long = null
  var name: String = null
  var car_name: String = null
}
class person_and_car_06 extends DtoWithId {
  var id: java.lang.Long = null
  var name: String = null
  var car_name: String = null
}
class person_and_car_07 extends DtoWithId {
  var id: java.lang.Long = null
  var name: String = null
  var car_name: String = null
}
class person_and_car_08 extends DtoWithId {
  var id: java.lang.Long = null
  var name: String = null
  var car_name: String = null
}
class person_and_car_09 extends DtoWithId {
  var id: java.lang.Long = null
  var name: String = null
  var car_name: String = null
}
class person_and_car_10 extends DtoWithId {
  var id: java.lang.Long = null
  var name: String = null
  var car_name: String = null
}
class person_and_car_11 extends DtoWithId {
  var id: java.lang.Long = null
  var name: String = null
  var cars: List[String] = Nil
  var car_ids: List[java.lang.Integer] = Nil
}
class person_and_car_12 extends DtoWithId {
  var id: java.lang.Long = null
  var name: String = null
  var cars: List[String] = Nil
  var car_ids: List[java.lang.Integer] = Nil
}
class person_choice_resolver_implied extends Dto {
  var full_name: String = null
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_id(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(:full_name, array(person[name || ' ' || surname || ' (#2)' = :full_name]{person.id}@(2)), 'Failed to identify value of "full_name" (from person_choice_resolver_implied) - ' || coalesce(:full_name::text, 'null'))}"""(env.withParams(this.toMap))
      .unique[java.lang.Long]
  }
}
object person_choice_resolver_implied {
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_id(full_name: String)(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(:full_name, array(person[name || ' ' || surname || ' (#2)' = :full_name]{person.id}@(2)), 'Failed to identify value of "full_name" (from person_choice_resolver_implied) - ' || coalesce(:full_name::text, 'null'))}"""(env.withParams(Map("full_name" -> full_name)))
      .unique[java.lang.Long]
  }
}
class person_choice_resolver_provided extends Dto {
  var full_name: String = null
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_id(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(:full_name, array(person[name || ' ' || surname || ' (#4)' = :full_name]{id}@(2)), 'Failed to identify value of "full_name" (from person_choice_resolver_provided) - ' || coalesce(:full_name::text, 'null'))}"""(env.withParams(this.toMap))
      .unique[java.lang.Long]
  }
}
object person_choice_resolver_provided {
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_id(full_name: String)(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(:full_name, array(person[name || ' ' || surname || ' (#4)' = :full_name]{id}@(2)), 'Failed to identify value of "full_name" (from person_choice_resolver_provided) - ' || coalesce(:full_name::text, 'null'))}"""(env.withParams(Map("full_name" -> full_name)))
      .unique[java.lang.Long]
  }
}
class person_choice_without_resolver extends Dto {
  var full_name: String = null
}
class person_father_save extends Dto {
  var name: String = null
  var sex: String = null
  var sponsor: person_father_save_sponsor = null
}
class person_father_save_sponsor extends Dto {
  var name: String = null
  var sex: String = null
}
class person_from_multiple_db_1 extends DtoWithId {
  var id: java.lang.Long = null
  var name: String = null
  var surname: String = null
  var other_db_person: person_from_multiple_db_1_other_db_person = null
  var distraction: List[person_from_multiple_db_1_distraction] = Nil
}
class person_from_multiple_db_1_distraction extends Dto {
  var any: String = null
}
class person_from_multiple_db_1_other_db_person extends Dto {
  var full_name: String = null
}
class person_from_multiple_db_2 extends DtoWithId {
  var id: java.lang.Long = null
  var full_name: String = null
  var other_db_person: person_from_multiple_db_2_other_db_person = null
}
class person_from_multiple_db_2_other_db_person extends Dto {
  var name: String = null
  var surname: String = null
}
class person_info extends Dto {
  var name: String = null
  var surname: String = null
  var sex: String = null
  var mother_name: String = null
  var father_name: String = null
  var maternal_grandmother: String = null
  var maternal_grandfather: String = null
  var paternal_grandmother: String = null
  var paternal_grandfather: String = null
  var children: List[person_name] = Nil
  var father: person_info_father = null
}
class person_info_alt extends Dto {
  var name: String = null
  var surname: String = null
  var sex: String = null
  var mother_name: String = null
  var father_name: String = null
  var maternal_grandmother: String = null
  var maternal_grandfather: String = null
  var paternal_grandmother: String = null
  var paternal_grandfather: String = null
  var children: List[person_info_alt_children] = Nil
  var father: person_info_alt_father = null
}
class person_info_alt_children extends Dto {
  var name: String = null
}
class person_info_alt_father extends Dto {
  var name: String = null
  var surname: String = null
}
class person_info_father extends Dto {
  var name: String = null
  var surname: String = null
}
class person_multifield_choice_resolver_implied extends Dto {
  var name: String = null
  var full_name: String = null
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_id(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(:full_name, array(person[name || ' ' || surname || ' (#5)' = :full_name]{person.id}@(2)), 'Failed to identify value of "full_name" (from person_multifield_choice_resolver_implied) - ' || coalesce(:full_name::text, 'null'))}"""(env.withParams(this.toMap))
      .unique[java.lang.Long]
  }
}
object person_multifield_choice_resolver_implied {
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_id(full_name: String)(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(:full_name, array(person[name || ' ' || surname || ' (#5)' = :full_name]{person.id}@(2)), 'Failed to identify value of "full_name" (from person_multifield_choice_resolver_implied) - ' || coalesce(:full_name::text, 'null'))}"""(env.withParams(Map("full_name" -> full_name)))
      .unique[java.lang.Long]
  }
}
class person_multifield_choice_resolver_provided extends Dto {
  var name: String = null
  var full_name: String = null
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_id(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(:full_name, array(person[name || ' ' || surname || ' (#7)' = :full_name]{id}@(2)), 'Failed to identify value of "full_name" (from person_multifield_choice_resolver_provided) - ' || coalesce(:full_name::text, 'null'))}"""(env.withParams(this.toMap))
      .unique[java.lang.Long]
  }
}
object person_multifield_choice_resolver_provided {
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_id(full_name: String)(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(:full_name, array(person[name || ' ' || surname || ' (#7)' = :full_name]{id}@(2)), 'Failed to identify value of "full_name" (from person_multifield_choice_resolver_provided) - ' || coalesce(:full_name::text, 'null'))}"""(env.withParams(Map("full_name" -> full_name)))
      .unique[java.lang.Long]
  }
}
class person_multitable_choice_resolver_implied_1 extends Dto {
  var full_name: String = null
}
class person_multitable_choice_resolver_implied_2 extends Dto {
  var full_name: String = null
}
class person_name extends Dto {
  var name: String = null
}
class person_parent_ref_test_1 extends DtoWithId {
  var id: java.lang.Long = null
  var name: String = null
  var surname: String = null
  var sex: String = null
  var children: List[person_parent_ref_test_1_children] = Nil
}
class person_parent_ref_test_1_children extends Dto {
  var name: String = null
  var mother_full_name: String = null
}
class person_recursive_test_1 extends DtoWithId {
  var id: java.lang.Long = null
  var name: String = null
  var surname: String = null
  var sex: String = null
  var mother: person_recursive_test_1 = null
}
class person_recursive_test_2 extends DtoWithId {
  var id: java.lang.Long = null
  var name: String = null
  var surname: String = null
  var sex: String = null
  var children: List[person_recursive_test_2] = Nil
}
class person_with_complex_type_resolvers_1 extends DtoWithId {
  var id: java.lang.Long = null
  var name: String = null
  var surname: String = null
  var sex: String = null
  var mother: person_with_complex_type_resolvers_1_mother = null
  var father: person_with_complex_type_resolvers_1_father = null
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_mother_id(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(coalesce(:mother.name::text, :mother.surname::text), array(person[name = :mother.name & surname = :mother.surname]{id}@(2)), 'Failed to identify value of "mother" (from person_with_complex_type_resolvers_1) - ' || concat_ws(', ', coalesce(:mother.name::text, 'null'), coalesce(:mother.surname::text, 'null')))}"""(env.withParams(this.toMap))
      .unique[java.lang.Long]
  }
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_father_id(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(coalesce(:father.name::text, :father.surname::text), array(person[name = :father.name & surname = :father.surname]{id}@(2)), 'Failed to identify value of "father" (from person_with_complex_type_resolvers_1) - ' || concat_ws(', ', coalesce(:father.name::text, 'null'), coalesce(:father.surname::text, 'null')))}"""(env.withParams(this.toMap))
      .unique[java.lang.Long]
  }
}
object person_with_complex_type_resolvers_1 {
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_mother_id(mother: person_with_complex_type_resolvers_1_mother)(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(coalesce(:mother.name::text, :mother.surname::text), array(person[name = :mother.name & surname = :mother.surname]{id}@(2)), 'Failed to identify value of "mother" (from person_with_complex_type_resolvers_1) - ' || concat_ws(', ', coalesce(:mother.name::text, 'null'), coalesce(:mother.surname::text, 'null')))}"""(env.withParams(Map("mother" -> Option(mother).map(_.toMap).orNull)))
      .unique[java.lang.Long]
  }
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_father_id(father: person_with_complex_type_resolvers_1_father)(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(coalesce(:father.name::text, :father.surname::text), array(person[name = :father.name & surname = :father.surname]{id}@(2)), 'Failed to identify value of "father" (from person_with_complex_type_resolvers_1) - ' || concat_ws(', ', coalesce(:father.name::text, 'null'), coalesce(:father.surname::text, 'null')))}"""(env.withParams(Map("father" -> Option(father).map(_.toMap).orNull)))
      .unique[java.lang.Long]
  }
}
class person_with_complex_type_resolvers_1_father extends Dto {
  var name: String = null
  var surname: String = null
  var sex: String = null
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_sex(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{coalesce(:sex, 'M')}"""(env.withParams(this.toMap))
      .unique[String]
  }
}
object person_with_complex_type_resolvers_1_father {
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_sex(sex: String)(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{coalesce(:sex, 'M')}"""(env.withParams(Map("sex" -> sex)))
      .unique[String]
  }
}
class person_with_complex_type_resolvers_1_mother extends Dto {
  var name: String = null
  var surname: String = null
  var sex: String = null
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_sex(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{coalesce(:sex, 'F')}"""(env.withParams(this.toMap))
      .unique[String]
  }
}
object person_with_complex_type_resolvers_1_mother {
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_sex(sex: String)(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{coalesce(:sex, 'F')}"""(env.withParams(Map("sex" -> sex)))
      .unique[String]
  }
}
class person_with_complex_type_resolvers_2 extends DtoWithId {
  var id: java.lang.Long = null
  var name: String = null
  var surname: String = null
  var sex: String = null
  var father: person_with_complex_type_resolvers_2_father = null
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_father_id(`[APPLY OTHER]`: Map[String, Any] => Map[String, Any])(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(coalesce(:father.name::text, :father.surname::text, if_defined_or_else(:father.is_resolver_disabled?, :father.is_resolver_disabled?::text, null)), array(person[name = :father.name & surname = :father.surname & !:father.is_resolver_disabled?]{id}@(2)), 'Failed to identify value of "father" (from person_with_complex_type_resolvers_2) - ' || concat_ws(', ', coalesce(:father.name::text, 'null'), coalesce(:father.surname::text, 'null'), if_defined_or_else(:father.is_resolver_disabled?, coalesce(:father.is_resolver_disabled?::text, 'null'), '[missing]')))}"""(env.withParams(`[APPLY OTHER]`(this.toMap)))
      .unique[java.lang.Long]
  }
}
object person_with_complex_type_resolvers_2 {
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_father_id(father: person_with_complex_type_resolvers_2_father, `[APPLY OTHER]`: Map[String, Any] => Map[String, Any])(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(coalesce(:father.name::text, :father.surname::text, if_defined_or_else(:father.is_resolver_disabled?, :father.is_resolver_disabled?::text, null)), array(person[name = :father.name & surname = :father.surname & !:father.is_resolver_disabled?]{id}@(2)), 'Failed to identify value of "father" (from person_with_complex_type_resolvers_2) - ' || concat_ws(', ', coalesce(:father.name::text, 'null'), coalesce(:father.surname::text, 'null'), if_defined_or_else(:father.is_resolver_disabled?, coalesce(:father.is_resolver_disabled?::text, 'null'), '[missing]')))}"""(env.withParams(`[APPLY OTHER]`(Map("father" -> Option(father).map(_.toMap).orNull))))
      .unique[java.lang.Long]
  }
}
class person_with_complex_type_resolvers_2_father extends Dto {
  var name: String = null
  var surname: String = null
  var sex: String = null
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_sex(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{coalesce(:sex, 'M')}"""(env.withParams(this.toMap))
      .unique[String]
  }
}
object person_with_complex_type_resolvers_2_father {
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_sex(sex: String)(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{coalesce(:sex, 'M')}"""(env.withParams(Map("sex" -> sex)))
      .unique[String]
  }
}
class person_with_parents_1 extends DtoWithId {
  var id: java.lang.Long = null
  var name: String = null
  var surname: String = null
  var sex: String = null
  var mother: person_with_parents_1_mother = null
  var father: person_with_parents_1_father = null
}
class person_with_parents_1_father extends DtoWithId {
  var id: java.lang.Long = null
  var name: String = null
  var surname: String = null
  var sex: String = null
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_sex(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{coalesce(:sex, 'M')}"""(env.withParams(this.toMap))
      .unique[String]
  }
}
object person_with_parents_1_father {
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_sex(sex: String)(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{coalesce(:sex, 'M')}"""(env.withParams(Map("sex" -> sex)))
      .unique[String]
  }
}
class person_with_parents_1_mother extends DtoWithId {
  var id: java.lang.Long = null
  var name: String = null
  var surname: String = null
  var sex: String = null
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_sex(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{coalesce(:sex, 'F')}"""(env.withParams(this.toMap))
      .unique[String]
  }
}
object person_with_parents_1_mother {
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_sex(sex: String)(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{coalesce(:sex, 'F')}"""(env.withParams(Map("sex" -> sex)))
      .unique[String]
  }
}
class ref_expression_test_person_2b extends DtoWithId {
  var id: java.lang.Long = null
  var mother: String = null
  var father: String = null
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_mother_id(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(:mother, array(person[name || ' ' || surname || ' (#1)' = :mother]{person.id}@(2)), 'Failed to identify value of "mother" (from ref_expression_test_person_2b) - ' || coalesce(:mother::text, 'null'))}"""(env.withParams(this.toMap))
      .unique[java.lang.Long]
  }
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_father_id(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(:father, array(person[name || ' ' || surname || ' (#1)' = :father]{person.id}@(2)), 'Failed to identify value of "father" (from ref_expression_test_person_2b) - ' || coalesce(:father::text, 'null'))}"""(env.withParams(this.toMap))
      .unique[java.lang.Long]
  }
}
object ref_expression_test_person_2b {
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_mother_id(mother: String)(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(:mother, array(person[name || ' ' || surname || ' (#1)' = :mother]{person.id}@(2)), 'Failed to identify value of "mother" (from ref_expression_test_person_2b) - ' || coalesce(:mother::text, 'null'))}"""(env.withParams(Map("mother" -> mother)))
      .unique[java.lang.Long]
  }
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_father_id(father: String)(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(:father, array(person[name || ' ' || surname || ' (#1)' = :father]{person.id}@(2)), 'Failed to identify value of "father" (from ref_expression_test_person_2b) - ' || coalesce(:father::text, 'null'))}"""(env.withParams(Map("father" -> father)))
      .unique[java.lang.Long]
  }
}
class ref_expression_test_person_2c extends DtoWithId {
  var id: java.lang.Long = null
  var mother: String = null
  var father: String = null
}
class ref_test_bank_2 extends Dto {
  var name: String = null
  var country: String = null
}
class ref_test_bank_3 extends Dto {
  var name: String = null
  var country_c3_and_name: String = null
}
class ref_test_bank_4 extends Dto {
  var name: String = null
  var country_c3_and_name: String = null
}
class ref_test_bank_5 extends Dto {
  var name: String = null
  var country_c3_and_name: String = null
}
class ref_test_bank_6 extends Dto {
  var name: String = null
  var country_c3_and_name: String = null
}
class resolver_alias_clash_test_person_7_a extends Dto {
  var mother: String = null
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_mother_id(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(:mother, array(person;person[person.father_id]person father?[person.name || ' ' || person.surname || ' of ' || father.name || ' (#7)' = :mother]{person.id}@(2)), 'Failed to identify value of "mother" (from resolver_alias_clash_test_person_7_a) - ' || coalesce(:mother::text, 'null'))}"""(env.withParams(this.toMap))
      .unique[java.lang.Long]
  }
}
object resolver_alias_clash_test_person_7_a {
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_mother_id(mother: String)(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(:mother, array(person;person[person.father_id]person father?[person.name || ' ' || person.surname || ' of ' || father.name || ' (#7)' = :mother]{person.id}@(2)), 'Failed to identify value of "mother" (from resolver_alias_clash_test_person_7_a) - ' || coalesce(:mother::text, 'null'))}"""(env.withParams(Map("mother" -> mother)))
      .unique[java.lang.Long]
  }
}
class resolver_alias_clash_test_person_8_a extends Dto {
  var mother: String = null
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_mother_id(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(:mother, array(person p1;p1[p1.father_id]person father?[p1.name || ' ' || p1.surname || ' of ' || father.name || ' (#8)' = :mother]{p1.id}@(2)), 'Failed to identify value of "mother" (from resolver_alias_clash_test_person_8_a) - ' || coalesce(:mother::text, 'null'))}"""(env.withParams(this.toMap))
      .unique[java.lang.Long]
  }
}
object resolver_alias_clash_test_person_8_a {
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_mother_id(mother: String)(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(:mother, array(person p1;p1[p1.father_id]person father?[p1.name || ' ' || p1.surname || ' of ' || father.name || ' (#8)' = :mother]{p1.id}@(2)), 'Failed to identify value of "mother" (from resolver_alias_clash_test_person_8_a) - ' || coalesce(:mother::text, 'null'))}"""(env.withParams(Map("mother" -> mother)))
      .unique[java.lang.Long]
  }
}
class resolver_alias_clash_test_person_8_b extends Dto {
  var mother: String = null
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_mother_id(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(:mother, array(person p1;p1[p1.father_id]person father?[p1.name || ' ' || p1.surname || ' of ' || father.name || ' (#8)' = :mother]{p1.id}@(2)), 'Failed to identify value of "mother" (from resolver_alias_clash_test_person_8_b) - ' || coalesce(:mother::text, 'null'))}"""(env.withParams(this.toMap))
      .unique[java.lang.Long]
  }
}
object resolver_alias_clash_test_person_8_b {
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_mother_id(mother: String)(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(:mother, array(person p1;p1[p1.father_id]person father?[p1.name || ' ' || p1.surname || ' of ' || father.name || ' (#8)' = :mother]{p1.id}@(2)), 'Failed to identify value of "mother" (from resolver_alias_clash_test_person_8_b) - ' || coalesce(:mother::text, 'null'))}"""(env.withParams(Map("mother" -> mother)))
      .unique[java.lang.Long]
  }
}
class resolver_override_test_01 extends resolver_test_person_11 with DtoWithId {
  // override var name: String = null
  // override var id: java.lang.Long = null
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_name(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(:name, array(person[name = :name]{'X' name}@(2)), 'Failed to identify value of "name" (from resolver_override_test_01) - ' || coalesce(:name::text, 'null'))}"""(env.withParams(this.toMap))
      .unique[String]
  }
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  override def resolve_id(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(:name::text, array(person[name = :name || 'X']{nullif(0, 0) id}@(2)), 'Failed to identify value of "id" (from resolver_override_test_01) - ' || coalesce(:name::text, 'null'))}"""(env.withParams(this.toMap))
      .unique[java.lang.Long]
  }
}
object resolver_override_test_01 {
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_name(name: String)(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(:name, array(person[name = :name]{'X' name}@(2)), 'Failed to identify value of "name" (from resolver_override_test_01) - ' || coalesce(:name::text, 'null'))}"""(env.withParams(Map("name" -> name)))
      .unique[String]
  }
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_id(name: String)(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(:name::text, array(person[name = :name || 'X']{nullif(0, 0) id}@(2)), 'Failed to identify value of "id" (from resolver_override_test_01) - ' || coalesce(:name::text, 'null'))}"""(env.withParams(Map("name" -> name)))
      .unique[java.lang.Long]
  }
}
class resolver_override_test_02 extends resolver_test_person_11 with DtoWithId {
  var name: String = null
  // override var id: java.lang.Long = null
}
class resolver_override_test_03 extends resolver_override_test_02 with DtoWithId {
  var name: String = null
  // override var id: java.lang.Long = null
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  override def resolve_id(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(:name::text, array(person[name = :name || 'Y']{nullif(0, 0) id}@(2)), 'Failed to identify value of "id" (from resolver_override_test_03) - ' || coalesce(:name::text, 'null'))}"""(env.withParams(this.toMap))
      .unique[java.lang.Long]
  }
}
object resolver_override_test_03 {
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_id(name: String)(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(:name::text, array(person[name = :name || 'Y']{nullif(0, 0) id}@(2)), 'Failed to identify value of "id" (from resolver_override_test_03) - ' || coalesce(:name::text, 'null'))}"""(env.withParams(Map("name" -> name)))
      .unique[java.lang.Long]
  }
}
class resolver_override_test_04 extends resolver_override_test_03 with DtoWithId {
  var name: String = null
  // override var id: java.lang.Long = null
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  override def resolve_id(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(coalesce(:name::text, :id::text), array(person[name = :name || :id || 'Z']{nullif(0, 0) id}@(2)), 'Failed to identify value of "id" (from resolver_override_test_04) - ' || concat_ws(', ', coalesce(:name::text, 'null'), coalesce(:id::text, 'null')))}"""(env.withParams(this.toMap))
      .unique[java.lang.Long]
  }
}
object resolver_override_test_04 {
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_id(name: String, id: java.lang.Long)(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(coalesce(:name::text, :id::text), array(person[name = :name || :id || 'Z']{nullif(0, 0) id}@(2)), 'Failed to identify value of "id" (from resolver_override_test_04) - ' || concat_ws(', ', coalesce(:name::text, 'null'), coalesce(:id::text, 'null')))}"""(env.withParams(Map("name" -> name, "id" -> id)))
      .unique[java.lang.Long]
  }
}
class resolver_override_test_05 extends resolver_override_test_04 with DtoWithId {
  var name: String = null
  // override var id: java.lang.Long = null
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_id(unknown_id: java.lang.Long)(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(coalesce(:name::text, :unknown_id::text), array(person[name = :name || :unknown_id]{nullif(0, 0) id}@(2)), 'Failed to identify value of "id" (from resolver_override_test_05) - ' || concat_ws(', ', coalesce(:name::text, 'null'), coalesce(:unknown_id::text, 'null')))}"""(env.withParams(this.toMap ++ Map("unknown_id" -> unknown_id)))
      .unique[java.lang.Long]
  }
}
object resolver_override_test_05 {
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_id(name: String, unknown_id: java.lang.Long)(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(coalesce(:name::text, :unknown_id::text), array(person[name = :name || :unknown_id]{nullif(0, 0) id}@(2)), 'Failed to identify value of "id" (from resolver_override_test_05) - ' || concat_ws(', ', coalesce(:name::text, 'null'), coalesce(:unknown_id::text, 'null')))}"""(env.withParams(Map("name" -> name, "unknown_id" -> unknown_id)))
      .unique[java.lang.Long]
  }
}
class resolver_override_test_06 extends resolver_override_test_05 with DtoWithId {
  var name: String = null
  // override var id: java.lang.Long = null
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  override def resolve_id(other_unknown_id: java.lang.Long)(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(coalesce(:name::text, :other_unknown_id::text), array(person[name = :name || :other_unknown_id]{nullif(0, 0) id}@(2)), 'Failed to identify value of "id" (from resolver_override_test_06) - ' || concat_ws(', ', coalesce(:name::text, 'null'), coalesce(:other_unknown_id::text, 'null')))}"""(env.withParams(this.toMap ++ Map("other_unknown_id" -> other_unknown_id)))
      .unique[java.lang.Long]
  }
}
object resolver_override_test_06 {
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_id(name: String, other_unknown_id: java.lang.Long)(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(coalesce(:name::text, :other_unknown_id::text), array(person[name = :name || :other_unknown_id]{nullif(0, 0) id}@(2)), 'Failed to identify value of "id" (from resolver_override_test_06) - ' || concat_ws(', ', coalesce(:name::text, 'null'), coalesce(:other_unknown_id::text, 'null')))}"""(env.withParams(Map("name" -> name, "other_unknown_id" -> other_unknown_id)))
      .unique[java.lang.Long]
  }
}
class resolver_test_account_1 extends DtoWithId {
  var id: java.lang.Long = null
  var code: String = null
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_bank_id(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(:code, array(bank[code = :code]{id}@(2)), 'Failed to identify value of "code" (from resolver_test_account_1) - ' || coalesce(:code::text, 'null'))}"""(env.withParams(this.toMap))
      .unique[java.lang.Long]
  }
}
object resolver_test_account_1 {
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_bank_id(code: String)(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(:code, array(bank[code = :code]{id}@(2)), 'Failed to identify value of "code" (from resolver_test_account_1) - ' || coalesce(:code::text, 'null'))}"""(env.withParams(Map("code" -> code)))
      .unique[java.lang.Long]
  }
}
class resolver_test_account_2 extends DtoWithId {
  var id: java.lang.Long = null
  var code: String = null
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_bank_id(some_other_variable: String)(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(coalesce(:code::text, :some_other_variable::text), array(bank[code = :code && :some_other_variable]{id}@(2)), 'Failed to identify value of "code" (from resolver_test_account_2) - ' || concat_ws(', ', coalesce(:code::text, 'null'), coalesce(:some_other_variable::text, 'null')))}"""(env.withParams(this.toMap ++ Map("some_other_variable" -> some_other_variable)))
      .unique[java.lang.Long]
  }
}
object resolver_test_account_2 {
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_bank_id(code: String, some_other_variable: String)(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(coalesce(:code::text, :some_other_variable::text), array(bank[code = :code && :some_other_variable]{id}@(2)), 'Failed to identify value of "code" (from resolver_test_account_2) - ' || concat_ws(', ', coalesce(:code::text, 'null'), coalesce(:some_other_variable::text, 'null')))}"""(env.withParams(Map("code" -> code, "some_other_variable" -> some_other_variable)))
      .unique[java.lang.Long]
  }
}
class resolver_test_account_currency_1 extends Dto {
  var account: String = null
  var currency_name: String = null
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_account_id(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(:account, array(account[billing_account = :account]{id}@(2)), 'Failed to identify value of "account" (from resolver_test_account_currency_1) - ' || coalesce(:account::text, 'null'))}"""(env.withParams(this.toMap))
      .unique[java.lang.Long]
  }
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_currency_code(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(:currency_name, array(currency[name = :currency_name]{code}@(2)), 'Failed to identify value of "currency_name" (from resolver_test_account_currency_1) - ' || coalesce(:currency_name::text, 'null'))}"""(env.withParams(this.toMap))
      .unique[String]
  }
}
object resolver_test_account_currency_1 {
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_account_id(account: String)(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(:account, array(account[billing_account = :account]{id}@(2)), 'Failed to identify value of "account" (from resolver_test_account_currency_1) - ' || coalesce(:account::text, 'null'))}"""(env.withParams(Map("account" -> account)))
      .unique[java.lang.Long]
  }
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_currency_code(currency_name: String)(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(:currency_name, array(currency[name = :currency_name]{code}@(2)), 'Failed to identify value of "currency_name" (from resolver_test_account_currency_1) - ' || coalesce(:currency_name::text, 'null'))}"""(env.withParams(Map("currency_name" -> currency_name)))
      .unique[String]
  }
}
class resolver_test_account_self_ref_1 extends Dto {
  var name: String = null
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_id(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(:name, array(account;account/bank?[bank.code || ', ' || bank.name || ', ' || account.id = :name]{account.id}@(2)), 'Failed to identify value of "name" (from resolver_test_account_self_ref_1) - ' || coalesce(:name::text, 'null'))}"""(env.withParams(this.toMap))
      .unique[java.lang.Long]
  }
}
object resolver_test_account_self_ref_1 {
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_id(name: String)(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(:name, array(account;account/bank?[bank.code || ', ' || bank.name || ', ' || account.id = :name]{account.id}@(2)), 'Failed to identify value of "name" (from resolver_test_account_self_ref_1) - ' || coalesce(:name::text, 'null'))}"""(env.withParams(Map("name" -> name)))
      .unique[java.lang.Long]
  }
}
class resolver_test_account_self_ref_2 extends Dto {
  var name: String = null
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_id(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(:name, array(account;account/bank?[bank.code || ', ' || bank.name || ', ' || account.id = :name]{account.id}@(2)), 'Failed to identify value of "name" (from resolver_test_account_self_ref_2) - ' || coalesce(:name::text, 'null'))}"""(env.withParams(this.toMap))
      .unique[java.lang.Long]
  }
}
object resolver_test_account_self_ref_2 {
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_id(name: String)(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(:name, array(account;account/bank?[bank.code || ', ' || bank.name || ', ' || account.id = :name]{account.id}@(2)), 'Failed to identify value of "name" (from resolver_test_account_self_ref_2) - ' || coalesce(:name::text, 'null'))}"""(env.withParams(Map("name" -> name)))
      .unique[java.lang.Long]
  }
}
class resolver_test_bank_1 extends DtoWithId {
  var id: java.lang.Long = null
  var name: String = null
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_name(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{'My bank'}"""(env.withParams(this.toMap))
      .unique[String]
  }
}
object resolver_test_bank_1 {
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_name(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{'My bank'}"""(env.withParams(Map.empty))
      .unique[String]
  }
}
class resolver_test_bank_2 extends DtoWithId {
  var id: java.lang.Long = null
  var name: String = null
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_name(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{:name || ' saved'}"""(env.withParams(this.toMap))
      .unique[String]
  }
}
object resolver_test_bank_2 {
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_name(name: String)(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{:name || ' saved'}"""(env.withParams(Map("name" -> name)))
      .unique[String]
  }
}
class resolver_test_person_1 extends DtoWithId {
  var id: java.lang.Long = null
  var mother: String = null
  var father: String = null
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_mother_id(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(:mother, array(person[name || surname = :mother]{id}@(2)), 'Failed to identify value of "mother" (from resolver_test_person_1) - ' || coalesce(:mother::text, 'null'))}"""(env.withParams(this.toMap))
      .unique[java.lang.Long]
  }
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_father_id(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(:father, array(person[name || surname = :father]{id}@(2)), 'Failed to identify value of "father" (from resolver_test_person_1) - ' || coalesce(:father::text, 'null'))}"""(env.withParams(this.toMap))
      .unique[java.lang.Long]
  }
}
object resolver_test_person_1 {
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_mother_id(mother: String)(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(:mother, array(person[name || surname = :mother]{id}@(2)), 'Failed to identify value of "mother" (from resolver_test_person_1) - ' || coalesce(:mother::text, 'null'))}"""(env.withParams(Map("mother" -> mother)))
      .unique[java.lang.Long]
  }
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_father_id(father: String)(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(:father, array(person[name || surname = :father]{id}@(2)), 'Failed to identify value of "father" (from resolver_test_person_1) - ' || coalesce(:father::text, 'null'))}"""(env.withParams(Map("father" -> father)))
      .unique[java.lang.Long]
  }
}
class resolver_test_person_10 extends DtoWithId {
  var name: String = null
  var id: java.lang.Long = null
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_id(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(:name::text, array(person[name = :name]{id}@(2)), 'Failed to identify value of "id" (from resolver_test_person_10) - ' || coalesce(:name::text, 'null'))}"""(env.withParams(this.toMap))
      .unique[java.lang.Long]
  }
}
object resolver_test_person_10 {
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_id(name: String)(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(:name::text, array(person[name = :name]{id}@(2)), 'Failed to identify value of "id" (from resolver_test_person_10) - ' || coalesce(:name::text, 'null'))}"""(env.withParams(Map("name" -> name)))
      .unique[java.lang.Long]
  }
}
class resolver_test_person_11 extends DtoWithId {
  var name: String = null
  var id: java.lang.Long = null
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_id(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(:name::text, array(person[name = :name]{nullif(0, 0) id}@(2)), 'Failed to identify value of "id" (from resolver_test_person_11) - ' || coalesce(:name::text, 'null'))}"""(env.withParams(this.toMap))
      .unique[java.lang.Long]
  }
}
object resolver_test_person_11 {
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_id(name: String)(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(:name::text, array(person[name = :name]{nullif(0, 0) id}@(2)), 'Failed to identify value of "id" (from resolver_test_person_11) - ' || coalesce(:name::text, 'null'))}"""(env.withParams(Map("name" -> name)))
      .unique[java.lang.Long]
  }
}
class resolver_test_person_12_a extends DtoWithId {
  var id: java.lang.Long = null
  var father: String = null
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_father_id(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(:father, array(person[name = :father & id > :id]{id}@(2)), 'Failed to identify value of "father" (from resolver_test_person_12_a) - ' || coalesce(:father::text, 'null'))}"""(env.withParams(this.toMap))
      .unique[java.lang.Long]
  }
}
object resolver_test_person_12_a {
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_father_id(father: String, id: java.lang.Long)(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(:father, array(person[name = :father & id > :id]{id}@(2)), 'Failed to identify value of "father" (from resolver_test_person_12_a) - ' || coalesce(:father::text, 'null'))}"""(env.withParams(Map("father" -> father, "id" -> id)))
      .unique[java.lang.Long]
  }
}
class resolver_test_person_12_b extends DtoWithId {
  var id: java.lang.Long = null
  var father: String = null
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_father_id(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(:father, array(person[name = :father & :id > 0 & id > :id]{id}@(2)), 'Failed to identify value of "father" (from resolver_test_person_12_b) - ' || coalesce(:father::text, 'null'))}"""(env.withParams(this.toMap))
      .unique[java.lang.Long]
  }
}
object resolver_test_person_12_b {
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_father_id(father: String, id: java.lang.Long)(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(:father, array(person[name = :father & :id > 0 & id > :id]{id}@(2)), 'Failed to identify value of "father" (from resolver_test_person_12_b) - ' || coalesce(:father::text, 'null'))}"""(env.withParams(Map("father" -> father, "id" -> id)))
      .unique[java.lang.Long]
  }
}
class resolver_test_person_12_c extends DtoWithId {
  var id: java.lang.Long = null
  var father: String = null
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_father_id(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(coalesce(:father::text, :id::text), array(person[name = :father & :id > 0 & id > :id]{id}@(2)), 'Failed to identify value of "father" (from resolver_test_person_12_c) - ' || concat_ws(', ', coalesce(:father::text, 'null'), coalesce(:id::text, 'null')))}"""(env.withParams(this.toMap))
      .unique[java.lang.Long]
  }
}
object resolver_test_person_12_c {
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_father_id(father: String, id: java.lang.Long)(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(coalesce(:father::text, :id::text), array(person[name = :father & :id > 0 & id > :id]{id}@(2)), 'Failed to identify value of "father" (from resolver_test_person_12_c) - ' || concat_ws(', ', coalesce(:father::text, 'null'), coalesce(:id::text, 'null')))}"""(env.withParams(Map("father" -> father, "id" -> id)))
      .unique[java.lang.Long]
  }
}
class resolver_test_person_2 extends DtoWithId {
  var id: java.lang.Long = null
  var mother: String = null
  var father: String = null
  var empty_expression_test: String = null
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_father_id(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(:father, array(person[name || ' ' || surname || ' (#1)' = :father]{person.id}@(2)), 'Failed to identify value of "father" (from resolver_test_person_2) - ' || coalesce(:father::text, 'null'))}"""(env.withParams(this.toMap))
      .unique[java.lang.Long]
  }
}
object resolver_test_person_2 {
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_father_id(father: String)(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(:father, array(person[name || ' ' || surname || ' (#1)' = :father]{person.id}@(2)), 'Failed to identify value of "father" (from resolver_test_person_2) - ' || coalesce(:father::text, 'null'))}"""(env.withParams(Map("father" -> father)))
      .unique[java.lang.Long]
  }
}
class resolver_test_person_3 extends DtoWithId {
  var id: java.lang.Long = null
  var mother: String = null
  var father: String = null
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_mother_id(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(:mother, array(person[name || ' ' || surname || ' (#2)' = :mother]{person.id}@(2)), 'Failed to identify value of "mother" (from resolver_test_person_3) - ' || coalesce(:mother::text, 'null'))}"""(env.withParams(this.toMap))
      .unique[java.lang.Long]
  }
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_father_id(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(:father, array(person[name || ' ' || surname || ' (#4)' = :father]{id}@(2)), 'Failed to identify value of "father" (from resolver_test_person_3) - ' || coalesce(:father::text, 'null'))}"""(env.withParams(this.toMap))
      .unique[java.lang.Long]
  }
}
object resolver_test_person_3 {
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_mother_id(mother: String)(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(:mother, array(person[name || ' ' || surname || ' (#2)' = :mother]{person.id}@(2)), 'Failed to identify value of "mother" (from resolver_test_person_3) - ' || coalesce(:mother::text, 'null'))}"""(env.withParams(Map("mother" -> mother)))
      .unique[java.lang.Long]
  }
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_father_id(father: String)(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(:father, array(person[name || ' ' || surname || ' (#4)' = :father]{id}@(2)), 'Failed to identify value of "father" (from resolver_test_person_3) - ' || coalesce(:father::text, 'null'))}"""(env.withParams(Map("father" -> father)))
      .unique[java.lang.Long]
  }
}
class resolver_test_person_4 extends DtoWithId {
  var id: java.lang.Long = null
  var mother: String = null
  var father: String = null
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_mother_id(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{1}"""(env.withParams(this.toMap))
      .unique[java.lang.Long]
  }
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_father_id(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{2}"""(env.withParams(this.toMap))
      .unique[java.lang.Long]
  }
}
object resolver_test_person_4 {
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_mother_id(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{1}"""(env.withParams(Map.empty))
      .unique[java.lang.Long]
  }
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_father_id(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{2}"""(env.withParams(Map.empty))
      .unique[java.lang.Long]
  }
}
class resolver_test_person_5 extends DtoWithId {
  var id: java.lang.Long = null
  var mother: String = null
  var father: String = null
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_mother_id(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(:mother, array(person[name || ' ' || surname || ' (#5)' = :mother]{person.id}@(2)), 'Failed to identify value of "mother" (from resolver_test_person_5) - ' || coalesce(:mother::text, 'null'))}"""(env.withParams(this.toMap))
      .unique[java.lang.Long]
  }
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_father_id(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(:father, array(person[name || ' ' || surname || ' (#7)' = :father]{id}@(2)), 'Failed to identify value of "father" (from resolver_test_person_5) - ' || coalesce(:father::text, 'null'))}"""(env.withParams(this.toMap))
      .unique[java.lang.Long]
  }
}
object resolver_test_person_5 {
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_mother_id(mother: String)(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(:mother, array(person[name || ' ' || surname || ' (#5)' = :mother]{person.id}@(2)), 'Failed to identify value of "mother" (from resolver_test_person_5) - ' || coalesce(:mother::text, 'null'))}"""(env.withParams(Map("mother" -> mother)))
      .unique[java.lang.Long]
  }
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_father_id(father: String)(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(:father, array(person[name || ' ' || surname || ' (#7)' = :father]{id}@(2)), 'Failed to identify value of "father" (from resolver_test_person_5) - ' || coalesce(:father::text, 'null'))}"""(env.withParams(Map("father" -> father)))
      .unique[java.lang.Long]
  }
}
class resolver_test_person_6 extends DtoWithId {
  var id: java.lang.Long = null
  var mother: String = null
  var father: String = null
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_mother_id(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{3}"""(env.withParams(this.toMap))
      .unique[java.lang.Long]
  }
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_father_id(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{4}"""(env.withParams(this.toMap))
      .unique[java.lang.Long]
  }
}
object resolver_test_person_6 {
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_mother_id(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{3}"""(env.withParams(Map.empty))
      .unique[java.lang.Long]
  }
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_father_id(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{4}"""(env.withParams(Map.empty))
      .unique[java.lang.Long]
  }
}
class resolver_test_person_7 extends Dto {
  var mother: String = null
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_mother_id(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(:mother, array(person;person[person.father_id]person father?[person.name || ' ' || person.surname || ' of ' || father.name || ' (#7)' = :mother]{person.id}@(2)), 'Failed to identify value of "mother" (from resolver_test_person_7) - ' || coalesce(:mother::text, 'null'))}"""(env.withParams(this.toMap))
      .unique[java.lang.Long]
  }
}
object resolver_test_person_7 {
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_mother_id(mother: String)(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(:mother, array(person;person[person.father_id]person father?[person.name || ' ' || person.surname || ' of ' || father.name || ' (#7)' = :mother]{person.id}@(2)), 'Failed to identify value of "mother" (from resolver_test_person_7) - ' || coalesce(:mother::text, 'null'))}"""(env.withParams(Map("mother" -> mother)))
      .unique[java.lang.Long]
  }
}
class resolver_test_person_8 extends Dto {
  var mother: String = null
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_mother_id(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(:mother, array(person p1;p1[p1.father_id]person father?[p1.name || ' ' || p1.surname || ' of ' || father.name || ' (#8)' = :mother]{p1.id}@(2)), 'Failed to identify value of "mother" (from resolver_test_person_8) - ' || coalesce(:mother::text, 'null'))}"""(env.withParams(this.toMap))
      .unique[java.lang.Long]
  }
}
object resolver_test_person_8 {
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_mother_id(mother: String)(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(:mother, array(person p1;p1[p1.father_id]person father?[p1.name || ' ' || p1.surname || ' of ' || father.name || ' (#8)' = :mother]{p1.id}@(2)), 'Failed to identify value of "mother" (from resolver_test_person_8) - ' || coalesce(:mother::text, 'null'))}"""(env.withParams(Map("mother" -> mother)))
      .unique[java.lang.Long]
  }
}
class resolver_test_person_9_a extends Dto {
  var name: String = null
  var mother_id: java.lang.Long = null
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_mother_id(surname: String, `type`: String)(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(coalesce(:name::text, :surname::text, :type::text), array(person[name = :name & surname = :surname & :type = 'person']{id}@(2)), 'Failed to identify value of "mother_id" (from resolver_test_person_9_a) - ' || concat_ws(', ', coalesce(:name::text, 'null'), coalesce(:surname::text, 'null'), coalesce(:type::text, 'null')))}"""(env.withParams(this.toMap ++ Map("surname" -> surname, "type" -> `type`)))
      .unique[java.lang.Long]
  }
}
object resolver_test_person_9_a {
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_mother_id(name: String, surname: String, `type`: String)(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(coalesce(:name::text, :surname::text, :type::text), array(person[name = :name & surname = :surname & :type = 'person']{id}@(2)), 'Failed to identify value of "mother_id" (from resolver_test_person_9_a) - ' || concat_ws(', ', coalesce(:name::text, 'null'), coalesce(:surname::text, 'null'), coalesce(:type::text, 'null')))}"""(env.withParams(Map("name" -> name, "surname" -> surname, "type" -> `type`)))
      .unique[java.lang.Long]
  }
}
class resolver_test_person_9_b extends Dto {
  var name: String = null
  var mother_id: java.lang.Long = null
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_mother_id(surname: String, `creative param name`: String)(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(coalesce(:name::text, :surname::text, :'creative param name'::text), array(person[name = :name & surname = :surname & :'creative param name' = 'person']{id}@(2)), 'Failed to identify value of "mother_id" (from resolver_test_person_9_b) - ' || concat_ws(', ', coalesce(:name::text, 'null'), coalesce(:surname::text, 'null'), coalesce(:'creative param name'::text, 'null')))}"""(env.withParams(this.toMap ++ Map("surname" -> surname, "creative param name" -> `creative param name`)))
      .unique[java.lang.Long]
  }
}
object resolver_test_person_9_b {
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_mother_id(name: String, surname: String, `creative param name`: String)(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(coalesce(:name::text, :surname::text, :'creative param name'::text), array(person[name = :name & surname = :surname & :'creative param name' = 'person']{id}@(2)), 'Failed to identify value of "mother_id" (from resolver_test_person_9_b) - ' || concat_ws(', ', coalesce(:name::text, 'null'), coalesce(:surname::text, 'null'), coalesce(:'creative param name'::text, 'null')))}"""(env.withParams(Map("name" -> name, "surname" -> surname, "creative param name" -> `creative param name`)))
      .unique[java.lang.Long]
  }
}
class resolver_test_person_9_c extends Dto {
  var name: String = null
  var mother_id: java.lang.Long = null
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_mother_id(surname: String, `creative.param.name`: String)(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(coalesce(:name::text, :surname::text, :'creative.param.name'::text), array(person[name = :name & surname = :surname & :'creative.param.name' = 'person']{id}@(2)), 'Failed to identify value of "mother_id" (from resolver_test_person_9_c) - ' || concat_ws(', ', coalesce(:name::text, 'null'), coalesce(:surname::text, 'null'), coalesce(:'creative.param.name'::text, 'null')))}"""(env.withParams(this.toMap ++ Map("surname" -> surname, "creative.param.name" -> `creative.param.name`)))
      .unique[java.lang.Long]
  }
}
object resolver_test_person_9_c {
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_mother_id(name: String, surname: String, `creative.param.name`: String)(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{checked_resolve(coalesce(:name::text, :surname::text, :'creative.param.name'::text), array(person[name = :name & surname = :surname & :'creative.param.name' = 'person']{id}@(2)), 'Failed to identify value of "mother_id" (from resolver_test_person_9_c) - ' || concat_ws(', ', coalesce(:name::text, 'null'), coalesce(:surname::text, 'null'), coalesce(:'creative.param.name'::text, 'null')))}"""(env.withParams(Map("name" -> name, "surname" -> surname, "creative.param.name" -> `creative.param.name`)))
      .unique[java.lang.Long]
  }
}
class resolver_test_scala_escapes_01 extends Dto {
  var name: String = null
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_name(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{case(bin_op_function('`~`', :name, '^\\d+$$'), 'dig-only - ' || :name, 'not-dig-only - ' || :name)}"""(env.withParams(this.toMap))
      .unique[String]
  }
}
object resolver_test_scala_escapes_01 {
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_name(name: String)(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{case(bin_op_function('`~`', :name, '^\\d+$$'), 'dig-only - ' || :name, 'not-dig-only - ' || :name)}"""(env.withParams(Map("name" -> name)))
      .unique[String]
  }
}
class ro_child_ref_clash_test extends DtoWithId {
  var id: java.lang.Long = null
  var person: person = null
  var person_id: java.lang.Long = null
}
class save_extra_props_test_01 extends DtoWithId {
  var id: java.lang.Long = null
}
class save_to_multi_test_01 extends DtoWithId {
  var id: java.lang.Long = null
  var name: String = null
  var sex: String = null
  var password: String = null
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_sex(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{'M'}"""(env.withParams(this.toMap))
      .unique[String]
  }
}
object save_to_multi_test_01 {
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_sex(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{'M'}"""(env.withParams(Map.empty))
      .unique[String]
  }
}
class self_ref_test_account_1 extends Dto {
  var full_name: String = null
}
class self_ref_test_account_2 extends Dto {
  var full_name: String = null
}
class siblings extends Dto {
  var sibling1: String = null
  var sibling2: String = null
}
class siblings_alt extends Dto {
  var sibling1: String = null
  var sibling2: String = null
}
class table_alias_test_bank_1 extends DtoWithId {
  var id: java.lang.Long = null
  var code: String = null
  var bk_name: String = null
  var cr_name: String = null
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def `resolve_bank.code`(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{:code}"""(env.withParams(this.toMap))
      .unique[String]
  }
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def `resolve_bank.name`(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{:bk_name}"""(env.withParams(this.toMap))
      .unique[String]
  }
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def `resolve_country.name`(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{:cr_name}"""(env.withParams(this.toMap))
      .unique[String]
  }
}
object table_alias_test_bank_1 {
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def `resolve_bank.code`(code: String)(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{:code}"""(env.withParams(Map("code" -> code)))
      .unique[String]
  }
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def `resolve_bank.name`(bk_name: String)(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{:bk_name}"""(env.withParams(Map("bk_name" -> bk_name)))
      .unique[String]
  }
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def `resolve_country.name`(cr_name: String)(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{:cr_name}"""(env.withParams(Map("cr_name" -> cr_name)))
      .unique[String]
  }
}
class table_alias_test_bank_2 extends DtoWithId {
  var id: java.lang.Long = null
  var president_id: java.lang.Long = null
  var bk_name: String = null
  var pr_name: String = null
  var sex: String = null
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def `resolve_bank.name`(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{:bk_name}"""(env.withParams(this.toMap))
      .unique[String]
  }
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def `resolve_person.name`(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{:pr_name}"""(env.withParams(this.toMap))
      .unique[String]
  }
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_sex(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{'M'}"""(env.withParams(this.toMap))
      .unique[String]
  }
}
object table_alias_test_bank_2 {
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def `resolve_bank.name`(bk_name: String)(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{:bk_name}"""(env.withParams(Map("bk_name" -> bk_name)))
      .unique[String]
  }
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def `resolve_person.name`(pr_name: String)(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{:pr_name}"""(env.withParams(Map("pr_name" -> pr_name)))
      .unique[String]
  }
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_sex(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{'M'}"""(env.withParams(Map.empty))
      .unique[String]
  }
}
class typed_fake_key_test extends Dto {
}
class types_test extends DtoWithId {
  var id: java.lang.Long = null
  var long: java.lang.Long = null
  var string: String = null
  var date: java.time.LocalDate = null
  var time: java.time.LocalTime = null
  var date_time: java.time.LocalDateTime = null
  var timetz: java.time.OffsetTime = null
  var timestamptz: java.time.OffsetDateTime = null
  var int: java.lang.Integer = null
  var short: java.lang.Short = null
  var bigint: scala.math.BigInt = null
  var double: java.lang.Double = null
  var decimal: scala.math.BigDecimal = null
  var boolean: java.lang.Boolean = null
  var bytes: Array[Byte] = null
  var child: types_test_child = null
  var children: List[types_test_child] = Nil
}
class types_test_child extends Dto {
  var name: String = null
  var date: java.time.LocalDate = null
  var date_time: java.time.LocalDateTime = null
}
class types_test_small extends DtoWithId {
  var id: java.lang.Long = null
  var long: java.lang.Long = null
}
class types_test_small_fake extends DtoWithId {
  var id: java.lang.Long = null
  var fake: String = null
}
class validation_names extends Dto {
  var name: String = null
}
class validations_test extends DtoWithId {
  var id: java.lang.Long = null
  var integer_column: java.lang.Integer = null
  var name_col: String = null
  var children1: List[validations_test_child_1] = Nil
  var children2: List[validations_test_child_2] = Nil
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_int_col(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{:integer_column}"""(env.withParams(this.toMap))
      .unique[java.lang.Integer]
  }
}
object validations_test {
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_int_col(integer_column: java.lang.Integer)(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{:integer_column}"""(env.withParams(Map("integer_column" -> integer_column)))
      .unique[java.lang.Integer]
  }
}
class validations_test_child extends DtoWithId {
  var id: java.lang.Long = null
  var integer_column: java.lang.Integer = null
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_int_col(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{:integer_column}"""(env.withParams(this.toMap))
      .unique[java.lang.Integer]
  }
}
object validations_test_child {
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_int_col(integer_column: java.lang.Integer)(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{:integer_column}"""(env.withParams(Map("integer_column" -> integer_column)))
      .unique[java.lang.Integer]
  }
}
class validations_test_child_1 extends validations_test_child with DtoWithId {
  var id: java.lang.Long = null
  var integer_column: java.lang.Integer = null
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_int_col(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{:integer_column}"""(env.withParams(this.toMap))
      .unique[java.lang.Integer]
  }
}
object validations_test_child_1 {
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_int_col(integer_column: java.lang.Integer)(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{:integer_column}"""(env.withParams(Map("integer_column" -> integer_column)))
      .unique[java.lang.Integer]
  }
}
class validations_test_child_2 extends validations_test_child with DtoWithId {
  var id: java.lang.Long = null
  var integer_column: java.lang.Integer = null
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_int_col(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{:integer_column}"""(env.withParams(this.toMap))
      .unique[java.lang.Integer]
  }
}
object validations_test_child_2 {
  @scala.annotation.nowarn("msg=Compiler synthesis of Manifest")
  def resolve_int_col(integer_column: java.lang.Integer)(implicit env: org.tresql.Resources, qe: QuereaseMetadata) = {
    tresql"""{:integer_column}"""(env.withParams(Map("integer_column" -> integer_column)))
      .unique[java.lang.Integer]
  }
}
class with_forefathers extends Dto {
  var full_name: String = null
  var father_id: java.lang.Long = null
  var forefathers: List[with_forefathers_forefathers] = Nil
}
class with_forefathers_forefathers extends Dto {
  var full_name: String = null
}
