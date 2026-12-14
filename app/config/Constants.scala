/*
 * Copyright 2023 HM Revenue & Customs
 *
 * Licensed under the Apache License, Version 2.0 (the "License");
 * you may not use this file except in compliance with the License.
 * You may obtain a copy of the License at
 *
 *     http://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing, software
 * distributed under the License is distributed on an "AS IS" BASIS,
 * WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 * See the License for the specific language governing permissions and
 * limitations under the License.
 */

package config

object Constants {

  object CountryCode {
    val GB = "GB"
    val XI = "XI"
  }

  object DeclarationType {
    val TIR = "TIR"
  }

  object GuaranteeType {
    val WaiverGuarantee                        = "0"
    val ComprehensiveGuarantee                 = "1"
    val IndividualInFormOfUndertakingGuarantee = "2"
    val CashDepositGuarantee                   = "3"
    val IndividualInFormOfVouchersGuarantee    = "4"
    val WaiverImportExportGuarantee            = "5"
    val NotRequiredByPublicBodiesGuarantee     = "8"
    val IndividualForMultipleUsagesGuarantee   = "9"
    val WaiverByAgreementGuarantee             = "A"
    val TIRGuarantee                           = "B"
    val Article102BGuarantee                   = "J"
    val Article898AGuarantee                   = "R"
  }

}
