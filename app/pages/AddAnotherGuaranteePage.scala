/*
 * Copyright 2025 HM Revenue & Customs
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

package pages

import controllers.routes
import models.{Mode, UserAnswers}
import pages.sections.GuaranteeDetailsParentSection
import play.api.libs.json.JsPath
import play.api.mvc.Call

case object AddAnotherGuaranteePage extends AddAnotherPage {

  override def path: JsPath = GuaranteeDetailsParentSection.path \ toString

  override def toString: String = "addAnotherGuarantee"

  override def route(userAnswers: UserAnswers, mode: Mode): Option[Call] =
    Some(routes.AddAnotherGuaranteeController.onPageLoad(userAnswers.lrn))

}
