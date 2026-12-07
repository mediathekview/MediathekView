/*
 * Copyright (c) 2026 derreisende77.
 * This code was developed as part of the MediathekView project https://github.com/mediathekview/MediathekView
 *
 * This program is free software: you can redistribute it and/or modify
 * it under the terms of the GNU General Public License as published by
 * the Free Software Foundation, either version 3 of the License, or
 * (at your option) any later version.
 *
 * This program is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 * GNU General Public License for more details.
 *
 * You should have received a copy of the GNU General Public License
 * along with this program.  If not, see <http://www.gnu.org/licenses/>.
 */

package mediathek.controller

import mediathek.daten.DatenProg
import mediathek.daten.DatenPset
import mediathek.daten.FilmResolution
import org.apache.logging.log4j.LogManager
import java.awt.Color
import javax.xml.stream.XMLStreamConstants
import javax.xml.stream.XMLStreamReader
import javax.xml.stream.XMLStreamWriter
import kotlin.reflect.KMutableProperty1

internal object ProgramSetXml {
    const val SET_TAG = "Programmset"
    const val PROGRAM_TAG = "Programm"

    private val logger = LogManager.getLogger()

    private class Field<T>(
        val name: String,
        val encode: (T) -> String,
        val decode: (T, String) -> Unit,
    )

    private fun <T> text(name: String, property: KMutableProperty1<T, String>) =
        Field(name, property::get, property::set)

    private fun <T> flag(name: String, getter: (T) -> Boolean, setter: (T, Boolean) -> Unit) =
        Field<T>(name, { getter(it).toString() }, { target, value ->
            if (value.isNotEmpty()) setter(target, value.toBoolean())
        })

    private fun <T> flag(name: String, property: KMutableProperty1<T, Boolean>) =
        flag(name, property::get, property::set)

    private fun <T> number(name: String, property: KMutableProperty1<T, Int?>) =
        Field<T>(name, { property.get(it)?.toString().orEmpty() }, { target, value ->
            property.set(target, value.ifEmpty { null }?.toInt())
        })

    private val setFields = listOf(
        text("Name", DatenPset::name),
        text("Praefix", DatenPset::praefixDirekt),
        text("Suffix", DatenPset::suffixDirekt),
        Field<DatenPset>("Farbe", { set ->
            set.farbe?.let { "${it.red},${it.green},${it.blue}" }.orEmpty()
        }, { set, value -> set.farbe = parseColor(value) }),
        text("Zielpfad", DatenPset::zielPfad),
        text("Zieldateiname", DatenPset::zielDateiname),
        flag("Thema-anlegen", DatenPset::isThemaAnlegen),
        flag("Abspielen", DatenPset::istAbspielen, DatenPset::setAbspielen),
        flag("Speichern", DatenPset::istSpeichern, DatenPset::setSpeichern),
        flag("Button", DatenPset::istButton, DatenPset::setButton),
        flag("Abo", DatenPset::istAbo, DatenPset::setAbo),
        flag("Laenge", DatenPset::isLaengeBeschraenken),
        flag("Laenge-Feld", DatenPset::isLaengeFieldBeschraenken),
        number("max-Laenge", DatenPset::maxLaenge),
        number("max-Laenge-Feld", DatenPset::maxLaengeField),
        Field<DatenPset>("Aufloesung", { it.aufloesung?.toString().orEmpty() }, { set, value ->
            set.aufloesung = FilmResolution.Enum.fromLegacyString(value)
        }),
        text("AddOn", DatenPset::addOn),
        text("Beschreibung", DatenPset::beschreibung),
        text("Info-URL", DatenPset::infoUrl),
        flag("Infodatei", DatenPset::shouldCreateInfofile, DatenPset::setInfodatei),
        flag("Spotlight", DatenPset::isSpotlight),
        flag("Untertitel", DatenPset::shouldDownloadSubtitle, DatenPset::setSubtitle),
        flag("MP4-Metadaten", DatenPset::shouldWriteMp4Metadata, DatenPset::setMp4Metadata),
    )

    private val programFields = listOf(
        text("Programmname", DatenProg::name),
        text("Zieldateiname", DatenProg::targetFileName),
        text("Programmpfad", DatenProg::programPath),
        text("Programmschalter", DatenProg::switches),
        text("Praefix", DatenProg::prefix),
        text("Suffix", DatenProg::suffix),
        text("Restart", DatenProg::restartXmlValue),
        text("Downloadmanager", DatenProg::downloadManagerXmlValue),
    )

    private val setFieldNames = setFields.mapTo(hashSetOf()) { it.name }
    private val programFieldNames = programFields.mapTo(hashSetOf()) { it.name }

    fun readSet(reader: XMLStreamReader): DatenPset? =
        readFields(reader, SET_TAG, setFieldNames)?.let { values ->
            DatenPset().also { decodeFields(it, setFields, values) }
        }

    fun readProgram(reader: XMLStreamReader, fromTemplate: Boolean = false): DatenProg? =
        readFields(reader, PROGRAM_TAG, programFieldNames)?.let { values ->
            DatenProg().apply {
                // Template imports historically omit missing flags when re-exported.
                if (fromTemplate) {
                    restartXmlValue = ""
                    downloadManagerXmlValue = ""
                }
                decodeFields(this, programFields, values)
            }
        }

    private fun readFields(reader: XMLStreamReader, tag: String, names: Set<String>): Map<String, String>? {
        val values = mutableMapOf<String, String>()
        return try {
            while (reader.hasNext()) {
                when (reader.next()) {
                    XMLStreamConstants.END_ELEMENT -> if (reader.localName == tag) break
                    XMLStreamConstants.START_ELEMENT -> if (reader.localName in names) {
                        values[reader.localName] = reader.elementText
                    }
                }
            }
            values
        } catch (ex: Exception) {
            logger.error("Reading {}", tag, ex)
            null
        }
    }

    private fun <T> decodeFields(target: T, fields: List<Field<T>>, values: Map<String, String>) {
        for (field in fields) {
            values[field.name]?.let { field.decode(target, it) }
        }
    }

    fun write(writer: XMLStreamWriter, set: DatenPset) {
        writeRecord(writer, SET_TAG, setFields, set)
        for (program in set.listeProg) {
            writeRecord(writer, PROGRAM_TAG, programFields, program)
        }
    }

    private fun <T> writeRecord(writer: XMLStreamWriter, tag: String, fields: List<Field<T>>, value: T) {
        try {
            writer.writeStartElement(tag)
            writer.writeCharacters("\n")
            for (field in fields) {
                val text = field.encode(value)
                if (text.isEmpty()) continue
                writer.writeCharacters("\t")
                writer.writeStartElement(field.name)
                writer.writeCharacters(text)
                writer.writeEndElement()
                writer.writeCharacters("\n")
            }
            writer.writeEndElement()
            writer.writeCharacters("\n")
        } catch (ex: Exception) {
            logger.error("Writing {}", tag, ex)
        }
    }

    private fun parseColor(value: String): Color? {
        if (value.isEmpty()) return null
        return try {
            val rgb = value.split(",", limit = 3)
            require(rgb.size == 3) { "Invalid RGB color: $value" }
            Color(rgb[0].toInt(), rgb[1].toInt(), rgb[2].toInt())
        } catch (ex: Exception) {
            logger.error("Reading program-set color", ex)
            null
        }
    }
}
