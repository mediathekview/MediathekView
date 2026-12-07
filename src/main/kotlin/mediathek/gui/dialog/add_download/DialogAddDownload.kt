/*
 * Copyright (c) 2025-2026 derreisende77.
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

package mediathek.gui.dialog.add_download

import kotlinx.coroutines.*
import kotlinx.coroutines.channels.BufferOverflow
import kotlinx.coroutines.channels.awaitClose
import kotlinx.coroutines.flow.*
import kotlinx.coroutines.swing.Swing
import mediathek.config.application.ApplicationConfiguration
import mediathek.controller.starter.DownloadServices
import mediathek.controller.starter.DownloadStartActions
import mediathek.daten.*
import mediathek.gui.dialog.download.DownloadQualityControl
import mediathek.gui.dialog.download.DownloadQualityResolutionSizeLoadResult
import mediathek.gui.dialog.download.DownloadQualitySupport
import mediathek.gui.dialog.download.DownloadTargetPathControl
import mediathek.gui.dialog.download.showDownloadTargetValidation
import mediathek.gui.messages.DownloadListChangedEvent
import mediathek.tool.*
import mediathek.tool.MessageBus.messageBus
import org.apache.commons.lang3.SystemUtils
import org.apache.logging.log4j.LogManager
import org.pushingpixels.radiance.swing.ktx.addDelayedComponentListener
import java.awt.*
import java.awt.event.ActionListener
import java.io.File
import java.nio.file.Path
import javax.swing.*
import javax.swing.event.DocumentEvent
import javax.swing.event.DocumentListener
import javax.swing.text.JTextComponent
import kotlin.coroutines.cancellation.CancellationException
import kotlin.time.Duration.Companion.milliseconds
import kotlin.time.Duration.Companion.seconds

class DialogAddDownload(
    private val ownerFrame: Frame,
    programSets: ProgramSetRepository,
    private val downloads: DownloadServices,
    film: DatenFilm,
    private var activeProgramSet: DatenPset,
) : DialogAddDownloadBase(ownerFrame) {
    private val film = DownloadQualitySupport.prepareFilmForQualitySelection(film)

    private sealed interface LiveInfoCommand {
        data object Cancel : LiveInfoCommand
        data class Fetch(val resolution: FilmResolution.Enum) : LiveInfoCommand
    }

    private val uiScopeDelegate = lazy(LazyThreadSafetyMode.NONE) {
        CoroutineScope(SupervisorJob() + Dispatchers.Swing)
    }
    private val uiScope by uiScopeDelegate
    private val liveInfoRequests = MutableSharedFlow<LiveInfoCommand>(
        extraBufferCapacity = 1,
        onBufferOverflow = BufferOverflow.DROP_OLDEST
    )
    private var stopBeob = false
    private var nameGeaendert = false
    private var isInitialSizeLookupRunning: Boolean = false
    private var isLiveInfoLookupRunning: Boolean = false
    private var initialSizeLookupStatusMessage: String? = null
    private var initialSizeLookupStatusIsError: Boolean = false
    private var ffprobePath: Path? = null
    private var orgPfad = ""
    private val listeSpeichern: ListePset = programSets.list.listeSpeichern
    private lateinit var datenDownload: DatenDownload
    private val targetPathControl = DownloadTargetPathControl(jComboBoxPfad)
    private val quality = DownloadQualityControl(
        jPanelSize, jRadioButtonAufloesungHd, jRadioButtonAufloesungHoch, jRadioButtonAufloesungKlein,
        lblBusyIndicator, lblStatus, lblAudioInfo,
    )

    companion object {
        private val logger = LogManager.getLogger()
        private const val MINIMUM_DIALOG_WIDTH = 720
        private val INITIAL_SIZE_LOOKUP_TIMEOUT = 20.seconds
    }

    init {
        configureWindowDefaults()
        initializeUi()
        bindUi()
        initializeDialogSize(ownerFrame)
        registerWindowPositionTracking()
        startCoroutineBindings()
        btnDownloadImmediately.requestFocusInWindow()
    }

    override fun dispose() {
        if (uiScopeDelegate.isInitialized()) {
            uiScope.cancel()
        }
        super.dispose()
    }

    private fun configureWindowDefaults() {
        rootPane.defaultButton = btnDownloadImmediately
        EscapeKeyHandler.installHandler(this) { dispose() }
    }

    private fun initializeUi() {
        jCheckBoxSubtitle.configureDownloadSubtitleCheckBox()
        ffprobePath = quality.initialize(btnRequestLiveInfo, reservePreferredSize = true)
        jButtonZiel.text = ""
        targetPathControl.bindDirectoryChooser(jButtonZiel, deferSelection = true) { initialPath ->
            FileDialogs.chooseDirectoryLocation(ownerFrame, "Film speichern", initialPath)
        }
        setupPSetComboBox()
        setupFilmHeader()
        setupFilmQualityRadioButtons()
        jButtonDelHistory.text = ""
        targetPathControl.bindClearHistory(jButtonDelHistory) { orgPfad }
        targetPathControl.bindShowLastUsedPath(jCheckBoxPfadSpeichern)
        applySelectedProgramSet()
        resetNameFieldValidationColor()
        targetPathControl.editor.isOpaque = true
        constrainEditableFieldWidthsForPacking()
        nameGeaendert = false
    }

    private fun bindUi() {
        btnDownloadImmediately.addActionListener { prepareDownload(true) }
        btnQueueDownload.addActionListener { prepareDownload(false) }
        jButtonAbbrechen.addActionListener { dispose() }
        btnRequestLiveInfo.addActionListener {
            liveInfoRequests.tryEmit(LiveInfoCommand.Fetch(getFilmResolution()))
        }
    }

    private fun initializeDialogSize(parent: Frame) {
        updateMinimumSizeFromPackedLayout()
        constrainPackedSizeToScreen()
        removeStoredWindowSizeFromConfig()
        restoreWindowPositionFromConfig(parent)
    }

    private fun registerWindowPositionTracking() {
        addDelayedComponentListener(
            onComponentMoved = { e ->
                if (e == null) return@addDelayedComponentListener

                val location = e.component.location
                ApplicationConfiguration.getInstance().setAddDownloadDialogPosition(location.x, location.y)
            }
        )
    }

    private fun startCoroutineBindings() {
        startLiveInfoCollector()
        startPathObservation()
        startNameObservation()
        loadInitialBackgroundData()
    }

    private fun startLiveInfoCollector() {
        uiScope.launch {
            liveInfoRequests.collectLatest { command ->
                when (command) {
                    LiveInfoCommand.Cancel -> resetLiveInfoDisplay()
                    is LiveInfoCommand.Fetch -> fetchLiveFilmInfo(command.resolution)
                }
            }
        }
    }

    private fun loadInitialBackgroundData() {
        uiScope.launch {
            isInitialSizeLookupRunning = true
            updateBusyIndicator()
            btnRequestLiveInfo.isEnabled = false

            try {
                val sizeLoadResult = withTimeoutOrNull(INITIAL_SIZE_LOOKUP_TIMEOUT) {
                    loadResolutionSizes()
                }

                if (sizeLoadResult == null) {
                    showInitialSizeLookupMessage("Dateigröße konnte nicht rechtzeitig ermittelt werden.")
                } else {
                    quality.applyResolutionSizes(sizeLoadResult.sizes)
                    if (sizeLoadResult.sizes.high.isEmpty() &&
                        sizeLoadResult.sizes.normal.isEmpty() &&
                        sizeLoadResult.sizes.low.isEmpty()
                    ) {
                        if (sizeLoadResult.httpStatusCode == 403 || sizeLoadResult.httpStatusCode == 404) {
                            showInitialSizeLookupError("HTTP ${sizeLoadResult.httpStatusCode} beim Ermitteln der Dateigröße.")
                        } else {
                            showInitialSizeLookupMessage("Dateigröße konnte nicht ermittelt werden.")
                        }
                    } else {
                        clearInitialSizeLookupMessage()
                    }
                }

                calculateAndCheckDiskSpaceAsync()
            } finally {
                isInitialSizeLookupRunning = false
                updateBusyIndicator()
                btnRequestLiveInfo.isEnabled = ffprobePath != null
            }
        }
    }

    private fun updateMinimumSizeFromPackedLayout() {
        pack()
        minimumSize = Dimension(
            MINIMUM_DIALOG_WIDTH.coerceAtLeast(size.width),
            size.height
        )
    }

    private fun constrainPackedSizeToScreen() {
        val usableBounds = getUsableScreenBounds()
        val boundedWidth = size.width.coerceAtMost(usableBounds.width)
        val boundedHeight = size.height.coerceAtMost(usableBounds.height)
        if (boundedWidth != size.width || boundedHeight != size.height) {
            size = Dimension(boundedWidth, boundedHeight)
        }
        minimumSize = Dimension(
            minimumSize.width.coerceAtMost(usableBounds.width),
            minimumSize.height.coerceAtMost(usableBounds.height)
        )
    }

    private fun restoreWindowPositionFromConfig(parent: Frame) {
        val storedPosition = readStoredDialogPosition()
        if (!storedPosition.hasStoredPosition()) {
            setLocationRelativeTo(parent)
        } else {
            applyStoredPosition(storedPosition)
        }
    }

    private fun removeStoredWindowSizeFromConfig() {
        ApplicationConfiguration.getInstance().clearAddDownloadDialogSize()
    }

    private fun readStoredDialogPosition(): ApplicationConfiguration.AddDownloadDialogPosition {
        return ApplicationConfiguration.getInstance().addDownloadDialogPosition
    }

    private fun applyStoredPosition(position: ApplicationConfiguration.AddDownloadDialogPosition) {
        val usableBounds = getUsableScreenBounds()
        val boundedWidth = width.coerceAtMost(usableBounds.width)
        val boundedHeight = height.coerceAtMost(usableBounds.height)
        val maxX = usableBounds.x + usableBounds.width - boundedWidth
        val maxY = usableBounds.y + usableBounds.height - boundedHeight
        val boundedX = position.x.coerceIn(usableBounds.x, maxX)
        val boundedY = position.y.coerceIn(usableBounds.y, maxY)
        setLocation(boundedX, boundedY)
    }

    private fun getUsableScreenBounds(): Rectangle {
        val maximumWindowBounds = GraphicsEnvironment.getLocalGraphicsEnvironment().maximumWindowBounds
        return graphicsConfiguration?.bounds?.intersection(maximumWindowBounds) ?: maximumWindowBounds
    }

    private fun prepareDownload(startAutomatically: Boolean) {
        if (check()) {
            targetPathControl.saveHistory(orgPfad)
            saveDownload(startAutomatically)
        }
    }

    /**
     * Store download in list and start immediately if requested.
     */
    private fun saveDownload(startAutomatically: Boolean) {
        datenDownload = DatenDownload(
            activeProgramSet,
            film,
            DownloadSource.DOWNLOAD,
            null,
            jTextFieldName.text,
            jComboBoxPfad.selectedItem?.toString() ?: "",
            getFilmResolution().toString(),
            replacementRules = downloads.replacementRules,
        ).apply {
            setGroesse(getFilmSize())
            isInfoFile = jCheckBoxInfodatei.isSelected
            isSubtitle = jCheckBoxSubtitle.isSelected
            isMp4Metadata = jCheckBoxMp4Metadata.isSelected
        }

        addDownloadToQueue(startAutomatically)
        dispose()
    }

    /**
     * Setup the resolution radio buttons based on available download URLs.
     */
    private fun applySelectedProgramSet() {
        activeProgramSet = listeSpeichern[jComboBoxPset.selectedIndex]
        selectResolution()
        updateSubtitleCheckbox()
        updateInfoFileCreationCheckBox()
        updateMp4MetadataCheckBox()
        setNameFilm()
    }

    private fun selectResolution() {
        when {
            isHighQualityRequested() -> jRadioButtonAufloesungHd.isSelected = true
            isLowQualityRequested() -> jRadioButtonAufloesungKlein.isSelected = true
            else -> jRadioButtonAufloesungHoch.isSelected = true
        }
    }

    private fun updateInfoFileCreationCheckBox() {
        jCheckBoxInfodatei.apply {
            if (film.isLivestream) {
                //disable for Livestreams as they do not contain useful data, even if pset wants it...
                isEnabled = false
                isSelected = false
            } else {
                isEnabled = true
                isSelected = activeProgramSet.shouldCreateInfofile()
            }
        }
    }

    private fun isLowQualityRequested(): Boolean {
        return activeProgramSet.aufloesung == FilmResolution.Enum.LOW &&
                film.lowQualityUrl.isNotEmpty()
    }

    private fun isHighQualityRequested(): Boolean {
        return activeProgramSet.aufloesung == FilmResolution.Enum.HIGH_QUALITY
                && film.isHighQuality
    }

    /**
     * Return the resolution based on selected RadioButton.
     */
    private fun getFilmResolution(): FilmResolution.Enum {
        return when {
            jRadioButtonAufloesungHd.isSelected -> FilmResolution.Enum.HIGH_QUALITY
            jRadioButtonAufloesungKlein.isSelected -> FilmResolution.Enum.LOW
            else -> FilmResolution.Enum.NORMAL
        }
    }

    private fun updateSubtitleCheckbox() {
        if (!film.hasSubtitle()) {
            jCheckBoxSubtitle.isEnabled = false
        } else {
            jCheckBoxSubtitle.isSelected = activeProgramSet.shouldDownloadSubtitle()
        }
    }

    private fun updateMp4MetadataCheckBox() {
        jCheckBoxMp4Metadata.isSelected = activeProgramSet.shouldWriteMp4Metadata()
    }

    private fun setNameFilm() {
        pausePathObservation {
            datenDownload = DatenDownload(
                activeProgramSet,
                film,
                DownloadSource.DOWNLOAD,
                null,
                "",
                "",
                getFilmResolution().toString(),
                replacementRules = downloads.replacementRules,
            )

            applyDownloadTargetFields(datenDownload)
        }
    }

    private fun applyDownloadTargetFields(download: DatenDownload) {
        val generatedName = download.targetFileName
        if (generatedName.isEmpty()) {
            // dann wird nicht gespeichert → eigentlich falsche Seteinstellungen?
            setTargetInputsEnabled(false)
            jTextFieldName.text = ""
            jComboBoxPfad.model = DefaultComboBoxModel(arrayOf(""))
            return
        }

        setTargetInputsEnabled(true)
        val targetPath = download.targetPath
        targetPathControl.loadHistory(targetPath)
        orgPfad = targetPath
        if (!nameGeaendert) {
            jTextFieldName.text = generatedName
        }
    }

    private fun setTargetInputsEnabled(enabled: Boolean) {
        jTextFieldName.isEnabled = enabled
        jComboBoxPfad.isEnabled = enabled
        jButtonZiel.isEnabled = enabled
    }

    private fun addDownloadToQueue(startAutomatically: Boolean) {
        downloads.addDownload(datenDownload)
        messageBus.publishAsync(DownloadListChangedEvent())

        if (startAutomatically) {
            DownloadStartActions.start(datenDownload)
        }
    }

    private fun getFilmSize(): String {
        return quality.sizes.forResolution(getFilmResolution())
    }


    private fun check(): Boolean {
        val pfadRaw = jComboBoxPfad.selectedItem?.toString() ?: return false
        val name = jTextFieldName.text

        //if (datenDownload == null) return false

        if (pfadRaw.isEmpty() || name.isEmpty()) {
            JOptionPane.showMessageDialog(
                this,
                "Pfad oder Name ist leer",
                "Fehlerhafter Pfad/Name!",
                JOptionPane.ERROR_MESSAGE
            )
            return false
        }

        val pfad = if (pfadRaw.endsWith(File.separator)) pfadRaw else pfadRaw + File.separator

        return if (GuiFunktionenProgramme.checkPathWriteableWithoutCreating(pfad)) {
            true
        } else {
            JOptionPane.showMessageDialog(
                this,
                "Pfad ist nicht beschreibbar",
                "Fehlerhafter Pfad!",
                JOptionPane.ERROR_MESSAGE
            )
            false
        }
    }

    private fun setupFilmQualityRadioButtons() {
        val listener = ActionListener {
            setNameFilm()
            resetLiveInfoDisplay()
            liveInfoRequests.tryEmit(LiveInfoCommand.Cancel)
        }
        configureResolutionButton(
            button = jRadioButtonAufloesungHd,
            enabled = film.highQualityUrl.isNotEmpty(),
            listener = listener
        )
        configureResolutionButton(
            button = jRadioButtonAufloesungKlein,
            enabled = film.lowQualityUrl.isNotEmpty(),
            listener = listener
        )
        configureResolutionButton(
            button = jRadioButtonAufloesungHoch,
            listener = listener
        )
        jRadioButtonAufloesungHoch.isSelected = true
    }

    private fun setupPSetComboBox() {
        val model = DefaultComboBoxModel(listeSpeichern.objectDataCombo)
        jComboBoxPset.apply {
            // disable when only one entry...
            isEnabled = listeSpeichern.size > 1
            this.model = model
            selectedItem = activeProgramSet.name
            addActionListener { applySelectedProgramSet() }
        }
    }

    private fun setupFilmHeader() {
        lblSenderIcon.setMaxIconSize(Dimension(64, 64))
        lblSenderIcon.setSender(film.sender)
        updateSenderLabelSizing()
        lblFilmTitle.text = film.title
        lblFilmTitle.toolTipText = film.title
        lblFilmThema.text = film.thema
        lblFilmThema.toolTipText = film.thema
        constrainHeaderLabelWidthForPacking(lblFilmTitle)
        constrainHeaderLabelWidthForPacking(lblFilmThema)
    }

    private fun updateSenderLabelSizing() {
        if (lblSenderIcon.icon != null) {
            val iconSize = lblSenderIcon.preferredSize
            lblSenderIcon.minimumSize = iconSize
            lblSenderIcon.preferredSize = iconSize
            lblSenderIcon.maximumSize = iconSize
            return
        }

        val preferredSize = lblSenderIcon.preferredSize
        val preferredHeight = preferredSize.height
        lblSenderIcon.minimumSize = Dimension(0, preferredHeight)
        lblSenderIcon.preferredSize = preferredSize
        lblSenderIcon.maximumSize = Dimension(Int.MAX_VALUE, preferredHeight)
    }

    private fun constrainHeaderLabelWidthForPacking(label: JLabel) {
        val preferredHeight = label.preferredSize.height
        val constrainedSize = Dimension(0, preferredHeight)
        label.minimumSize = constrainedSize
        label.preferredSize = constrainedSize
    }

    private suspend fun fetchLiveFilmInfo(resolution: FilmResolution.Enum) {
        val executablePath = ffprobePath ?: return

        isLiveInfoLookupRunning = true
        btnRequestLiveInfo.isEnabled = false
        updateBusyIndicator()
        quality.showLiveInfo()

        try {
            quality.loadInlineLiveInfo { DownloadQualitySupport.fetchLiveInfo(executablePath, film, resolution) }
        } finally {
            isLiveInfoLookupRunning = false
            if (isInitialSizeLookupRunning) {
                updateBusyIndicator()
            } else {
                quality.setBusy(false, clearText = true)
            }
            btnRequestLiveInfo.isEnabled = ffprobePath != null && !isInitialSizeLookupRunning
        }
    }

    private fun updateBusyIndicator() {
        when {
            isLiveInfoLookupRunning -> {
                quality.setBusy(true, clearText = true)
                quality.showStatus("Codec-Details werden geladen...")
            }

            isInitialSizeLookupRunning -> {
                quality.setBusy(true, clearText = true)
                quality.showStatus("Dateigrößen werden geladen...")
            }

            else -> {
                quality.setBusy(false, clearText = true)
                restoreStatusArea()
            }
        }
    }

    private fun resetLiveInfoDisplay() {
        if (!isInitialSizeLookupRunning) {
            isLiveInfoLookupRunning = false
        }
        updateBusyIndicator()
        quality.showLiveInfo()
    }

    private fun showInitialSizeLookupMessage(message: String) {
        initialSizeLookupStatusMessage = message
        initialSizeLookupStatusIsError = false
        restoreStatusArea()
    }

    private fun showInitialSizeLookupError(message: String) {
        initialSizeLookupStatusMessage = message
        initialSizeLookupStatusIsError = true
        restoreStatusArea()
    }

    private fun clearInitialSizeLookupMessage() {
        initialSizeLookupStatusMessage = null
        initialSizeLookupStatusIsError = false
        restoreStatusArea()
    }

    private fun restoreStatusArea() {
        if (isLiveInfoLookupRunning) {
            return
        }
        val message = initialSizeLookupStatusMessage
        if (message == null) {
            quality.showLiveInfo()
        } else {
            quality.showStatus(message, if (initialSizeLookupStatusIsError) Color.RED else Color(180, 110, 0))
        }
    }

    private suspend fun calculateAndCheckDiskSpaceAsync(currentPath: String = targetPathControl.editor.text) {
        val usableSpace = withContext(Dispatchers.IO) {
            DownloadQualitySupport.getFreeDiskSpace(currentPath)
        }
        try {
            quality.updateDiskSpace(usableSpace)
        } catch (ex: Exception) {
            logger.error("calculateAndCheckDiskSpace()", ex)
        }
    }

    private fun constrainEditableFieldWidthsForPacking() {
        constrainComponentWidthForPacking(jTextFieldName)
        constrainComponentWidthForPacking(jComboBoxPfad)
        constrainComponentWidthForPacking(targetPathControl.editor)
    }

    private fun constrainComponentWidthForPacking(component: JComponent) {
        val preferredHeight = component.preferredSize.height
        val constrainedSize = Dimension(0, preferredHeight)
        component.minimumSize = constrainedSize
        component.preferredSize = constrainedSize
    }

    @OptIn(FlowPreview::class)
    private fun startPathObservation() {
        uiScope.launch {
            targetPathControl.editor.textChanges()
                .drop(1)
                .debounce(250.milliseconds)
                .distinctUntilChanged()
                .collectLatest(::handlePathChange)
        }
    }

    @OptIn(FlowPreview::class)
    private fun startNameObservation() {
        uiScope.launch {
            jTextFieldName.textChanges()
                .drop(1)
                .debounce(100.milliseconds)
                .distinctUntilChanged()
                .collect(::handleNameChange)
        }
    }

    private suspend fun handlePathChange(currentPath: String) {
        if (stopBeob) {
            return
        }
        if (!SystemUtils.IS_OS_WINDOWS) {
            targetPathControl.showPathValidation(currentPath)
        }
        calculateAndCheckDiskSpaceAsync(currentPath)
    }

    private fun handleNameChange(currentName: String) {
        if (stopBeob) {
            return
        }
        nameGeaendert = true
        jTextFieldName.showDownloadTargetValidation(isPath = false, value = currentName)
    }

    private fun JTextComponent.textChanges(): Flow<String> = callbackFlow {
        val currentDocument = document
        val listener = object : DocumentListener {
            override fun insertUpdate(e: DocumentEvent?) {
                trySend(text)
            }

            override fun removeUpdate(e: DocumentEvent?) {
                trySend(text)
            }

            override fun changedUpdate(e: DocumentEvent?) {
                trySend(text)
            }
        }

        currentDocument.addDocumentListener(listener)
        trySend(text)
        awaitClose { currentDocument.removeDocumentListener(listener) }
    }

    private fun resetNameFieldValidationColor() {
        jTextFieldName.background = UIManager.getDefaults().getColor("TextField.background")
    }

    private fun pausePathObservation(block: () -> Unit) {
        stopBeob = true
        try {
            block()
        } finally {
            stopBeob = false
        }
    }

    private suspend fun loadResolutionSizes(): DownloadQualityResolutionSizeLoadResult {
        return try {
            withContext(Dispatchers.IO) { DownloadQualitySupport.loadResolutionSizeResult(film) }
        } catch (ex: CancellationException) {
            throw ex
        } catch (ex: Exception) {
            logger.error("Error occurred while fetching file sizes", ex)
            DownloadQualityResolutionSizeLoadResult()
        }
    }

    private fun configureResolutionButton(
        button: JRadioButton,
        enabled: Boolean = true,
        listener: ActionListener
    ) {
        button.isEnabled = enabled
        button.addActionListener(listener)
    }
}
