plugins {
    alias(libs.plugins.paperPlugin)
}

group = "net.okocraft.sleepingvote"
version = "1.0"

repositories {
    mavenCentral()
}

paperPlugin {
    paper(libs.paper)
    jarName = "SleepingVote-${project.version}"
}

dependencies {
    implementation(libs.mcmsgdef)
}
