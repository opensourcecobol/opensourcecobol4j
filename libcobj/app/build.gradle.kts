import com.github.jengelman.gradle.plugins.shadow.tasks.ShadowJar
import org.cyclonedx.Version as CycloneDxVersion
import org.cyclonedx.model.Component

plugins {
    application
    id("com.github.johnrengelman.shadow") version "8.1.1"
    id("com.diffplug.spotless") version "7.2.1"
    id("java")
    id("maven-publish")
    pmd
    id("com.github.spotbugs") version "6.5.15"
    jacoco
    id("org.cyclonedx.bom") version "3.4.1"
}

repositories {
    mavenCentral()
}

tasks {
    javadoc {
        options.encoding = "UTF-8"
        options {
            // It seems that the following line does not work.
            (this as CoreJavadocOptions).addStringOption("Xdoclint:missing")
        }
    }
    compileJava {
        options.encoding = "UTF-8"
    }
    compileTestJava {
        options.encoding = "UTF-8"
    }
}

dependencies {
    implementation("com.google.guava:guava:33.8.0-jre")
    implementation("org.xerial:sqlite-jdbc:3.54.1.0")
    implementation("commons-cli:commons-cli:1.11.0")
    testImplementation("org.junit.jupiter:junit-jupiter:5.14.4")
    testRuntimeOnly("org.junit.platform:junit-platform-launcher")
    testImplementation("org.testcontainers:testcontainers:2.0.5")
    testImplementation("org.testcontainers:testcontainers-junit-jupiter:2.0.5")
    testImplementation("org.testcontainers:testcontainers-postgresql:2.0.5")
    implementation("org.json:json:20260814")
    spotbugs("com.github.spotbugs:spotbugs:4.10.5")

    implementation("org.slf4j:slf4j-api:2.0.20")
    runtimeOnly("org.slf4j:slf4j-simple:2.0.20")
    testImplementation("com.github.valfirst:slf4j-test:3.0.3")
    implementation("org.postgresql:postgresql:42.7.15")
}

configurations {
    testRuntimeOnly {
        exclude(group = "org.slf4j", module = "slf4j-simple")
    }
}

java {
    sourceCompatibility = JavaVersion.VERSION_1_8
    targetCompatibility = JavaVersion.VERSION_1_8
}

pmd {
    isConsoleOutput = true
    ruleSets = listOf()
    ruleSetFiles = files("${rootDir}/config/pmdRuleSet.xml")
}


spotbugs {
    excludeFilter.set(project.file("${rootDir}/config/spotbugsFilter.xml"))
}

spotless {
  java {
    googleJavaFormat("1.17.0").aosp().reflowLongStrings().skipJavadocFormatting()
  }
}

// SBOM of libcobj.jar, attached to every GitHub release.
// libcobj.jar is a shadow jar, so the third-party libraries it bundles are not
// visible from the jar itself. The SBOM lists them instead.
tasks.cyclonedxDirectBom {
    // Only the runtime classpath ends up in the shadow jar. Build-time and
    // test-only dependencies are not part of the released artifact.
    includeConfigs.set(listOf("runtimeClasspath"))
    projectType.set(Component.Type.LIBRARY)
    componentGroup.set("jp.osscons.opensourcecobol")
    componentName.set("libcobj")
    componentVersion.set("2.0.0")
    schemaVersion.set(CycloneDxVersion.VERSION_16)
    // The plugin always writes both formats, and both are published as release
    // assets. Keep them next to each other instead of in the plugin's default
    // directory.
    jsonOutput.set(layout.buildDirectory.file("reports/libcobj-sbom.json"))
    xmlOutput.set(layout.buildDirectory.file("reports/libcobj-sbom.xml"))
}

publishing {
    repositories {
        maven {
            name = "GitHubPackages"
            url = uri("https://maven.pkg.github.com/opensourcecobol/opensourcecobol4j")
            credentials {
                username = project.findProperty("gpr.user") as String? ?: System.getenv("GITHUB_ACTOR")
                password = project.findProperty("gpr.key") as String? ?: System.getenv("GITHUB_TOKEN")
            }
        }
    }
    publications {
        register<MavenPublication>("gpr") {
            groupId = "jp.osscons.opensourcecobol"
            artifactId = "libcobj"
            version = "2.1.0-hotfix1"
            from(components["java"])
        }
    }
}

application {
    mainClass.set("")
}

tasks.withType<Jar>().configureEach {
    archiveBaseName.set("libcobj")
}

tasks.withType<ShadowJar> {
    archiveClassifier.set("")
    mergeServiceFiles()
}

tasks.test {
	useJUnitPlatform()
	testLogging {
		events("passed", "skipped", "failed")
	}
}

tasks.named<Test>("test") {
    // Use JUnit Platform for unit tests.
    useJUnitPlatform()
    finalizedBy(tasks.jacocoTestReport)
}

tasks.jacocoTestReport {
    dependsOn(tasks.test)
    reports {
        xml.required.set(true)
        html.required.set(true)
    }
}

tasks.jacocoTestCoverageVerification {
    dependsOn(tasks.jacocoTestReport)
    violationRules {
        rule {
            element = "PACKAGE"
            includes = listOf("jp.osscons.opensourcecobol.libcobj.sql")
            limit {
                counter = "BRANCH"
                value = "COVEREDRATIO"
                minimum = "0.80".toBigDecimal()
            }
        }
    }
}

tasks.named("check") {
    dependsOn(tasks.jacocoTestCoverageVerification)
}

